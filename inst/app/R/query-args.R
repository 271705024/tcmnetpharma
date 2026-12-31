# ============================================================================
# 查询入参归一化 / 用户输入容错 (query-args.R)
#
# 背景（2026-09-28 实测，p46 bundle 同源数据）：
#   - `Herb_name_pin_yin` 在数据里**无空格且小写**（7057 个键，含空格占比 0%），
#     而旧文档 examples 写的是 "ma huang"（带空格）→ 精确 IN 匹配必 0 行。
#     实测：herb_target("ma huang") = 0 行 / herb_target("mahuang") = 906 行。
#   - `Molecule_name` 多为首字母大写（Quercetin），DuckDB 字符串比较**大小写
#     敏感** → molecule_serch("quercetin") = 0 行 / ("Quercetin") = 105678 行。
#   - `Target` 是标准 gene symbol（PTGS2），本身大小写稳定。
#
# 原则：容错只发生在**交互层**，不改包 API 的严格语义（程序调用者仍须给规范值）。
#       所有解析失败都**不静默吞掉** —— 返回候选供前端提示。
# ============================================================================

# 拼音键归一化：去所有空白 + 转小写。
# 依据：数据侧 7057 个拼音键 100% 无空格、无大写（实测）。
.norm_pinyin <- function(x) {
  x <- as.character(x)
  x <- gsub("[[:space:]]+", "", x)
  x <- tolower(x)
  x[nzchar(x)]
}

# 列值缓存（distinct 值只取一次；每列量级 herb 7k / molecule 34k / target 8.8k）
.tcm_col_values <- local({
  cache <- new.env(parent = emptyenv())
  function(col) {
    if (is.null(cache[[col]])) {
      cache[[col]] <<- tryCatch(
        tcmnetpharma:::.tcm_distinct(col),
        error = function(e) { .log_warn("col_values_fail", col = col, error = conditionMessage(e)); character(0) }
      )
    }
    cache[[col]]
  }
})

# 大小写不敏感解析：把用户输入映射到数据集里的**规范值**。
# 命中顺序：① 精确 ② 忽略大小写。返回命中的规范值（可能少于输入）。
.resolve_ci <- function(col, vals) {
  vals <- as.character(vals)
  vals <- trimws(vals)
  vals <- vals[nzchar(vals)]
  if (!length(vals)) return(character(0))
  all_v <- .tcm_col_values(col)
  if (!length(all_v)) return(vals)          # 数据不可达时不阻断，交给原路径报错
  low <- tolower(all_v)
  out <- character(0)
  for (v in vals) {
    if (v %in% all_v) { out <- c(out, v); next }
    i <- match(tolower(v), low)
    if (!is.na(i)) out <- c(out, all_v[i])
  }
  unique(out)
}

# 模糊候选：给「查不到」的用户一个可操作的下一步。
# 用**子串包含**（大小写不敏感）找最像的 n 个。
#
# ⚠️ 排序必须**确定**（2026-09-28 实测 flaky）：来源 .tcm_distinct() 虽然已
#    `ORDER BY v`，但一旦取了 head(n) 子集，子集内容就取决于行序。故这里
#    自己再排一次，且：
#      ① 分层：精确命中 > 前缀命中 > 子串命中（精确匹配永远不能被挤掉，
#         它就是用户最需要的那个候选）；
#      ② 同层按 **C 字节序**（method="radix"）—— locale 无关。若用默认
#         sort()，中文在多语言环境下排序不同 → 又一次 flaky（铁律 30/32）。
.suggest_like <- function(col, vals, n = 8L) {
  vals <- as.character(vals)
  vals <- trimws(vals)
  vals <- vals[nzchar(vals)]
  if (!length(vals)) return(character(0))
  all_v <- .tcm_col_values(col)
  if (!length(all_v)) return(character(0))
  low_all <- tolower(all_v)

  rank_hits <- function(hit, p) {
    if (!length(hit)) return(character(0))
    low <- tolower(hit)
    tier <- ifelse(low == p, 0L, ifelse(startsWith(low, p), 1L, 2L))
    hit[order(tier, low, method = "radix")]
  }

  out <- character(0)
  for (v in vals) {
    p <- tolower(v)
    if (!nzchar(p)) next
    hit <- all_v[grepl(p, low_all, fixed = TRUE)]
    out <- c(out, utils::head(rank_hits(hit, p), n))
  }
  unique(utils::head(out, n))
}

# 按查询类型归一化 payload$args。返回 list(args=, warn=)
#   warn: 供日志/前端展示的提示（如「输入已归一化」「这些值不在数据集」）
normalize_query_args <- function(fn, args) {
  warn <- character(0)
  if (is.null(args) || !is.list(args)) return(list(args = args, warn = warn))

  num_or <- function(v, dflt) {
    n <- suppressWarnings(as.numeric(v))
    if (length(n) != 1L || is.na(n)) dflt else n
  }

  if (identical(fn, "herb_target")) {
    tp <- args$type
    if (is.null(tp) || !nzchar(as.character(tp))) tp <- "Herb_cn_name"
    raw <- as.character(args$herb)
    if (identical(tp, "Herb_name_pin_yin")) {
      norm <- .norm_pinyin(raw)
      if (!identical(norm, raw[nzchar(raw)])) {
        warn <- c(warn, sprintf("拼音键已归一化（去空格/小写）：%s",
                                paste(utils::head(raw[nzchar(raw)], 5), collapse = ", ")))
      }
      args$herb <- norm
    } else {
      args$herb <- trimws(raw[nzchar(trimws(raw))])
    }
    args$type     <- tp
    args$OB.value <- num_or(args$OB.value, 30)
    args$DL.value <- num_or(args$DL.value, 0.18)

  } else if (identical(fn, "target_herb")) {
    args$gene     <- .resolve_ci("Target", args$gene)
    args$OB.value <- num_or(args$OB.value, 30)
    args$DL.value <- num_or(args$DL.value, 0.18)

  } else if (identical(fn, "molecule_serch")) {
    args$molecule <- .resolve_ci("Molecule_name", args$molecule)

  } else if (identical(fn, "target_serch")) {
    args$target <- .resolve_ci("Target", args$target)
  }

  # ---- 实体层归一（2026-10-14）--------------------------------------------
  # GUI 是**面向非技术用户的主入口**，用户输入「厚朴」时想要的是这味药的**全部**数据。
  # 而库内同一味药有多种源侧拼法（houpo / houpu）→ 精确匹配只给一半
  # （实测 厚朴：houpo 12,990 行 vs houpu 28,290 行），且用户无从知道要查两次。
  # 故 GUI 默认开启实体归一（R 接口保持默认关，向后兼容）。
  # 效果：结果多一个 `herb_id` 列、`herb` 用规范键、同一实体的重复行被折叠。
  if (fn %in% c("herb_target", "target_herb", "molecule_serch", "target_serch")) {
    args$resolve_herb <- TRUE
  }

  list(args = args, warn = warn)
}

# 依据查询类型给「查不到」的候选提示列名
.suggest_col_for <- function(fn) {
  switch(fn,
         herb_target   = "Herb_name_pin_yin",
         molecule_serch = "Molecule_name",
         target_serch  = "Target",
         target_herb   = "Target",
         NULL)
}
