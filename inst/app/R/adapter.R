# ============================================================================
# TCMNP GUI 适配层 (adapter.R)
# 统一入口：把 TCMNP 包的「三分裂返回契约」收敛成前端可消费的统一结构。
#
# 三类契约（详见 docs/GUI工具需求分析-2026-09-22.md §2）：
#   A 类「返回 ggplot」    -> rdesk_plot_to_base64()
#   B 类「直绘 grid 无返回」-> capture_grid_plot() 用 png() 包裹抓图
#   C 类「返回 data.frame」-> rdesk_df_to_list()
#
# 本文件运行在 RDesk async worker 进程内（隔离），因此：
#   - 禁止调用 app$ 任何方法
#   - 依赖包须显式 library()
#   - 入参一律经 payload 显式传入
# ============================================================================

# --- 依赖（worker 内显式加载，不依赖主进程全局环境）------------------------
suppressPackageStartupMessages({
  library(RDesk)
  library(tcmnetpharma)
  library(base64enc)
})


# ----------------------------------------------------------------------------
# list_to_df : 把前端传回的 {cols, rows} 结构还原成 data.frame（**保留列类型**）。
#
# ⚠️ 缺陷史（2026-09-28 实测）：
#   旧实现用 `vapply(..., as.character, character(1))` 构造**字符矩阵**再转 df，
#   把「所有列」都变成 character → 绘图/富集类函数拿到的 Count / p.adjust /
#   BgRatio 全是字符串，于是：
#     bar_plot    -> invalid argument to unary operator   （-Count 对字符串取负）
#     bubble_plot -> comparison (<=) is possible only for atomic and list types
#   同时旧实现直接 `as.data.frame(payload$rows)` 用于导出，会把
#   「list of named list」当成「每列一个 list 元素」→ **1 行 N 列（横版一大行）**。
#   现改为**逐列收集 + unlist**，数值列仍是 numeric。
#
# 兼容三种输入：
#   a) rows 已被 jsonlite 简化为 data.frame   -> 按 cols 重排后直接用
#   b) rows 是 list of named list（常见）    -> 逐列收集
#   c) cols 缺失                              -> 退回 names(rows[[1]])
# ----------------------------------------------------------------------------
list_to_df <- function(x, cols = NULL) {
  if (is.data.frame(x)) return(x)
  if (is.null(x) || !is.list(x)) return(NULL)

  if (is.null(cols)) cols <- x$cols
  rows <- if (!is.null(x$rows)) x$rows else if (is.null(x$cols)) x else NULL

  # a) rows 已是 data.frame（jsonlite simplifyVector=TRUE 的结果）
  if (is.data.frame(rows)) {
    if (is.null(cols) || !length(cols)) return(rows)
    cols <- as.character(cols)
    keep <- intersect(cols, names(rows))
    if (!length(keep)) return(rows)
    return(rows[, keep, drop = FALSE])
  }

  if (is.null(rows) || !is.list(rows)) rows <- list()
  if (is.null(cols) || !length(cols)) {
    if (length(rows) && is.list(rows[[1]])) cols <- names(rows[[1]])
    else return(data.frame())
  }
  cols <- as.character(cols)

  # 0 行也要给出**有名有型的空 df**（否则下游 `colnames<-` 会报 "missing names"）
  if (!length(rows)) {
    empty <- stats::setNames(
      replicate(length(cols), character(0), simplify = FALSE), cols
    )
    return(as.data.frame(empty, stringsAsFactors = FALSE))
  }

  # b) 逐列收集，保留类型
  out <- stats::setNames(vector("list", length(cols)), cols)
  for (j in seq_along(cols)) {
    col <- cols[j]
    v <- lapply(rows, function(r) {
      z <- if (is.list(r)) r[[col]] else NULL
      if (is.null(z)) NA else z
    })
    # 长度均为 1 的原子向量 -> unlist 保留 numeric/character/logical
    lens <- vapply(v, length, integer(1L))
    vv <- if (all(lens == 1L)) {
      unlist(v, use.names = FALSE)
    } else {
      vapply(v, function(z) paste(as.character(z), collapse = ";"), character(1L))
    }
    if (length(vv) != length(rows)) vv <- rep(NA, length(rows))
    out[[j]] <- vv
  }
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a


# ----------------------------------------------------------------------------
# 绘图函数「输入列契约」表
#
# 依据（2026-09-28 实测，四种查询结果喂进去全部报错；改用内置示例数据全部通过）：
#   tcm_net     需恰好 herb / molecule / target 三列（多余列已由 tcm_net 内部按名剔除）
#   bar_plot    需富集结果框：Description / Count / BgRatio / p.adjust
#   bubble_plot 需富集结果框：Description / Count / p.adjust
#   venn_plot   需两列（gene + source 语义）
# 查询结果（herb/molecule_id/molecule/target）**不满足**任何富集契约 ——
# 这正是 GUI 四种绘图全部失败的原因。
# ----------------------------------------------------------------------------
# ----------------------------------------------------------------------------
# 成分名别名层（P0，2026-09-28 boss 拍板）
#
# 背景：compat 宽表的 `Molecule_name`（即查询结果里的 `molecule` 列）混入了
# 两类不可读的名字，**根因在上游数据源**（TCMSP 官方原始 JSON 就是这样）：
#     MOL009038 -> "GBGB"          纯字母缩写
#     MOL009039 -> "ZINC00394284"  外部库编号
# 全表 1,167 个脏名 / 942,765 行（5.8%）；但按 GUI 默认口径
# （herb_target 默认 OB>=30 & DL<=0.18 过滤）只剩 13 个脏名 / 91 个成分对 /
# 88 味药（4.0%）—— 明细见 docs/mol-name-quality-audit-2026-09-28.md。
#
# 处置（P0 = **只改展示层**，不动 16M 行管道、不改 R 包导出函数的输出契约）：
# 用离线别名表把缩写/外部编号替换成 **PubChem Title**（boss 指定的权威真值）。
# PubChem 未收录者保持源库写法（表中 action=keep 的行不参与替换）。
#
# 别名表由 data-raw/tools/build_mol_name_alias.py 生成，构建时打进 bundle 的
# app/data/ 下。GUI_ENTRIES / GUI_REQUIRED 均已登记 —— 缺文件即构建失败。
# 依据：铁律 28「没有检查项 ≠ 通过」，p44 那版正是 443.6 MB 空壳包一路全绿。
# ----------------------------------------------------------------------------

.TCMNP_ALIAS_NAME <- "mol_name_alias.csv"

# 查找顺序：环境变量 > bundle 内相对路径 > 源码树 > 包内 extdata
.tcmnp_alias_path <- function() {
  env <- Sys.getenv("TCMNP_ALIAS_CSV", "")
  cand <- c(if (nzchar(env)) env,
            file.path("data", .TCMNP_ALIAS_NAME),
            file.path("gui-app", "data", .TCMNP_ALIAS_NAME),
            file.path("..", "gui-app", "data", .TCMNP_ALIAS_NAME),
            file.path("..", "..", "gui-app", "data", .TCMNP_ALIAS_NAME),
            system.file("extdata", .TCMNP_ALIAS_NAME, package = "tcmnetpharma"))
  hit <- cand[nzchar(cand) & file.exists(cand)]
  if (length(hit)) hit[[1]] else NA_character_
}

# 加载别名表 -> named character（raw_name -> PubChem Title）。
# 惰性 + 进程内缓存：worker 每个任务都会重新 source，但同进程只读一次盘。
.tcmnp_load_alias <- local({
  cache <- NULL
  function(reload = FALSE) {
    if (!is.null(cache) && !reload) return(cache)
    p <- .tcmnp_alias_path()
    if (is.na(p)) {
      cache <<- character(0)
      return(cache)
    }
    df <- .tcmnp_read_alias_csv(p)
    if (is.null(df) || !all(c("raw_name", "pubchem_title", "action") %in% names(df))) {
      cache <<- character(0)
      return(cache)
    }
    keep <- !is.na(df$action) & df$action == "replace" &
      !is.na(df$pubchem_title) & nzchar(as.character(df$pubchem_title))
    v <- as.character(df$pubchem_title[keep])
    names(v) <- as.character(df$raw_name[keep])
    v <- v[nzchar(names(v))]
    v <- v[!duplicated(names(v))]          # 一名一值；重复即取首个
    cache <<- v
    cache
  }
})

# 读别名 CSV —— **不走 read.csv(fileEncoding=...)**。
#
# ⚠️ 缺陷史（2026-09-28 实测，极其隐蔽）：
#   原实现写 `read.csv(p, fileEncoding = "UTF-8-BOM")`，期待用它去掉 BOM。
#   实际行为：`fileEncoding` 会让 R 经 **iconv 逐行转码**，而本表里有 652 行
#   含被引号包裹的标题、部分含特殊字符 → 转码在若干行后失败，R 只发出一个
#   **warning**（`invalid input found on input connection`）便**静默截断**：
#   1,168 行只读出 **3** 行！映射随后非空（所以"表能加载"的断言还是绿的），
#   但 `Gbgb`/`Fa`/`Lax` 全部查不到 —— 表现为"替换无声失效"。
#
# 现改为：读原始字节 → 显式剥 BOM → 标记 UTF-8 → 用 `text=` 解析。
# 好处：不依赖 iconv、不依赖 locale（与铁律 32 的精神一致）、有无 BOM 都能读。
.tcmnp_read_alias_csv <- function(path) {
  tryCatch({
    raw <- readBin(path, "raw", file.size(path))
    if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) {
      raw <- raw[-(1:3)]
    }
    txt <- rawToChar(raw)
    Encoding(txt) <- "UTF-8"
    utils::read.csv(text = txt, stringsAsFactors = FALSE, check.names = FALSE)
  }, error = function(e) NULL)
}

# 把查询结果里的成分名替换为规范名。
# 返回 list(df=替换后的 df, n=替换行数, total=参与比对的行数)
.tcmnp_apply_alias <- function(df, col = "molecule") {
  out <- list(df = df, n = 0L, total = 0L)
  if (is.null(df) || !is.data.frame(df) || !nrow(df) || !col %in% names(df)) {
    return(out)
  }
  alias <- .tcmnp_load_alias()
  if (!length(alias)) return(out)
  v <- as.character(df[[col]])
  out$total <- length(v)
  hit <- !is.na(v) & v %in% names(alias)
  if (any(hit)) {
    df[[col]] <- v
    df[[col]][hit] <- unname(alias[v[hit]])
    out$n <- sum(hit)
  }
  out$df <- df
  out
}

# 反向映射：规范名 -> 源库写法。
#
# 为什么必须有：展示层把 "Gbgb" 换成了 "Ginkgolide B" 之后，用户若**直接拿
# 界面上看到的名字**去搜（这是最自然的动作），而数据库里存的仍是 "Gbgb"，
# 就会 0 结果 —— 看起来像是「P0 引入了新 bug」。故在**输入侧**先翻回源库写法。
# 同键冲突（多个缩写映射到同一个 Title）取首个，与正向映射保持对称。
.tcmnp_alias_reverse <- local({
  cache <- NULL
  function(reload = FALSE) {
    if (!is.null(cache) && !reload) return(cache)
    fwd <- .tcmnp_load_alias(reload = reload)
    if (!length(fwd)) {
      cache <<- character(0)
      return(cache)
    }
    rev <- names(fwd)
    names(rev) <- unname(fwd)
    rev <- rev[nzchar(names(rev))]
    rev <- rev[!duplicated(names(rev))]
    cache <<- rev
    cache
  }
})

# 输入侧：把用户输入的**规范名**翻回源库写法（没找到的原样返回）。
# 抽成独立函数是为了**可测** —— 内联在 worker 的 run_query_impl 里测不到。
.tcmnp_alias_map_input <- function(vals) {
  vals <- as.character(vals)
  if (!length(vals)) return(vals)
  rev <- .tcmnp_alias_reverse()
  if (!length(rev)) return(vals)
  hit <- !is.na(vals) & vals %in% names(rev)
  if (any(hit)) vals[hit] <- unname(rev[vals[hit]])
  vals
}


# ============================================================================
# 配色体系白名单（2026-10-22）
#
# 与包内 `.tcm_palette_db` 的键**必须完全一致**，由 tests/test-style-presets.R
# 做双向断言（前端常量 ⊆ 包键 且 包键 ⊆ 前端常量）。硬编码在这里而不是运行时
# 从包里读，是为了让前端契约在包未加载时也可读；一致性交给测试守。
# ============================================================================
.TCMNP_PALETTE_CHOICES <- c(
  "npg", "aaas", "lancet", "jama", "nejm", "jco",   # 期刊/机构色板
  "okabe",                                          # 色盲友好
  "set2", "tableau",                                # 通用分类
  "viridis", "rdbu", "spectral", "ylgnbu"           # 连续/发散
)

# 配色目录（name / label / short / source / kind），供前端渲染下拉分组与出处。
#
# ⚠️ 必须返回 **list of named list**，不能返回 data.frame：
#    RDesk 的 rdesk_send_cmd 用 `jsonlite::toJSON(msg, auto_unbox = TRUE)`，
#    默认 `dataframe = "cols"` -> data.frame 会序列化成**列式对象**
#    `{"name":[...],"label":[...]}`，前端 `cat[i].name` 永远取不到，
#    结果所有色板的 kind 都退回 'qual'，连续/发散色板被错分到「分类色」组
#    （2026-10-22 写这段时差点踩到：前端有兜底表，所以「颜色能用、分组错」
#     这种半坏状态不会有任何报错）。
#    每条一个 named list -> toJSON 得到对象数组 `[{...},{...}]`，按 idx 取字段可用。
# 包未加载时退回只有名字的最小目录 —— 宁可少显示出处，不能让绘图页起不来。
.tcmnp_palette_catalog <- function() {
  fallback <- function(nms) {
    lapply(nms, function(n) list(name = n, label = n, short = n,
                                 source = "", kind = "qual"))
  }
  if (!requireNamespace("tcmnetpharma", quietly = TRUE)) {
    return(fallback(.TCMNP_PALETTE_CHOICES))
  }
  info <- tryCatch(tcmnetpharma::tcm_palette_names(names_only = FALSE),
                   error = function(e) NULL)
  if (is.null(info) || !nrow(info)) return(fallback(.TCMNP_PALETTE_CHOICES))
  # 按契约常量顺序输出（前端分组顺序依赖它），不在契约里的丢弃
  info <- info[info$name %in% .TCMNP_PALETTE_CHOICES, , drop = FALSE]
  info <- info[match(.TCMNP_PALETTE_CHOICES, info$name), , drop = FALSE]
  info <- info[!is.na(info$name), , drop = FALSE]
  lapply(seq_len(nrow(info)), function(i) {
    list(name = as.character(info$name[[i]]),
         label = as.character(info$label[[i]]),
         kind = as.character(info$kind[[i]]),
         source = as.character(info$source[[i]]),
         n = as.integer(info$n[[i]]))
  })
}

# 富集类图的「示例数据」哨兵（2026-10-28）
#
# 背景：cir_plot / go_barplot / go_dotplot / pathway_ccplot 四条契约原本写
# `sample = "kegg.filter"` —— 那是 clusterProfiler 教程里的示例对象，
# **本包没有这个数据集**（包内 20 个数据集里不存在）→ `get_sample_df()` 永远
# 返回 NULL，前端选「示例」只会得到 "no sample for cir_plot" 这种自解不了的报错。
#
# 为什么不补一个包内示例：富集结果的 ID/Description 依赖 KEGG / GO 的**版本**，
# 本包刻意不随包分发（见 inst/extdata/DATA-README.md 的许可与版本策略），
# 而包内基因集只有 term→gene 两列（没有通路名），拼出来的示例只能显示
# "GO:0000009" 这种 ID，反而误导。
# 因此显式登记为「该图不内置示例」，由后端给出**可执行**的指引，而不是假装有。
.TCMNP_SAMPLE_LIVE_ENRICH <- "live_enrich"

#' 取该图的示例数据（无内置示例时返回 NULL）
#' @noRd
.tcmnp_sample_is_live <- function(fn) {
  spec <- .TCMNP_PLOT_CONTRACT[[fn]]
  !is.null(spec) && identical(as.character(spec$sample)[1L],
                              .TCMNP_SAMPLE_LIVE_ENRICH)
}

#' 无内置示例时的可执行提示
#' @noRd
.tcmnp_sample_note <- function(fn) {
  spec <- .TCMNP_PLOT_CONTRACT[[fn]]
  note <- if (!is.null(spec$sample_note)) as.character(spec$sample_note)[1L] else
    "该图不内置示例数据"
  sprintf("%s\uff1a%s", fn, note)
}

.TCMNP_PLOT_CONTRACT <- list(
  # ==========================================================================
  # 绘图能力卡（2026-10-20 重构）
  #
  # 每条除列契约外，还登记**这张图的容量与成本** —— 同一套参数对不同图意味着
  # 完全不同的事（实测：top=10 对 go_barplot 合适、pathway_ccplot 勉强、
  # pathway_cirplot 直接崩）。
  #   shape     : 能吃哪种数据形状（前端据此过滤「这份数据能画哪些图」）
  #   max_items : 容量硬上限，超出由后端**自动截断并回报 note**（不静默丢数据）
  #   cost      : low / mid，前端据此提示「约 N 秒」
  #   canvas    : auto（按行数算高）/ square（方形，环形与网络用）
  #   styles    : 该图支持的出图风格（与包函数 formals 的 choices **必须一致**，
  #               由 tests/test-style-presets.R 双向断言）。缺省 = 不支持 style。
  #
  # 2026-10-20 按 boss 决策**下线 3 个重复图型**（R 包 API 保留，仅 GUI 不暴露）：
  #   bubble_plot / dot_plot（富集排行已有 go_barplot + go_dotplot，绘图页留 bar_plot）
  #   tcm_alluvial（与 tcm_sankey 同数据同渲染，留 sankey）
  # ==========================================================================
  # 药-成分-靶点 网络图
  tcm_net = list(
    required = c("herb", "molecule", "target"), ncol_min = 3L,
    hint = "\u4e09\u5217\u7f51\u7edc\u8868\uff08herb / molecule / target\uff09",
    sample = "network_data",
    arg = "network.data", capture = "ggplot",
    shape = "network3", max_items = 500L, cost = "low", canvas = "square",
    styles = c("default", "journal", "cytoscape", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  # PPI 蛋白互作网络
  ppi_plot = list(
    required = c("node1", "node2"), ncol_min = 2L,
    hint = "PPI \u8fb9\u8868\uff08node1 / node2\uff0c\u53ef\u9009 combined_score\uff09",
    sample = "ppi_data",
    arg = "data", capture = "ggplot",
    shape = "ppi", max_items = 300L, cost = "low", canvas = "square",
    styles = c("default", "journal", "cytoscape", "presentation",
               "hub30", "module", "minimal"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  # 度分布（找核心节点）
  degree_plot = list(
    required = c("herb", "molecule", "target"), ncol_min = 3L,
    hint = "\u4e09\u5217\u7f51\u7edc\u8868\uff08herb / molecule / target\uff09",
    sample = "network_data",
    arg = "data", capture = "ggplot",
    shape = "network3", max_items = 30L, cost = "low", canvas = "auto",
    styles = c("default", "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  # 桑基图（多层级流向）
  tcm_sankey = list(
    required = c("herb", "molecule", "target"), ncol_min = 3L,
    hint = "\u591a\u5c42\u7ea7\u8868\uff08>= 3 \u5217\uff0c\u5982 herb / molecule / target\uff09",
    sample = "sankey_data",
    arg = "data_sankey", capture = "ggplot",
    shape = "network3", max_items = 50L, cost = "low", canvas = "auto",
    styles = c("default", "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  # TF-靶点环形图
  tf_cirplot = list(
    required = c("TF", "Target"), ncol_min = 2L,
    hint = "TF-\u9776\u70b9\u4e24\u5217\u8868\uff08TF / Target\uff09",
    sample = "tf_data",
    arg = "data", capture = "grid",
    shape = "tf", max_items = 150L, cost = "mid", canvas = "square"
  ),

  # 富集条形图（通用）—— 2026-10-23 按 boss 决策**从 GUI 下线**：
  #   与富集页的 go_barplot 数据同源（富集结果会 pushDataset 进绘图页），
  #   而 go_barplot 能力更强（本体三色 / BP-CC-MF 分段 / 文献横条·显著渐变 /
  #   GeneRatio / 配色体系），bar_plot 都不具备 -> 留着只会让人选错。
  #   **包 API 保留**（R/bar_plot.R 未删），只是绘图页不再暴露。
  # 富集环形图（保留：无对应专页图，环形条形有独立价值）
  # ⚠️ 2026-10-23 补登记 ID / GeneRatio：cir_plot.R 实际还用这两列
  #    （cir_plot.R:108 用 ID 做行名、:93 用 GeneRatio 拆 DEGnum），
  #    原契约没登记 -> 缺列时契约校验放行、绘图才报错（铁律 28：假通过）。
  cir_plot = list(
    required = c("ID", "Description", "GeneRatio", "Count", "BgRatio", "p.adjust"),
    ncol_min = 4L,
    hint = "\u5bcc\u96c6\u7ed3\u679c\u6846\uff08ID / Description / GeneRatio / Count / BgRatio / p.adjust\uff09",
    sample = .TCMNP_SAMPLE_LIVE_ENRICH,
    sample_note = "\u5bcc\u96c6\u7ed3\u679c\u968f KEGG / GO \u7248\u672c\u53d8\u5316\uff0c\u4e0d\u968f\u5305\u5206\u53d1\uff1b\u8bf7\u5230\u300c\u5bcc\u96c6\u300d\u9875\u8dd1\u51fa\u7ed3\u679c\uff0c\u6216\u4e0a\u4f20\u81ea\u5df1\u7684\u8868",
    arg = "data", capture = "grid",
    shape = "enrich", max_items = 10L, cost = "mid", canvas = "square"
  ),

  # 韦恩图
  venn_plot = list(
    required = c(character(0)), ncol_min = 2L,
    hint = "\u4e24\u5217\uff08gene + source \u8bed\u4e49\uff09",
    sample = "venn_data",
    arg = "data", capture = "mixed",
    shape = "venn2", max_items = NA_integer_, cost = "low", canvas = "square"
  ),

  # ==========================================================================
  # 富集专属图型（2026-10-23 按 boss 决策并入绘图页，实现「绘图」单一入口）
  #
  # 与富集页的 .TCMNP_ENRICH_PLOT 同源，但这里归入绘图页下拉：
  #   go_barplot / go_dotplot 的 sources 放宽到全部富集来源（包层经
  #   .tcm_inject_group_key 在无 ONTOLOGY 时退化为按 source 单色/不分面）；
  #   pathway_ccplot 只吃 reactome/wikipathways（通路-基因网络，GO/KEGG 语义不符）。
  # ⚠️ first_arg 差异：go_barplot/go_dotplot 首参是 go.diff（不是 data），
  #   pathway_ccplot 首参是 data —— 用 arg 字段登记，run_plot_impl 据此取数。
  # ==========================================================================
  go_barplot = list(
    required = c("Description", "p.adjust", "Count"), ncol_min = 3L,
    hint = "\u5bcc\u96c6\u7ed3\u679c\u6846\uff08Description / p.adjust / Count\uff09",
    sample = .TCMNP_SAMPLE_LIVE_ENRICH,
    sample_note = "\u5bcc\u96c6\u7ed3\u679c\u968f KEGG / GO \u7248\u672c\u53d8\u5316\uff0c\u4e0d\u968f\u5305\u5206\u53d1\uff1b\u8bf7\u5230\u300c\u5bcc\u96c6\u300d\u9875\u8dd1\u51fa\u7ed3\u679c\uff0c\u6216\u4e0a\u4f20\u81ea\u5df1\u7684\u8868",
    arg = "go.diff", capture = "ggplot",
    shape = "enrich", sources = c("go", "kegg", "reactome", "wikipathways"),
    max_items = 30L, cost = "low", canvas = "auto",
    styles = c("default", "classic", "grouped", "significance",
               "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  go_dotplot = list(
    required = c("Description", "p.adjust", "Count", "BgRatio"), ncol_min = 4L,
    hint = "\u5bcc\u96c6\u7ed3\u679c\u6846\uff08Description / p.adjust / Count / BgRatio\uff09",
    sample = .TCMNP_SAMPLE_LIVE_ENRICH,
    sample_note = "\u5bcc\u96c6\u7ed3\u679c\u968f KEGG / GO \u7248\u672c\u53d8\u5316\uff0c\u4e0d\u968f\u5305\u5206\u53d1\uff1b\u8bf7\u5230\u300c\u5bcc\u96c6\u300d\u9875\u8dd1\u51fa\u7ed3\u679c\uff0c\u6216\u4e0a\u4f20\u81ea\u5df1\u7684\u8868",
    arg = "go.diff", capture = "ggplot",
    shape = "enrich", sources = c("go", "kegg", "reactome", "wikipathways"),
    max_items = 30L, cost = "low", canvas = "auto",
    styles = c("default", "genratio", "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),

  pathway_ccplot = list(
    required = c("ID", "Description", "geneID", "p.adjust"), ncol_min = 4L,
    hint = "\u901a\u8def\u5bcc\u96c6\u7ed3\u679c\u6846\uff08ID / Description / geneID / p.adjust\uff09",
    sample = .TCMNP_SAMPLE_LIVE_ENRICH,
    sample_note = "\u5bcc\u96c6\u7ed3\u679c\u968f KEGG / GO \u7248\u672c\u53d8\u5316\uff0c\u4e0d\u968f\u5305\u5206\u53d1\uff1b\u8bf7\u5230\u300c\u5bcc\u96c6\u300d\u9875\u8dd1\u51fa\u7ed3\u679c\uff0c\u6216\u4e0a\u4f20\u81ea\u5df1\u7684\u8868",
    arg = "data", capture = "ggplot",
    shape = "enrich", sources = c("reactome", "wikipathways"),
    max_items = 10L, cost = "mid", canvas = "square",
    node_text = TRUE
  )

)

# 返回 list(ok=, missing=, hint=, ncol=, known=)
check_plot_contract <- function(fn, data) {
  spec <- .TCMNP_PLOT_CONTRACT[[fn]]
  if (is.null(spec)) {
    return(list(ok = FALSE, known = FALSE, missing = character(0),
                hint = "", ncol = NA_integer_))
  }
  if (is.null(data)) {
    return(list(ok = FALSE, known = TRUE, missing = spec$required,
                hint = spec$hint, ncol = NA_integer_))
  }
  nm <- names(data)
  miss <- setdiff(spec$required, nm)
  ok <- length(miss) == 0L && ncol(data) >= spec$ncol_min
  if (!ok && !length(miss)) miss <- character(0)
  list(ok = ok, known = TRUE, missing = miss, hint = spec$hint,
       ncol = ncol(data), sample = spec$sample)
}

# 取内置示例数据（绘图在「用户没选对数据」时的兜底/推荐来源）
get_sample_df <- function(fn) {
  spec <- .TCMNP_PLOT_CONTRACT[[fn]]
  if (is.null(spec) || is.null(spec$sample)) return(NULL)
  # 富集类图的哨兵：不是数据集名，按设计没有示例（见 .TCMNP_SAMPLE_LIVE_ENRICH）
  if (identical(as.character(spec$sample)[1L], .TCMNP_SAMPLE_LIVE_ENRICH)) {
    return(NULL)
  }
  tryCatch(getExportedValue("tcmnetpharma", spec$sample), error = function(e) NULL)
}



# ----------------------------------------------------------------------------
# G6 富集：结果扁平化 + 富集绘图注册表
#
# tcm_enrich() 返回「按来源命名的 enrichResult 列表」（go / reactome /
# wikipathways）。前端要的是一张可展示、可按来源筛选绘图的统一表，故先扁平化
# 合并，追加 source 列；绘图时再按来源过滤喂给对应 plot 函数。
#
# ⚠️ 关键：go_barplot / go_dotplot 的首参是 go.diff（且依赖 @result 的
#    ONTOLOGY 列做分面）；pathway_ccplot / pathway_cirplot 的首参是 data，
#    且依赖 ID / Description / geneID。两类函数**不能混喂**——故用
#    .TCMNP_ENRICH_PLOT 显式登记「首参名 + 接受来源 + 列契约」，由
#    run_enrich_plot_impl 据此分发，绝不静默猜参数。
# ----------------------------------------------------------------------------

# 把 tcm_enrich() 返回的 enrichResult 列表合并成一张 data.frame，
# 追加 source 列（go / reactome / wikipathways / kegg）。空结果返回 0 行 data.frame。
#
# ⚠️ 2026-10-23：保留 KEGG 缓存快照日期。tcm_kegg.R 把 attr(er, "kegg_snapshot")
# 挂在 kegg 的 enrichResult 上（结果随 KEGG 版本变化，不显示则结果不可复现），
# 旧实现只读 e@result 把这个 attribute 丢了。现挂回输出 df 的
# attr(out, "kegg_snapshot")，供 run_enrich_impl 传给前端、失败时展示缓存日期。
flatten_enrich_to_df <- function(res_list) {
  if (!is.list(res_list) || !length(res_list)) return(data.frame())
  parts <- list()
  kegg_snap <- NULL
  for (nm in names(res_list)) {
    e <- res_list[[nm]]
    if (is.null(e) || !inherits(e, "enrichResult")) next
    if (identical(nm, "kegg")) {
      s <- attr(e, "kegg_snapshot", exact = TRUE)
      if (!is.null(s)) kegg_snap <- as.character(s)[[1]]
    }
    d <- tryCatch(e@result, error = function(er) NULL)
    if (is.null(d) || !is.data.frame(d) || nrow(d) == 0L) next
    d$source <- rep(as.character(nm), nrow(d))
    parts[[nm]] <- d
  }
  if (!length(parts)) return(data.frame())
  out <- tryCatch(dplyr::bind_rows(parts), error = function(er) do.call(rbind, parts))
  if (!is.null(kegg_snap)) attr(out, "kegg_snapshot") <- kegg_snap
  out
}

# 富集绘图函数注册表（首参名 + 接受来源 + 列契约 + 抓图方式）。
# required 用于 run_enrich_plot_impl 的「喂数前契约校验」，避免把 GO 表喂给
# pathway 图（或反之）导致的静默乱图 / 报错。
# capture: "ggplot" -> run_and_capture（函数返回 ggplot）；
#          "grid"   -> run_plot_captured（函数直绘、返回 NULL，需 png 包裹）。
# ⚠️ pathway_cirplot 内部直绘（circlize/ggraph）不返回 ggplot 对象，必须走
#    grid 抓图；pathway_ccplot 返回 ggplot 对象，走 ggplot 抓图。
.TCMNP_ENRICH_PLOT <- list(
  # max_items = 这张图的容量硬上限（超出自动截断并回报 note）。
  # test: pathway_cirplot 在 top>=6 直接崩（gap.degree 超 360°），top=5 已要 14 秒
  # → 2026-10-20 按 boss 决策**下线**（绘图页保留通用 cir_plot）。
  go_barplot = list(
    first_arg = "go.diff", sources = c("go", "kegg", "reactome", "wikipathways"),
    capture = "ggplot",
    # ⚠️ 2026-10-23 sources 放宽：不再限定 GO。KEGG/Reactome/Wiki 无 ONTOLOGY
    #    列，包内 go_barplot 经 .tcm_inject_group_key 退化为「按 source 单色 /
    #    不分面」，条目与统计口径不变（设计 doc §2）。required 仍列 ONTOLOGY？
    #    —— 不列：无 ONTOLOGY 是合法输入（靠注入兜底），契约只断言真正必要的列。
    required = c("Description", "p.adjust", "Count"),
    max_items = 30L, cost = "low", canvas = "auto",
    # 文献形制（2026-10-22 调研）：general bar 是 GO 富集最常用形式
    #   classic      Count 长度 + 本体三色 + 条端标数（clusterProfiler 观感）
    #   grouped      BP/CC/MF 分面 + p.adjust 渐变（三合一图）
    #   significance -log10(p) 长度与渐变（单图）
    styles = c("default", "classic", "grouped", "significance",
               "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),
  go_dotplot = list(
    first_arg = "go.diff", sources = c("go", "kegg", "reactome", "wikipathways"),
    capture = "ggplot",
    # sources 放宽口径同上（go_barplot）；required 不再列 ONTOLOGY。
    required = c("Description", "p.adjust", "Count", "BgRatio"),
    max_items = 30L, cost = "low", canvas = "auto",
    # genratio = 文献最常用的 GeneRatio 横轴（clusterProfiler dotplot 口径）
    styles = c("default", "genratio", "journal", "presentation"),
    palettes = .TCMNP_PALETTE_CHOICES
  ),
  pathway_ccplot = list(
    first_arg = "data", sources = c("reactome", "wikipathways"), capture = "ggplot",
    required = c("ID", "Description", "geneID", "p.adjust"),
    # canvas = square：它是**环形**通路-基因网络，按行数拉高只会把圆压扁
    # （2026-10-20 boss 实测：只给了 8x6.6 英寸，中心通路名全挤在一起）
    max_items = 10L, cost = "mid", canvas = "square",
    # 节点数随基因数暴涨 -> 字号要按节点数自适应（否则标签互相压）
    node_text = TRUE
  )
)

# 取富集绘图契约（供前端 hint / 后端校验复用）
enrich_plot_contract <- function() .TCMNP_ENRICH_PLOT


# ----------------------------------------------------------------------------
# G1 拓扑模块识别：绘图函数注册表
#
# module_barplot  首参 modules（模块汇总表：module / size / hub / top_targets …）；
# module_netplot  首参 network.data（herb/molecule/target 三元组，内部自行构图着色）。
# 两类函数首参不同，由 run_topology_plot_impl 按 first_arg 取对应 df 后分发，
# 绝不静默猜参数；required 用于「喂数前契约校验」。
# ----------------------------------------------------------------------------
.TCMNP_TOPOLOGY_PLOT <- list(
  module_barplot = list(
    first_arg = "modules", sources = "modules", capture = "ggplot",
    required = c("module", "size")
  ),
  module_netplot = list(
    first_arg = "network.data", sources = "network", capture = "ggplot",
    required = c("herb", "molecule", "target"),
    # 2026-10-27 补登记 styles：包函数确有 style 形参（4 档），原先没写进契约，
    # test-style-presets.R 的双向断言就因 spec$styles 为 NULL 而 next 跳过 ——
    # 「没检查」和「检查通过」在汇报里长得一样（铁律 28）。补上后该图也纳入
    # 契约↔formals 一致性校验。
    # 注：拓扑页当前只开放 algorithm 一个方法学参数，style 走库默认值；
    #     本字段声明的是**包函数能力**，不是「界面已提供该控件」。
    styles = c("default", "journal", "cytoscape", "presentation")
  )
)

# 取拓扑绘图契约（供前端 hint / 后端校验复用）
topology_plot_contract <- function() .TCMNP_TOPOLOGY_PLOT


# ----------------------------------------------------------------------------
# capture_grid_plot : B 类直绘型抓图（png 设备包裹 -> base64）
#
# 适用：venn_plot(type=2, UpSetR)、cir_plot、go_cir 等内部 grid.draw/circlize/
#       ComplexHeatmap/chordDiagram 直接绘制、函数自身无返回值的绘图函数。
#
# 注意：必须显式 res（默认 72 会糊）；circlize/UpSetR 用 base graphics 的
#       png() 设备，不是 ggsave。
# ----------------------------------------------------------------------------
capture_grid_plot <- function(fn, args = list(), width = 8, height = 6, res = 120) {
  tmp <- tempfile(fileext = ".png")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)

  ok <- tryCatch({
    grDevices::png(tmp, width = width, height = height, units = "in", res = res)
    do.call(fn, args)
    grDevices::dev.off()
    TRUE
  }, error = function(e) {
    # 若绘图中途报错，确保设备被关闭，避免后续 png 写不进
    try(grDevices::dev.off(), silent = TRUE)
    message("[tcmnetpharma-GUI] capture_grid_plot failed: ", conditionMessage(e))
    FALSE
  })

  if (isTRUE(ok) && file.exists(tmp) && file.info(tmp)$size > 0) {
    raw <- readBin(tmp, "raw", file.info(tmp)$size)
    return(paste0("data:image/png;base64,", base64enc::base64encode(raw)))
  }
  NULL  # 抓图失败 -> 返回 NULL，由调用方决定如何报错
}


# ----------------------------------------------------------------------------
# run_and_capture : 统一执行一个 TCMNP 函数，按 capture_hint 分派输出。
#
# @param fn          函数名（字符）或函数对象
# @param args        传给 fn 的具名参数 list
# @param capture_hint  "auto" | "ggplot" | "table" | "grid"
#                     auto = 按返回值 class 自动推断（ggplot / data.frame / NULL）
#                     显式指定可覆盖自动推断（如 venn_plot(type=1) 强制走 grid）
#
# @return 统一结构 list(ok=TRUE/FALSE, kind="table"|"image", table=, image=, error=)
# ----------------------------------------------------------------------------
run_and_capture <- function(fn, args = list(), capture_hint = "auto",
                            width = 8, height = 6, dpi = 96) {
  result <- tryCatch(do.call(fn, args), error = function(e) e)

  if (inherits(result, "error")) {
    return(list(ok = FALSE, kind = NULL, table = NULL, image = NULL,
                error = conditionMessage(result)))
  }

  # capture_hint 解析：显式 > 自动推断
  if (identical(capture_hint, "auto")) {
    capture_hint <- if (inherits(result, "ggplot")) {
      "ggplot"
    } else if (is.data.frame(result)) {
      "table"
    } else if (is.null(result)) {
      "grid"
    } else {
      "table"   # 兜底：非 ggplot 非 NULL 的对象（如字符、列表）按表格序列化
    }
  }

  switch(
    capture_hint,
    ggplot = {
      img <- tryCatch(
        # 尺寸可调：固定 8x6 在「30 行标签」的图上会把 y 轴文字压成一团
        # （2026-10-19 boss 实测 GO 富集柱状图重叠）→ 由调用方按行数算 height。
        rdesk_plot_to_base64(result, width = width, height = height, dpi = dpi),
        error = function(e) NULL
      )
      if (is.null(img)) {
        list(ok = FALSE, kind = "image", table = NULL, image = NULL,
             error = "plot_to_base64 failed")
      } else {
        list(ok = TRUE, kind = "image", table = NULL, image = img, error = NULL)
      }
    },
    table = {
      # P0 展示层：把成分名缩写/外部库编号替换为 PubChem 规范名
      # （只在这一步改**展示值**，不改数据、不改包 API —— 见本文件别名层注释）
      ap <- .tcmnp_apply_alias(result)
      list(ok = TRUE, kind = "table",
           table = rdesk_df_to_list(ap$df), image = NULL, error = NULL,
           alias_replaced = ap$n, alias_total = ap$total)
    },
    grid = {
      # 无返回的直绘型：本应由调用方用 capture_grid_plot 包裹后再进 run_and_capture，
      # 这里兜底提示，避免静默吞掉。
      list(ok = FALSE, kind = "image", table = NULL, image = NULL,
           error = "grid-type function must be wrapped by capture_grid_plot()")
    },
    # 未知 hint 一律报错，不静默
    list(ok = FALSE, kind = NULL, table = NULL, image = NULL,
         error = paste("unknown capture_hint:", capture_hint))
  )
}


# ----------------------------------------------------------------------------
# run_plot_captured : 面向「直绘型 B 类」的高层入口。
# 内部用 capture_grid_plot 抓图，返回与 run_and_capture 一致的统一结构。
# ----------------------------------------------------------------------------
run_plot_captured <- function(fn, args = list(), width = 8, height = 6, res = 120) {
  img <- capture_grid_plot(fn, args, width = width, height = height, res = res)
  if (is.null(img)) {
    list(ok = FALSE, kind = "image", table = NULL, image = NULL,
         error = "grid plot capture failed")
  } else {
    list(ok = TRUE, kind = "image", table = NULL, image = img, error = NULL)
  }
}
