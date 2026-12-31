# ============================================================================
# 出图风格预设的性质测试（2026-10-22）
#
# 为什么要性质测试而不是「跑一遍不报错就行」：
#   style 的**承诺**只有一条 —— 「只改视觉，不改数据与统计口径」。只断言
#   "出图成功" 会让「某风格悄悄少画了一半条目」这类缺陷全绿通过。
#   故每个风格都断言：图对象里承载的条目集合与 default **完全一致**。
#
# 断言清单：
#   A) 契约 styles ⊆ 包函数 formals 的 choices（双向一致，防前端发非法值）
#   B) go_barplot 6 种风格：都是 ggplot，且 y 轴条目集合 == default 的集合
#   C) go_dotplot 4 种风格：同上
#   D) bar_plot / degree_plot / tcm_sankey 的 journal/presentation 出图成功
#   E) 非法 style 被 match.arg 拒绝（不是静默出图）
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-style-presets.R"
# ============================================================================

options(warn = 1)
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")

if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a
if (!exists("async_progress", mode = "function"))
  async_progress <- function(p, msg) invisible(NULL)

suppressPackageStartupMessages({
  source(file.path(app_dir, "R", "adapter.R"))
  source(file.path(app_dir, "R", "query-args.R"))
  source(file.path(app_dir, "R", "log.R"))
  source(file.path(app_dir, "R", "server.R"))
})

PASS <- 0L; FAIL <- 0L
check <- function(name, cond, detail = "") {
  if (isTRUE(cond)) { PASS <<- PASS + 1L; cat(sprintf("[PASS] %s\n", name)) }
  else { FAIL <<- FAIL + 1L; cat(sprintf("[FAIL] %s %s\n", name, detail)) }
}

ns <- asNamespace("tcmnetpharma")

cat("=== A) 契约 styles 与函数 formals 必须一致 ===\n")
choices_of <- function(fn) {
  f <- getExportedValue("tcmnetpharma", fn)
  d <- formals(f)$style
  if (is.null(d)) return(character(0))
  eval(d, envir = environment(f))
}
all_specs <- c(.TCMNP_PLOT_CONTRACT, .TCMNP_ENRICH_PLOT, .TCMNP_TOPOLOGY_PLOT)
for (nm in names(all_specs)) {
  sp <- all_specs[[nm]]
  if (is.null(sp$styles)) next
  ch <- tryCatch(choices_of(nm), error = function(e) character(0))
  check(sprintf("%s: 契约 styles 全部出现在 formals", nm),
        all(sp$styles %in% ch),
        sprintf("契约=%s / 函数=%s", paste(sp$styles, collapse = ","),
                paste(ch, collapse = ",")))
  check(sprintf("%s: formals 全部登记进契约", nm),
        all(ch %in% sp$styles),
        sprintf("函数=%s / 契约=%s", paste(ch, collapse = ","),
                paste(sp$styles, collapse = ",")))
}

cat("\n=== B/C) GO 图各风格：条目集合必须与 default 完全一致 ===\n")
# 用真实富集结果（离线 GO 即可）
res <- tryCatch({
  data(xfbdf, package = "tcmnetpharma", envir = environment())
  tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human",
             pvalueCutoff = 0.05, qvalueCutoff = 0.2)
}, error = function(e) NULL)
go <- if (!is.null(res) && !is.null(res$go)) res$go else NULL

if (is.null(go)) {
  cat("SKIP: 富集结果不可用（数据未构建）\n")
} else {
  # 取图里承载的条目集合。
  # 兼容版：grouped 曾在 2026-10-23 上午返回过 patchwork（三段各自独立色阶），
  # 它没有单一 $data —— `p$data` 只拿到第一段（BP）的条目，会让「条目集合
  # 一致」断言变成假失败。同日下午改为「按 BP/CC/MF 三色、柱状图不用色阶」，
  # 又变回普通 ggplot。这里两种情况都兜住：
  #   patchwork -> 穿透子图取并集；普通 ggplot -> 直接取 $data。
  # 反过来若某天 $data 变 NULL，两边都空又会假通过，一并防住。
  items_of <- function(p) {
    one <- function(sp) {
      d <- tryCatch(sp$data, error = function(e) NULL)
      if (is.null(d) || !is.data.frame(d) || !"Description" %in% names(d)) {
        return(character(0))
      }
      as.character(d$Description)
    }
    if (inherits(p, "patchwork")) {
      n <- tryCatch(length(p), error = function(e) 0L)
      if (!is.numeric(n) || n < 1L) return(character(0))
      parts <- lapply(seq_len(n), function(i) one(tryCatch(p[[i]],
                                                           error = function(e) NULL)))
      return(sort(unique(unlist(parts, use.names = FALSE))))
    }
    sort(unique(one(p)))
  }

  bar_styles <- c("default", "classic", "grouped", "significance",
                  "journal", "presentation")
  bar_ref <- NULL
  for (st in bar_styles) {
    p <- tryCatch(go_barplot(go, top = 5, style = st), error = function(e) e)
    ok <- inherits(p, "ggplot")
    check(sprintf("go_barplot(style=%s) 出图", st), ok,
          if (ok) "" else conditionMessage(p))
    if (ok) {
      it <- items_of(p)
      if (is.null(bar_ref)) {
        bar_ref <- it
      } else {
        check(sprintf("go_barplot(style=%s) 条目集合与 default 一致", st),
              identical(it, bar_ref),
              sprintf("差异：%d 条", length(setdiff(it, bar_ref)) + length(setdiff(bar_ref, it))))
      }
    }
  }

  # boss 2026-10-23 决定「柱状图不用色阶」—— GUI 侧也锁一道，防止以后有人
  # 把 scale_fill_gradientn 加回去而测试只说"能出图"就放过。
  fill_scale_of <- function(p) {
    sc <- p$scales$scales[vapply(p$scales$scales,
                                 function(x) "fill" %in% x$aesthetics, logical(1))]
    if (!length(sc)) return(NULL)
    sc[[1]]
  }
  for (st in c("classic", "grouped", "significance")) {
    p <- tryCatch(go_barplot(go, top = 3, style = st), error = function(e) e)
    sc <- if (inherits(p, "ggplot")) fill_scale_of(p) else NULL
    check(sprintf("go_barplot(style=%s) 用离散色（不用色阶）", st),
          !is.null(sc) && inherits(sc, "ScaleDiscrete") &&
            !inherits(sc, "ScaleContinuous"),
          if (is.null(sc)) "取不到 fill 标度" else paste(class(sc), collapse = "/"))
  }

  dot_styles <- c("default", "genratio", "journal", "presentation")
  dot_ref <- NULL
  for (st in dot_styles) {
    p <- tryCatch(go_dotplot(go, top = 5, style = st), error = function(e) e)
    ok <- inherits(p, "ggplot")
    check(sprintf("go_dotplot(style=%s) 出图", st), ok,
          if (ok) "" else conditionMessage(p))
    if (ok) {
      it <- items_of(p)
      if (is.null(dot_ref)) {
        dot_ref <- it
      } else {
        check(sprintf("go_dotplot(style=%s) 条目集合与 default 一致", st),
              identical(it, dot_ref),
              sprintf("差异：%d 条", length(setdiff(it, dot_ref)) + length(setdiff(dot_ref, it))))
      }
    }
  }
}

cat("\n=== D) 其余图：journal / presentation 出图且条目不变 ===\n")
enrich_df <- tryCatch({
  if (!is.null(go)) go@result else NULL
}, error = function(e) NULL)
if (is.null(enrich_df)) {
  # kegg.filter 已于 2026-10-27 随 KEGG 数据移除；降级改用合成富集表，
  # 不再 data("kegg.filter")（会静默 NULL，导致本段空跑假通过）。
  source(file.path(app_dir, "tests", "fixture-enrich.R"))
  enrich_df <- make_enrich_fixture()
}

if (!is.null(enrich_df) && is.data.frame(enrich_df) && nrow(enrich_df) > 0) {
  for (st in c("default", "journal", "presentation")) {
    p <- tryCatch(bar_plot(enrich_df, top = 5, style = st), error = function(e) e)
    check(sprintf("bar_plot(style=%s) 出图", st), inherits(p, "ggplot"),
          if (inherits(p, "ggplot")) "" else conditionMessage(p))
  }
  # 行数不变（bar_plot 的 data 就是入选条目）
  n_def <- nrow(bar_plot(enrich_df, top = 5, style = "default")$data)
  n_jou <- nrow(bar_plot(enrich_df, top = 5, style = "journal")$data)
  check("bar_plot: journal 不改变条目数", identical(n_def, n_jou),
        sprintf("default=%s journal=%s", n_def, n_jou))
} else {
  cat("SKIP: 富集表不可用\n")
}

net_df <- tryCatch({
  data("network_data", package = "tcmnetpharma", envir = environment())
  as.data.frame(network_data)
}, error = function(e) NULL)
if (!is.null(net_df) && nrow(net_df) > 0) {
  for (st in c("default", "journal", "presentation")) {
    p <- tryCatch(degree_plot(net_df, top = 3, style = st), error = function(e) e)
    check(sprintf("degree_plot(style=%s) 出图", st), inherits(p, "ggplot"),
          if (inherits(p, "ggplot")) "" else conditionMessage(p))
  }
} else {
  cat("SKIP: network_data 不可用\n")
}

cat("\n=== E) 非法 style 必须报错（不能静默出图）===\n")
# 注意：必须传入可用的 go 对象，否则「go 为 NULL 报的错」会冒充「style 非法
# 报的错」—— 假通过（铁律 28）。故断言错误消息里含 match.arg 的措辞。
if (!is.null(go)) {
  e <- tryCatch({ go_barplot(go, style = "cyto"); NULL }, error = function(er) er)
  check("go_barplot 拒绝非法 style",
        !is.null(e) && grepl("should be one of|arg", conditionMessage(e)),
        if (is.null(e)) "NO_ERROR" else conditionMessage(e))
} else {
  cat("SKIP: 富集结果不可用\n")
}

# 后端防御：非法值在进函数前被丢弃（.sanitize_style），图仍能出
# bar_plot 已于 2026-10-23 下线，改用 degree_plot。
# ⚠️ 若仍用已删除的 bar_plot，spec 会是 NULL -> .sanitize_style 一律丢弃
# -> 「丢弃非法 style」断言假通过（2026-10-23 自查发现）。
sp <- .TCMNP_PLOT_CONTRACT$degree_plot
a1 <- .sanitize_style("degree_plot", list(style = "cytoscape", top = 5), sp)
check(".sanitize_style 丢弃非法 style", is.null(a1$style), class(a1$style))
a2 <- .sanitize_style("degree_plot", list(style = "journal"), sp)
check(".sanitize_style 保留合法 style", identical(a2$style, "journal"), a2$style)
a3 <- .sanitize_style("venn_plot", list(style = "journal"), .TCMNP_PLOT_CONTRACT$venn_plot)
check(".sanitize_style 对无 styles 的图丢弃", is.null(a3$style), class(a3$style))

# ============================================================================
# 配色体系（2026-10-22）
# ============================================================================
cat("\n=== F) 配色白名单三方一致（前端常量 / 契约 / 包内色板表）===\n")
pkg_pals <- getFromNamespace(".tcm_palette_db", "tcmnetpharma")
pkg_names <- names(pkg_pals)
check("前端常量全部在包内色板表里",
      all(.TCMNP_PALETTE_CHOICES %in% pkg_names),
      sprintf("包里没有：%s",
              paste(setdiff(.TCMNP_PALETTE_CHOICES, pkg_names), collapse = ",")))
check("包内色板全部登记进前端常量",
      all(pkg_names %in% .TCMNP_PALETTE_CHOICES),
      sprintf("前端漏登记：%s",
              paste(setdiff(pkg_names, .TCMNP_PALETTE_CHOICES), collapse = ",")))
check("tcm_palette_names() 与包内色板表一致",
      setequal(tcmnetpharma::tcm_palette_names(), pkg_names),
      paste(setdiff(tcmnetpharma::tcm_palette_names(), pkg_names), collapse = ","))

# 契约里登记了 palettes 的图，其函数必须真有 palette 形参（否则后端过滤后会静默失效）
# 2026-10-27：原先只并了绘图页 + 富集页两张表，**漏了拓扑页的
# .TCMNP_TOPOLOGY_PLOT** —— 于是 module_netplot（有 palette 形参）在两处检查里
# 都是「没人问」的状态。三张表全并进来，口径与包内实际注册表一一对应。
all_specs2 <- c(.TCMNP_PLOT_CONTRACT, .TCMNP_ENRICH_PLOT, .TCMNP_TOPOLOGY_PLOT)

# ---------------------------------------------------------------------------
# 反向扫描的**豁免台账**：每一项都要写明原因，且下面六道校验防止台账变成
# "万能后门"。分三类，混用会让"漏登记"和"故意不做"长得一模一样
# （这正是铁律 28 要防的假通过）：
#   off     包 API 保留、GUI 完全不暴露（页面上根本点不到这张图）
#   alias   经已登记契约项的**转发垫片**间接暴露（登记到垫片名即可；
#           重复登记会让前端下拉出现两张同名图）
#   narrow  GUI 暴露、但该页面**有意不提供配色控件**（视觉参数走库默认值）
# ---------------------------------------------------------------------------
pal_exempt <- list(
  bar_plot = list(kind = "off",
    why = "2026-10-23 从绘图页下线：与富集页 go_barplot 数据同源且能力更弱"),
  venn_net = list(kind = "off",
    why = "韦恩网络（hive 布局）要 from/to 边语义的多列输入，与绘图页 venn_plot（gene+source 两列）数据形状不同，同页并存会让人选错数据"),
  go_lollipop = list(kind = "off",
    why = "与富集页 go_dotplot 同属 term×value 散点族、信息量等价，不单独暴露；包 API 保留供脚本调用"),
  enrich_barplot = list(kind = "alias", via = "go_barplot",
    why = "R/go_barplot.R 是兼容垫片，转发到 enrich_barplot 并透传 palette —— 配色实际生效，重复登记只会让下拉出现两张图"),
  module_netplot = list(kind = "narrow",
    why = "拓扑页只开放 algorithm 这一个方法学参数，配色由函数内部模块色板决定；页面无配色控件，登记 palettes 反而会让前端下拉置灰")
)

# 从**导出函数反查**一遍：只在契约内遍历会漏掉「函数有 palette 形参、
# 但压根没出现在契约里」的情况（口径同铁律 79「先枚举，后用另一侧复核」）。
pal_fn <- Filter(function(fn) {
  f <- tryCatch(getExportedValue("tcmnetpharma", fn), error = function(e) NULL)
  !is.null(f) && is.function(f) && "palette" %in% names(formals(f))
}, getNamespaceExports("tcmnetpharma"))
covered <- names(Filter(function(s) !is.null(s$palettes), all_specs2))

# 契约内正扫：登记了 palettes 的图必须真有形参；有形参却不在台账里的必须报错
for (nm in names(all_specs2)) {
  sp2 <- all_specs2[[nm]]
  has_pal <- tryCatch({
    f <- getExportedValue("tcmnetpharma", nm)
    "palette" %in% names(formals(f))
  }, error = function(e) FALSE)
  if (!is.null(sp2$palettes)) {
    # 登记了就要真能用（否则后端按 formals 过滤后 palette 被静默丢掉）
    check(sprintf("%s: 契约登记 palettes 且函数真有 palette 形参", nm), has_pal)
  } else if (has_pal && !nm %in% names(pal_exempt)) {
    # 反向：有形参却没登记 -> 前端下拉置灰，用户根本点不到（等于没接）
    check(sprintf("%s: 函数有 palette 形参却未登记进契约（前端会置灰）", nm), FALSE)
  }
}

# ---------------------------------------------------------------------------
# 台账校验器（纯函数）：把六条规则收进一个函数，好处是**可以被证伪** ——
# 见下面 F1b 的 7 个变异用例。内联写死的 check() 只能证明"当前通过"，
# 证明不了"条件不满足时会失败"（铁律 28 的另一半）。
# 返回 issues 字符向量；长度 0 = 通过。
# ---------------------------------------------------------------------------
validate_pal_ledger <- function(ledger, pal_fn, covered, all_names) {
  issues <- character(0)
  kind_of <- function(x) as.character(x$kind %||% "")
  why_of  <- function(x) as.character(x$why %||% "")
  kinds <- vapply(ledger, kind_of, character(1))
  whys  <- vapply(ledger, why_of, character(1))
  nms   <- names(ledger)

  off_narrow <- nms[kinds %in% c("off", "narrow")]
  alias_nm   <- nms[kinds == "alias"]
  alias_via  <- vapply(ledger[kinds == "alias"],
                       function(x) as.character(x$via %||% ""), character(1))

  # ① 漏登记：带 palette 形参、但既不在契约、也不在台账
  miss <- setdiff(setdiff(pal_fn, c(off_narrow, alias_nm)), covered)
  if (length(miss)) issues <- c(issues, sprintf("漏登记：%s", paste(miss, collapse = ",")))
  # ② 矛盾：声明"不暴露"却被登记进契约（台账过期）
  bad <- intersect(off_narrow, covered)
  if (length(bad)) issues <- c(issues, sprintf("豁免项同时出现在契约里：%s", paste(bad, collapse = ",")))
  # ③ 僵尸项：台账里的函数已删/改名/去掉形参，条目该删
  dead <- setdiff(nms, pal_fn)
  if (length(dead)) issues <- c(issues, sprintf("僵尸项：%s", paste(dead, collapse = ",")))
  # ④ alias 垫片两侧都要真接上
  bad2 <- setdiff(alias_via, covered)
  if (length(bad2)) issues <- c(issues, sprintf("alias 垫片未登记 palettes：%s", paste(bad2, collapse = ",")))
  # ⑤ narrow 项必须真在某张契约表里（否则该归 off）
  bad3 <- setdiff(nms[kinds == "narrow"], all_names)
  if (length(bad3)) issues <- c(issues, sprintf("narrow 项不在任何契约里：%s", paste(bad3, collapse = ",")))
  # ⑥ 台账本身的形态：kind 只许三种、且必须写原因
  bad4 <- unique(kinds[!kinds %in% c("off", "alias", "narrow")])
  if (length(bad4)) issues <- c(issues, sprintf("非法 kind：%s", paste(bad4, collapse = ",")))
  bad5 <- nms[!nzchar(whys)]
  if (length(bad5)) issues <- c(issues, sprintf("缺原因：%s", paste(bad5, collapse = ",")))

  issues
}

led_issues <- validate_pal_ledger(pal_exempt, pal_fn, covered, names(all_specs2))
check("配色豁免台账通过全部六道校验（真实台账）",
      length(led_issues) == 0L, paste(led_issues, collapse = " | "))

# ---- F1b) 校验器自证伪：每条规则都必须能真的报错，否则它只是打印 --------
cat("\n=== F1b) 台账校验器自证伪（6 条规则逐条证伪）===\n")
expect_issue <- function(label, ledger, pattern) {
  is <- validate_pal_ledger(ledger, pal_fn, covered, names(all_specs2))
  check(sprintf("证伪：%s 必须被拦下", label),
        length(is) > 0L && any(grepl(pattern, is, fixed = TRUE)),
        paste(is, collapse = " | "))
}
# ① 摘掉一条 off 项 -> 该函数变成"漏登记"
expect_issue("摘掉 venn_net 台账条目", pal_exempt[setdiff(names(pal_exempt), "venn_net")],
             "漏登记：venn_net")
# ② 把一个已进契约的名字塞进台账 -> 矛盾
expect_issue("把已登记的 tcm_net 写成 off",
             c(pal_exempt, list(tcm_net = list(kind = "off", why = "x"))),
             "豁免项同时出现在契约里：tcm_net")
# ③ 台账写了不存在的函数 -> 僵尸项
expect_issue("台账登记不存在的 ghost_plot",
             c(pal_exempt, list(ghost_plot = list(kind = "off", why = "x"))),
             "僵尸项：ghost_plot")
# ④ alias 指向未登记的垫片 -> 两边都没接
expect_issue("enrich_barplot 的垫片指向未登记的 no_such_shim",
             modifyList(pal_exempt, list(enrich_barplot =
               list(kind = "alias", via = "no_such_shim", why = "x"))),
             "alias 垫片未登记 palettes：no_such_shim")
# ⑤ narrow 项不在任何契约里 -> 应归 off
expect_issue("把 bar_plot 标成 narrow（它不在任何契约里）",
             modifyList(pal_exempt, list(bar_plot = list(kind = "narrow", why = "x"))),
             "narrow 项不在任何契约里：bar_plot")
# ⑥ 非法 kind / 缺原因
expect_issue("kind 用了未定义值 'hidden'",
             c(pal_exempt, list(tcm_sankey = list(kind = "hidden", why = "x"))),
             "非法 kind：hidden")
expect_issue("条目没写 why",
             c(pal_exempt, list(tcm_sankey = list(kind = "off", why = ""))),
             "缺原因：tcm_sankey")

cat(sprintf("    带 palette 形参的导出函数 %d 个：%s\n",
            length(pal_fn), paste(pal_fn, collapse = ",")))
cat(sprintf("    其中有意不暴露/不提供控件：%s\n",
            paste(names(pal_exempt)[vapply(pal_exempt,
              function(x) x$kind %in% c("off", "narrow"), logical(1))], collapse = ",")))
cat(sprintf("    经垫片间接暴露：%s\n",
            paste(sprintf("%s->%s",
              names(pal_exempt)[vapply(pal_exempt,
                function(x) identical(x$kind, "alias"), logical(1))],
              vapply(Filter(function(x) identical(x$kind, "alias"), pal_exempt),
                     function(x) as.character(x$via), character(1))),
              collapse = ",")))

cat("\n=== F2) palette_catalog 的形态（前端按 idx 取字段，形态错了会静默分组错）===\n")
cat_cat <- .tcmnp_palette_catalog()
# 关键：必须是 list of named list，**不能是 data.frame**。
# rdesk_send_cmd 用 jsonlite::toJSON(默认 dataframe="cols") -> data.frame 会变成
# 列式对象，前端 cat[i].name 取不到，所有 kind 退回 'qual'、连续色板被错分到
# 「分类色」组 —— 而因为有兜底表，界面不报错，属于「静默半坏」。
check("palette_catalog 不是 data.frame", !is.data.frame(cat_cat),
      class(cat_cat))
check("palette_catalog 是 list of named list",
      is.list(cat_cat) && length(cat_cat) > 0 &&
        all(vapply(cat_cat, function(x) is.list(x) && !is.null(x$name), logical(1))))
check("palette_catalog 覆盖全部契约色板且顺序一致",
      identical(vapply(cat_cat, function(x) as.character(x$name), ""),
                .TCMNP_PALETTE_CHOICES),
      sprintf("catalog=%s", paste(vapply(cat_cat, function(x) as.character(x$name), ""),
                                  collapse = ",")))
check("palette_catalog 每项都有非空 kind",
      all(vapply(cat_cat, function(x) nzchar(as.character(x$kind)), logical(1))))
n_seq <- sum(vapply(cat_cat, function(x) as.character(x$kind) != "qual", logical(1)))
check("palette_catalog 里确实存在非 qual 色板（否则分组无意义）", n_seq > 0,
      sprintf("非 qual 数 = %d", n_seq))
check("palette_catalog 每项都带出处 label 与 source",
      all(vapply(cat_cat, function(x) nzchar(as.character(x$label)) &&
                   nzchar(as.character(x$source)), logical(1))))
cat(sprintf("    catalog 形态示例：%s\n", paste(names(cat_cat[[1]]), collapse = "/")))

cat("\n=== G) .sanitize_palette 行为 ===\n")
spb <- .TCMNP_PLOT_CONTRACT$degree_plot
p1 <- .sanitize_palette("degree_plot", list(palette = "no_such"), spb)
check(".sanitize_palette 丢弃未知配色", is.null(p1$palette), class(p1$palette))
p2 <- .sanitize_palette("degree_plot", list(palette = "npg"), spb)
check(".sanitize_palette 保留合法配色", identical(p2$palette, "npg"), p2$palette)
p3 <- .sanitize_palette("venn_plot", list(palette = "npg"),
                        .TCMNP_PLOT_CONTRACT$venn_plot)
check(".sanitize_palette 对无 palettes 的图丢弃", is.null(p3$palette), class(p3$palette))
p4 <- .sanitize_palette("degree_plot", list(palette = ""), spb)
check(".sanitize_palette 丢弃空字符串", is.null(p4$palette), class(p4$palette))

cat("\n=== H) 每套配色都能被各图真正接受（不是登记了却用不了）===\n")
h_df <- if (!is.null(enrich_df) && is.data.frame(enrich_df) && nrow(enrich_df) > 0)
  enrich_df else NULL
if (!is.null(h_df)) {
  bad_pal <- character(0)
  for (pal in .TCMNP_PALETTE_CHOICES) {
    ok <- tryCatch({
      p <- bar_plot(h_df, top = 5, palette = pal)
      inherits(p, "ggplot")
    }, error = function(e) FALSE)
    if (!ok) bad_pal <- c(bad_pal, pal)
  }
  check("bar_plot 接受全部配色", length(bad_pal) == 0L,
        paste("失败：", paste(bad_pal, collapse = ",")))
}
if (!is.null(go)) {
  bad_pal2 <- character(0)
  for (pal in .TCMNP_PALETTE_CHOICES) {
    ok <- tryCatch({
      p <- go_barplot(go, top = 3, style = "classic", palette = pal)
      inherits(p, "ggplot")
    }, error = function(e) FALSE)
    if (!ok) bad_pal2 <- c(bad_pal2, pal)
  }
  check("go_barplot(classic) 接受全部配色", length(bad_pal2) == 0L,
        paste("失败：", paste(bad_pal2, collapse = ",")))
}
if (!is.null(net_df) && nrow(net_df) > 0) {
  bad_pal3 <- character(0)
  for (pal in c("npg", "okabe", "viridis", "spectral")) {   # 分类 + 连续各取代表
    ok <- tryCatch({
      p <- tcm_sankey(net_df[1:10, c("herb", "molecule", "target")], palette = pal)
      inherits(p, "ggplot")
    }, error = function(e) FALSE)
    if (!ok) bad_pal3 <- c(bad_pal3, pal)
  }
  check("tcm_sankey 接受分类与连续配色", length(bad_pal3) == 0L,
        paste("失败：", paste(bad_pal3, collapse = ",")))
}

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL == 0L) cat("STYLE_PRESETS_ALL_PASS\n")
