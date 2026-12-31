# =============================================================================
# 绘图 P0/P1 修复回归锚点（2026-12-31）
#
# 覆盖 2026-12-31 绘图代码审查的 P0 #1-#9 与 P1 #10-#19 中可行为断言的部分。
# 每条断言都写成「能被修复前实现证伪」的形式，注释写明旧实现的实际行为。
# 规则（铁律 52/53/91）：确定性合成夹具，不依赖 RNG 偶然结果；
#   「能出图」的基线已由 test-smoke-all-exports.R 覆盖，这里只锁语义。
# =============================================================================

# ---- 共用辅助 ---------------------------------------------------------------

# 简单富集表夹具：p.adjust 随序号单调递减（第 1 行最显著），其余列齐备
.mk_anchor_enrich <- function(n) {
  data.frame(
    ID          = sprintf("WP%04d", seq_len(n)),
    Description = sprintf("anchor pathway %02d", seq_len(n)),
    geneID      = sprintf("g%d/g%d", seq_len(n), seq_len(n) + 100),
    p.adjust    = round(seq(0.5, 0.01, length.out = n), 4),
    Count       = seq_len(n) + 5L,
    BgRatio     = paste0(100 + seq_len(n), "/2000"),
    GeneRatio   = paste0(seq_len(n) + 5L, "/800"),
    stringsAsFactors = FALSE
  )
}

# sankey/alluvial dot 族夹具：herb-molecule-target + 富集列（含 molecule 列）
.mk_anchor_xf <- function(n = 16L) {
  enr <- .mk_anchor_enrich(n)
  data.frame(
    herb        = rep(c("H_a", "H_b"), length.out = n),
    molecule_id = sprintf("MOL%03d", rep(seq_len(n / 2), each = 2)),
    molecule    = sprintf("synthetic mol %02d", rep(seq_len(n / 2), each = 2)),
    target      = sprintf("T%03d", seq_len(n)),
    ID          = enr$ID,
    Description = enr$Description,
    p.adjust    = enr$p.adjust,
    Count       = enr$Count,
    richFactor  = round(enr$Count / 200, 3),
    stringsAsFactors = FALSE
  )
}

# 递归收集 gtable/grob 树里的全部文本（用于 cowplot ggdraw 内嵌子图的标签检查）
# 坑：ggplotGrob() 的 g$children 是空 gList 而实际内容在 g$grobs——
# 两条通道都必须走，不能 else-if（2026-12-31 实测，踩后修正）。
.collect_grob_texts <- function(x, out = character(0)) {
  if (inherits(x, "text") || inherits(x, "textGrob")) {
    lab <- x$label
    if (!is.null(lab)) out <- c(out, as.character(lab))
  }
  if (!is.null(x$children) && length(x$children) > 0L) {
    for (i in seq_len(length(x$children))) {
      out <- .collect_grob_texts(x$children[[i]], out)
    }
  }
  if (is.list(x$grobs)) {
    for (i in seq_len(length(x$grobs))) {
      out <- .collect_grob_texts(x$grobs[[i]], out)
    }
  }
  out
}

# ---- A1 (P0#2) bar_plot：Description 跨来源撞名 ------------------------------
test_that("bar_plot 撞名 Description 不崩，且去重保留最显著一条", {
  d <- .mk_anchor_enrich(6)
  d$ONTOLOGY <- c("BP", "BP", "BP", "CC", "CC", "MF")
  # 行 2 与行 4 撞名；行 2 p.adjust 更小（更显著）
  d$Description[c(2, 4)] <- "duplicate term name"
  # 旧实现：factor(levels = rev(Description[ord])) 直接报
  #   `factor level duplicated [2]` 崩溃，一根柱都画不出来。
  p <- bar_plot(d, top = 6, sort.by = "p.adjust")
  expect_s3_class(p, "ggplot")
  # 去重语义：data 已按 p.adjust 升序排列，同 Description 只保留第一条。
  # 旧实现无去重逻辑（修撞名靠 factor 崩溃暴露），此断言防「去重后顺序
  # 漂移」复发——撞名条目保留的必须是 p.adjust 更小的那行。
  keep <- p$data[p$data$Description == "duplicate term name", ]
  expect_equal(nrow(keep), 1L)
  expect_equal(keep$p.adjust, min(d$p.adjust[c(2, 4)]))
})

# ---- A2 (P1#18) bar_plot：drop_na 只看绘图必需列 -----------------------------
test_that("bar_plot 辅助列含 NA 不再整行静默删除", {
  d <- .mk_anchor_enrich(5)
  d$ONTOLOGY <- c("BP", "BP", NA, "CC", "MF")   # 纯辅助列
  # 旧实现：tidyr::drop_na() 无列限定，第 3 行被整行静默删掉——
  # 「top 5」实际只出 4 根柱，且无任何提示。
  p <- bar_plot(d, top = 5)
  expect_equal(nrow(p$data), 5L)
})

# ---- A3 (P1#15) bar_plot：p.adjust=0 钳制 ------------------------------------
test_that("bar_plot p.adjust=0 不再产生被静默丢弃的 -Inf 填色", {
  d <- .mk_anchor_enrich(4)
  d$p.adjust[1] <- 0
  # 旧实现：色标直接吃 log10(0) = -Inf，该行 fill 为 NA 被 scale 静默丢
  # （或整张图色标退化）。钳到 double.xmin 后所有行必须都渲染出来。
  p <- bar_plot(d, top = 4)
  expect_equal(nrow(p$data), 4L)
  b <- ggplot2::ggplot_build(p)
  fills <- b$data[[1]]$fill
  expect_false(anyNA(fills))
})

# ---- A4 (P1#11) dot_plot：top 截断前先排序 -----------------------------------
test_that("dot_plot 行序打乱的输入，top=5 选的恰是最显著 5 条", {
  d <- .mk_anchor_enrich(30)
  d2 <- d[rev(seq_len(30)), ]   # 确定性打乱：最显著的 5 行落到输入末尾
  # 旧实现：data.frame 输入按原始行序截前 N，「top 15」语义随输入行序漂移。
  # rev 后旧实现选到的是 pathway 30..26 之外的行（即最不显著的 5 条）。
  p <- dot_plot(d2, top = 5)
  got <- sort(as.character(p$data$Description))
  expect_setequal(got, sprintf("anchor pathway %02d", 26:30))
})

# ---- A5 (P0#3) pathway_cirplot：top > nrow 守卫 ------------------------------
test_that("pathway_cirplot top 超过行数不产生 NA 幽灵 sector", {
  d <- .mk_anchor_enrich(3)
  # 旧实现：data[1:99,] 用 NA 行补齐，NA sector 流进 chordDiagram。
  # pathway_ccplot 同款 bug 2026-10 已修（见其 :87 注释），此处是漏改的孪生。
  warns <- character(0)
  pdf(file.path(tempdir(), "anchor-a5.pdf"), width = 9, height = 9)
  withCallingHandlers(
    pathway_cirplot(d, top = 99),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  dev.off()
  expect_false(any(grepl("NA", warns)),
                info = paste("unexpected warnings:", paste(warns, collapse = " | ")))
})

# ---- A6 (P0#4/#5) go_cir：本体条数不齐 + 同 p.adjust 同 RichFactor ------------
test_that("go_cir 本体条数不齐、重复 p.adjust/RichFactor 均不丢数据不崩", {
  d <- .mk_anchor_enrich(10)
  d$ONTOLOGY <- c(rep("BP", 3), rep("CC", 5), rep("MF", 2))
  # 行 3、4：不同通路（ID/Description 不同）但 p.adjust 与 RichFactor 完全相同。
  # 旧实现 distinct(p.adjust, RichFactor) 会把第 4 条通路整条静默删除。
  d$p.adjust[c(3, 4)] <- 0.123
  d$BgRatio[c(3, 4)] <- "100/2000"
  d$Count[c(3, 4)]   <- 20L
  # 旧实现 color.order <- rep(color.selected, each = top) 假定每本体恰有 top
  # 条（3/5/2 vs top=5）→ 扇区底色与图例错位。新实现按行本体取色。
  pdf(file.path(tempdir(), "anchor-a6.pdf"), width = 9, height = 9)
  expect_no_error(go_cir(d, top = 5))
  dev.off()
  circlize::circos.clear()
})

# ---- A7 (P1#13) venn_plot：枚举与集合数上限 -----------------------------------
test_that("venn_plot 非法 type 报错、6 来源 type=1 报错并提示上限", {
  vd <- data.frame(gene = paste0("g", 1:6),
                   source = paste0("S", rep(1:3, each = 2)))
  # 旧实现：type=3 无 else 分支，静默返回 NULL，下游 print(NULL) 才炸且不定位。
  # 修复用 match.arg 守卫，报错文案为 `'arg' should be one of "1", "2"`。
  expect_error(venn_plot(vd, type = 3), regexp = "should be one of")
  vd6 <- data.frame(gene = paste0("g", 1:12),
                    source = paste0("S", rep(1:6, each = 2)))
  # ggvenn 真实上限 5 集合（2026-10-28 的 test-net-r2 依此口径）。
  # 旧实现：6 来源 + type=1 直接落进 ggvenn 内部崩，报错不可定位。
  err <- tryCatch({venn_plot(vd6, type = 1); NULL},
                  error = function(e) conditionMessage(e))
  expect_false(is.null(err))
  expect_match(err, "5", fixed = TRUE)
})

# ---- A8 (P1#16) degree_plot：并列破平 + 跨类型撞名 ----------------------------
test_that("degree_plot degree 并列时每类严格取 top 条", {
  dx <- data.frame(
    herb    = c(rep("H1", 6), rep(c("H2", "H3", "H4", "H5", "H6", "H7", "H8", "H9"),
                                 each = 2)),
    molecule = rep("M1", 22),
    target   = rep("T1", 22),
    stringsAsFactors = FALSE)
  # H2..H9 的 degree 全部并列 = 2。旧实现 slice_max 默认 with_ties=TRUE，
  # top=3 时 herb 组实际保留 9 条（H1 + 8 个并列）；新实现严格 3 条。
  p <- degree_plot(dx, top = 3)
  herb_rows <- sum(p$data$type == "herb")
  expect_equal(herb_rows, 3L)
})

test_that("degree_plot 药名与靶点名相同时不再 factor 崩溃", {
  dx <- data.frame(
    herb    = c(rep("X", 5), "H2"),
    molecule = rep("M1", 6),
    target  = c(rep("X", 5), "T2"),
    stringsAsFactors = FALSE)
  # 旧实现 factor(id, levels = data_sorted$id)：X 同时出现在 herb/target
  # 两组 top 里 → levels 含重复值，factor() 报 duplicated level values 崩溃。
  p <- degree_plot(dx, top = 2)
  expect_s3_class(p, "ggplot")
  # X 的两条记录（herb 与 target 各一）都必须在图里，不能被去重误删
  expect_equal(sum(p$data$id == "X"), 2L)
})

# ---- A9 (P0#8) alluvial_dot：全局 options 泄漏 -------------------------------
test_that("alluvial_dot 不再污染会话级 options(digits)", {
  dd <- .mk_anchor_xf(16)
  od <- getOption("digits")
  # 旧实现第一行 options(digits = 2) 改全局且不恢复，绘图副作用泄漏到
  # 用户整个会话（下游所有数值打印变 2 位）。
  # 注：ggsankey 的 theme_sankey 自身触发 ggplot2 element_rect(size) 弃用
  #   警告（第三方问题，非本包），此处只消音弃用类警告。
  withCallingHandlers(
    alluvial_dot(dd),
    warning = function(w) {
      if (grepl("deprecated", conditionMessage(w), ignore.case = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  expect_equal(getOption("digits"), od)
})

# ---- A10 (P1#19) tcm_sankey：数值列守卫 --------------------------------------
test_that("tcm_sankey 额外数值列不产生幽灵层节点", {
  ds <- .mk_anchor_xf(16)
  ds$score <- round(seq(0.111, 0.222, length.out = nrow(ds)), 4)
  # 旧实现 make_long(colnames(data)) 把所有列当层：score 数值成了第 4 层
  # 节点，桑基图凭空多一列无意义节点。新实现只取非数值列。
  p <- tcm_sankey(ds)
  nodes <- as.character(unique(p$data$node))
  expect_false("score" %in% nodes, info = "score 列不应成为一层")
  expect_false(any(nodes %in% as.character(ds$score)),
                info = "score 数值不应成为节点")
  expect_true(all(c("H_a", "H_b") %in% nodes))
})

test_that("tcm_sankey 全数值输入报清晰错误而非深处崩", {
  ds2 <- data.frame(x = 1:5, y = 6:10)
  expect_error(tcm_sankey(ds2), regexp = "column|numeric")
})

# ---- A11 (P1#10) 确定性配色 ---------------------------------------------------
test_that("sankey 配色可复现：同一输入两次出图 fill 完全一致", {
  ds <- .mk_anchor_xf(16)
  # 旧实现 sample(mycol) 用全局 RNG 打乱配色，同一份数据两次出图颜色不同，
  # 投稿复现失败。新实现确定性分配——连续两次调用 fill 向量必须逐位相等。
  # （旧实现下两次调用各消耗一次 RNG，逐位相等概率 ≈ 1/(n!)，可视为必败。）
  b1 <- ggplot2::ggplot_build(tcm_sankey(ds))$data[[1]]$fill
  b2 <- ggplot2::ggplot_build(tcm_sankey(ds))$data[[1]]$fill
  expect_identical(as.character(b1), as.character(b2))
})

# ---- A12 (P0#9) molecule.lable="molecule" 真正生效 ----------------------------
test_that("tcm_sankey_dot molecule 分支用 molecule 列，无 NA 节点文本", {
  dd <- .mk_anchor_xf(16)
  p <- tcm_sankey_dot(dd, molecule.lable = "molecule")
  # 旧实现（P0#9）：molecule 分支引用不存在的 data_sankey$molecule → NULL
  # 从 levels 里消失 → molecule_id 层节点不在 levels 里 → factor 出 NA。
  # 渲染出的文本里会出现 "NA" 标签，且看不到 molecule 列的名称。
  gt <- .collect_grob_texts(ggplot2::ggplotGrob(p))
  expect_false(any(gt == "NA"), info = "出现 NA 节点标签")
  expect_true(any(grepl("synthetic mol", gt)),
              info = "molecule 列名称应出现在图中文本里")
})

# ---- A13 (P1#13) dock_plot：非法 shape 报错 -----------------------------------
test_that("dock_plot 非法 shape 报错而非静默 NULL", {
  d <- .mk_anchor_enrich(4)
  m <- as.matrix(d[, c("p.adjust", "Count")])
  rownames(m) <- d$ID
  # 旧实现：shape 非 square/circle 时无 else 分支，静默返回 NULL。
  # 修复用 match.arg 守卫，报错文案为 `'arg' should be one of ...`。
  expect_error(dock_plot(m, shape = "triangle"), regexp = "should be one of")
})
