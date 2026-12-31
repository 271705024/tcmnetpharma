# ============================================================================
# 绘图能力卡 / 容量裁剪自测（2026-10-20 重构）
#
# 背景：boss 实测「通路图后两个重叠、超时、生成失败」+「拓扑网络示例数据也糊成球」。
# 根因是**缺少图型容量概念** —— 所有图共用一套 top=10，而实测 pathway_cirplot
# 在 top>=6 时直接崩（gap.degree 超 360°）、top=5 要 14 秒。
#
# 本文件验证的是"结构性保证"，不是"某张图能出"：
#   1) 每张图都登记了 shape / max_items / cost / canvas
#   2) 超容量时**自动截断并回报 note**（不静默丢数据、不让用户白等失败）
#   3) 画布按 canvas 规则（square 固定 9x9；auto 随行数）
#   4) 网络图节点上限（>150 按度数保留骨架）
#   5) 交集结果带两侧全集（供韦恩图）
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-plot-adapter.R"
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

cat("=== 1) 每个图型都登记了能力卡字段 ===\n")
for (fn in names(.TCMNP_PLOT_CONTRACT)) {
  s <- .TCMNP_PLOT_CONTRACT[[fn]]
  check(paste0(fn, ": shape"), is.character(s$shape) && nzchar(s$shape), s$shape)
  check(paste0(fn, ": max_items"), !is.null(s$max_items), s$max_items)
  check(paste0(fn, ": cost"), s$cost %in% c("low", "mid"), s$cost)
  check(paste0(fn, ": canvas"), s$canvas %in% c("auto", "square"), s$canvas)
}
check("下线图型已不在契约内",
      !any(c("bubble_plot", "dot_plot", "tcm_alluvial") %in% names(.TCMNP_PLOT_CONTRACT)))
check("pathway_cirplot 已从富集注册表移除",
      !("pathway_cirplot" %in% names(.TCMNP_ENRICH_PLOT)))

cat("\n=== 2) 容量裁剪：超限自动截断 + 回报 note ===\n")
# bar_plot 已于 2026-10-23 从绘图页下线（与 go_barplot 重复），
# 容量/画布用例改用 degree_plot（同为 top 截断 + canvas=auto，max_items=30）
spec_bar <- .TCMNP_PLOT_CONTRACT$degree_plot
df_enrich <- data.frame(Description = paste0("term", 1:50), Count = 1:50,
                        BgRatio = "1/100", p.adjust = runif(50, 1e-5, 0.05),
                        stringsAsFactors = FALSE)
cap <- .apply_capacity("degree_plot", spec_bar, df_enrich, list(top = 100))
# degree_plot 的容量按「三类节点各 top 条」折算：max_items(30) / 3 = 每类 10 条
# （.apply_capacity 里 eff <- mx %/% 3L，2026-10-23 核对：产品行为如此，非缺陷）
check("degree_plot: top 100 -> 截到 max_items \u00f7 3 = 10", identical(cap$args$top, 10L), cap$args$top)
check("degree_plot: 有截断提示", is.character(cap$note) && nzchar(cap$note), cap$note)

cap2 <- .apply_capacity("degree_plot", spec_bar, df_enrich, list(top = 5))
check("degree_plot: 未超限时不裁剪、无提示",
      identical(cap2$args$top, 5L) && is.null(cap2$note))

# 网络型图（tcm_net / ppi_plot）：**不按行截断**（2026-10-22 boss 实测 PPI 残缺图）
# 网络图的「行」是一条关系边，head() 会撕裂网络成碎片子图 + 孤立点。
# 节点容量交给包函数内部按度数裁剪（铁律 54 单一事实源），GUI 只全量透传。
spec_net <- .TCMNP_PLOT_CONTRACT$tcm_net
df_big <- data.frame(herb = paste0("h", 1:800), molecule = paste0("m", 1:800),
                     target = paste0("t", 1:800), stringsAsFactors = FALSE)
cap3 <- .apply_capacity("tcm_net", spec_net, df_big, list())
check("tcm_net: 800 行 -> 全量透传（不截断）", nrow(cap3$df) == 800L, nrow(cap3$df))
check("tcm_net: 无截断提示", is.null(cap3$note))

spec_ppi <- .TCMNP_PLOT_CONTRACT$ppi_plot
df_ppi <- data.frame(node1 = paste0("a", 1:600), node2 = paste0("b", 1:600),
                     stringsAsFactors = FALSE)
cap_ppi <- .apply_capacity("ppi_plot", spec_ppi, df_ppi, list())
check("ppi_plot: 600 行 -> 全量透传（不截断）", nrow(cap_ppi$df) == 600L, nrow(cap_ppi$df))
check("ppi_plot: 无截断提示", is.null(cap_ppi$note))

# tcm_sankey 同属网络型：2026-10-23 P2 起也豁免按行截断（原 max_items=50 会把
# 路径截半截、产生孤节点），改由包内 .sankey_filter_levels 按「每层 top-N + 完整
# 路径」过滤。这里断言全量透传、不撕裂。
spec_sankey <- .TCMNP_PLOT_CONTRACT$tcm_sankey
df_sankey <- data.frame(herb = paste0("h", 1:400), molecule = paste0("m", 1:400),
                        target = paste0("t", 1:400), stringsAsFactors = FALSE)
cap_sankey <- .apply_capacity("tcm_sankey", spec_sankey, df_sankey, list())
check("tcm_sankey: 400 行 -> 全量透传（不截断）", nrow(cap_sankey$df) == 400L, nrow(cap_sankey$df))
check("tcm_sankey: 无截断提示", is.null(cap_sankey$note))

# degree_plot 的 top 是「每类 top」，总量 3*top，故上限要除 3
spec_deg <- .TCMNP_PLOT_CONTRACT$degree_plot
cap4 <- .apply_capacity("degree_plot", spec_deg, df_big, list(top = 20))
check("degree_plot: top 20 -> 每类 10（总量 30）", identical(cap4$args$top, 10L), cap4$args$top)

cat("\n=== 3) 画布规则 ===\n")
cv_sq <- .canvas_for(.TCMNP_PLOT_CONTRACT$cir_plot, 5)
check("cir_plot: square -> 9x9", cv_sq$width == 9 && cv_sq$height == 9)
cv_auto <- .canvas_for(.TCMNP_PLOT_CONTRACT$degree_plot, 30)
check("degree_plot: auto 随行数增高（30 行 -> >12 英寸）", cv_auto$height > 12, cv_auto$height)
cv_small <- .canvas_for(.TCMNP_PLOT_CONTRACT$degree_plot, 3)
check("degree_plot: 少量行不虚高（<= 8 英寸）", cv_small$height <= 8, cv_small$height)

cat("\n=== 3b) 环形/网络图必须是方形画布（2026-10-20 boss 实测）===\n")
# tcm_net 曾被 auto 规则拉成 8x24，布局变成一条长带；pathway_ccplot 只给 8x6.6，
# 圆被压扁 + 中心标签全挤。两者都必须 square。
check("tcm_net canvas == square",
      identical(.TCMNP_PLOT_CONTRACT$tcm_net$canvas, "square"),
      .TCMNP_PLOT_CONTRACT$tcm_net$canvas)
check("pathway_ccplot canvas == square",
      identical(.TCMNP_ENRICH_PLOT$pathway_ccplot$canvas, "square"),
      .TCMNP_ENRICH_PLOT$pathway_ccplot$canvas)
cv_net <- .canvas_for(.TCMNP_PLOT_CONTRACT$tcm_net, 100)
check("tcm_net 100 行仍出 9x9（不再按行数拉高）",
      cv_net$width == 9 && cv_net$height == 9, sprintf("%sx%s", cv_net$width, cv_net$height))

cat("\n=== 3c) 缓存清理（不实删，只验结构与边界）===\n")
check("清理函数存在", is.function(.tcmnp_cleanup_cache))
cl <- .tcmnp_cleanup_cache(keep_days = 9999L, log_keep_days = 9999L)  # 阈值极大 = 不删任何东西
check("返回四个计数字段",
      all(c("rtmp_removed", "rtmp_bytes", "log_removed", "log_bytes") %in% names(cl)),
      paste(names(cl), collapse = ","))
check("阈值极大时不删任何文件",
      cl$rtmp_removed == 0L && cl$log_removed == 0L,
      sprintf("rtmp=%d log=%d", cl$rtmp_removed, cl$log_removed))

cat("\n=== 4) 网络节点上限（P2 起改走包层 tcm_filter_network）===\n")
# ⚠️ 2026-10-23 P2：原 GUI 侧 .cap_network_nodes 已删除（铁律 54 单一事实源，
#   与 tcm_net/ppi_plot/拓扑页共用包层 tcm_filter_network）。这里改为直接证伪
#   包层管线的正确性：>150 节点按度数保留骨架、不丢线、报告数字与裁剪一致。
set.seed(1)
hub <- paste0("hub", 1:10)
df_net <- do.call(rbind, lapply(1:400, function(i) {
  data.frame(herb = sample(hub, 1), molecule = paste0("m", i),
             target = paste0("t", sample(1:300, 1)), stringsAsFactors = FALSE)
}))
links <- rbind(
  data.frame(from = df_net$herb, to = df_net$molecule, stringsAsFactors = FALSE),
  data.frame(from = df_net$molecule, to = df_net$target, stringsAsFactors = FALSE)
)
links <- links[!duplicated(links), , drop = FALSE]
flt <- tcmnetpharma::tcm_filter_network(links, max_nodes = 150, min_degree = 1,
                                        keep = "top_degree")
check("节点数被压到 <= 150", flt$report$n_nodes_kept <= 150L, flt$report$n_nodes_kept)
check("裁剪报告有 truncation 标记", isTRUE(flt$report$truncated))
check("裁剪后边数 > 0（不丢线）", flt$report$n_edges_kept > 0L, flt$report$n_edges_kept)
# 报告数字与产物一致：kept 节点数 == 裁剪后 links 的端点数
kept_nodes <- length(unique(c(flt$links$from, flt$links$to)))
check("报告 kept 节点 == 产物端点数", identical(as.integer(flt$report$n_nodes_kept), as.integer(kept_nodes)),
      sprintf("%d vs %d", flt$report$n_nodes_kept, kept_nodes))
# 小网络不裁剪
flt2 <- tcmnetpharma::tcm_filter_network(links[1:5, , drop = FALSE], max_nodes = 150)
check("小网络不裁剪", !isTRUE(flt2$report$truncated))

cat("\n=== 5) 交集结果带两侧全集（供韦恩图）===\n")
hit <- suppressWarnings(tcm_intersect_target("\u9ebb\u9ec4", "Asthma"))
hs <- attr(hit, "herb_targets"); ds <- attr(hit, "disease_targets")
check("有 herb_targets", length(hs) > 1000L, length(hs))
check("有 disease_targets", length(ds) > 1000L, length(ds))
check("两侧交集 == 结果行数", length(intersect(hs, ds)) == nrow(hit),
      sprintf("%d vs %d", length(intersect(hs, ds)), nrow(hit)))
check("herb_targets 是排序去重的", !is.unsorted(hs) && !anyDuplicated(hs))

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("PLOT_ADAPTER_ALL_PASS\n")
