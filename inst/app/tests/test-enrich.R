# ============================================================================
# G6 富集 GUI 串联后端自测（铁律 28：接了就要证伪，不靠"没报错"）
#
# 验证链路：run_enrich_impl() -> flatten_enrich_to_df() -> 表格 {cols,rows}
#          -> run_enrich_plot_impl() -> go_barplot / go_dotplot /
#             pathway_ccplot 出图（base64 png）
#
# 仅桩掉 RDesk 的 async_progress（它只在 worker 异步上下文存在）；其余逻辑
# 全部走与 GUI 运行时相同的函数，确保"接入"是真实可用的，而非假通过。
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-enrich.R"
# ============================================================================

options(warn = 1)
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")

# 桩：async_progress 只在 RDesk worker 异步上下文真实存在；测试里只占位。
if (!exists("async_progress", mode = "function"))
  async_progress <- function(p, msg) invisible(NULL)

suppressPackageStartupMessages({
  source(file.path(app_dir, "R", "adapter.R"))
  source(file.path(app_dir, "R", "log.R"))
  source(file.path(app_dir, "R", "server.R"))
})

PASS <- 0L; FAIL <- 0L
check <- function(name, cond, detail = "") {
  if (isTRUE(cond)) {
    PASS <<- PASS + 1L
    cat(sprintf("[PASS] %s\n", name))
  } else {
    FAIL <<- FAIL + 1L
    cat(sprintf("[FAIL] %s %s\n", name, detail))
  }
}

genes <- c("TP53", "BRCA1", "BRCA2", "EGFR", "KRAS", "PTEN", "MYC", "AKT1")

cat("=== run_enrich_impl（GO + Reactome + WikiPathways）===\n")
res <- run_enrich_impl(list(
  genes = genes, species = "human",
  ont = c("GO", "Reactome", "WikiPathways"),
  pvalueCutoff = 0.05, req_id = 1
))
check("enrich: ok", isTRUE(res$ok), res$error)
check("enrich: kind=table", identical(res$kind, "table"))
check("enrich: 有 cols", is.list(res$table) && length(res$table$cols) > 0)
check("enrich: 有 rows", is.list(res$table) && length(res$table$rows) > 0,
      paste("rows=", length(res$table$rows)))
check("enrich: 含 source 列", "source" %in% res$table$cols)
check("enrich: 含 ID 列", "ID" %in% res$table$cols)
check("enrich: 含 Description 列", "Description" %in% res$table$cols)

# 把表格回传（模拟前端把 result 交回绘图）-> 看 source 分布
srcs <- sort(unique(vapply(res$table$rows, function(r) r$source, "")))
cat("  source 分布:", paste(srcs, collapse = "/"), "\n")
check("enrich: 至少含 go 来源", "go" %in% srcs)

cat("\n=== run_enrich_plot_impl（3 个富集图）===\n")
for (fn in c("go_barplot", "go_dotplot", "pathway_ccplot")) {
  pr <- run_enrich_plot_impl(list(
    plot_fn = fn, result = res$table, args = list(top = 10), req_id = 2
  ))
  check(paste0(fn, ": ok"), isTRUE(pr$ok), pr$error)
  check(paste0(fn, ": kind=image"), identical(pr$kind, "image"))
  check(paste0(fn, ": base64 png"),
        is.character(pr$image) && grepl("^data:image/png;base64,", pr$image))
}

cat("\n=== 来源过滤契约（2026-10-23 sources 放宽后）===\n")
# go_barplot / go_dotplot 已放宽到任意来源（包内 .tcm_inject_group_key 在无
# ONTOLOGY 时退化为按 source 单色/不分面），故纯 pathway 数据现在**应出图**。
rows_rp <- Filter(function(r) r$source != "go", res$table$rows)
res_rp_bar <- run_enrich_plot_impl(list(
  plot_fn = "go_barplot",
  result = list(cols = res$table$cols, rows = rows_rp),
  args = list(top = 10), req_id = 3
))
check("go_barplot 对纯 pathway 数据：现在应出图(ok=TRUE)",
      isTRUE(res_rp_bar$ok), res_rp_bar$error)

# pathway_ccplot 仍只吃 reactome/wikipathways -> 喂 go 数据应被来源过滤拒绝
rows_go <- Filter(function(r) r$source == "go", res$table$rows)
res_go_cc <- run_enrich_plot_impl(list(
  plot_fn = "pathway_ccplot",
  result = list(cols = res$table$cols, rows = rows_go),
  args = list(top = 10), req_id = 4
))
check("pathway_ccplot 对纯 go 数据：友好拒绝(ok=FALSE)",
      !isTRUE(res_go_cc$ok), res_go_cc$error)

cat("\n=== 契约注册表完整性 ===\n")
reg <- .TCMNP_ENRICH_PLOT
for (fn in c("go_barplot", "go_dotplot", "pathway_ccplot")) {
  s <- reg[[fn]]
  check(paste0(fn, ": 有 first_arg"), is.character(s$first_arg) && nzchar(s$first_arg))
  check(paste0(fn, ": 有 sources"), is.character(s$sources) && length(s$sources) > 0)
  check(paste0(fn, ": 有 required 契约"), is.character(s$required) && length(s$required) > 0)
}

cat("\n=== 画布高度自适应（2026-10-19 boss 实测 y 轴标签重叠）===\n")
# 修复前：run_and_capture 写死 8x6 英寸@96dpi = 768x576 像素，
# 而 GO 柱状图最多 3 本体 x top 10 = 30 行标签 -> 必挤。
# 断言方式：直接读 PNG 头里的像素高度 —— 只有高度真的变了才算修复生效
# （只查代码里有没有 height 参数 = 假通过）。
png_size <- function(raw) {
  stopifnot(identical(rawToChar(raw[13:16]), "IHDR"))
  be_int <- function(b) sum(as.numeric(b) * 256^(3:0))
  c(w = be_int(raw[17:20]), h = be_int(raw[21:24]))
}

for (fn in c("go_barplot", "go_dotplot")) {
  pr <- run_enrich_plot_impl(list(plot_fn = fn, result = res$table,
                                  args = list(top = 10), req_id = 9))
  check(paste0(fn, ": ok"), isTRUE(pr$ok), pr$error)
  if (isTRUE(pr$ok)) {
    raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", pr$image))
    sz <- png_size(raw)
    # 30 行 -> 0.42*30+2.4 = 15 英寸 -> 约 1440 px（远高于旧的 576）
    check(paste0(fn, ": 画布高度随行数增大（> 800 px）"), sz[["h"]] > 800,
          paste("h =", sz[["h"]], "px"))
    check(paste0(fn, ": 宽度保持 8 英寸档（约 768 px）"),
          abs(sz[["w"]] - 768) < 12, paste("w =", sz[["w"]], "px"))
  }
}

# 小结果集不应被过度拉高（否则 3 条结果也出 15 英寸的图）
n_rows_small <- .estimate_plot_rows(
  data.frame(ONTOLOGY = "BP", Description = "x", p.adjust = 0.01), "go_barplot",
  list(top = 10))
check("估算函数：1 行数据的 go 图只算 1 行", identical(as.integer(n_rows_small), 1L),
      n_rows_small)
check("估算函数：degree_plot 按 3 类 x top（数据够时）",
      identical(.estimate_plot_rows(
        data.frame(herb = rep("a", 100), molecule = rep("b", 100),
                   target = rep("c", 100)),
        "degree_plot", list(top = 5)), 15L))
check("估算函数：degree_plot 数据不足时按实际可用行数封顶",
      identical(.estimate_plot_rows(
        data.frame(herb = "a", molecule = "b", target = "c"),
        "degree_plot", list(top = 5)), 1L))

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("ENRICH_TEST_ALL_PASS\n")
