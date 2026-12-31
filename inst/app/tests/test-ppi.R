# ============================================================================
# PPI 子网 GUI 链路自测（2026-10-20 STRING 接入）
#
# 背景：boss 问「PPI 网络图需要什么数据，交集靶点数据也不行？」——
# 答案是不行：交集结果只是**节点列表**（target_symbol），PPI 需要**配对**
# （node1/node2）。本文件验证「列表 → 子网」这一步真的通了：
#   run_ppi_impl(payload) -> tcmnetpharma::tcm_ppi() -> 边表 {cols, rows}
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-ppi.R"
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

# 数据未构建时整文件跳过（与包层 test-ppi.R 一致的守卫）
.p <- tryCatch(tcmnetpharma:::.tcm_parquet_path("string_ppi"), error = function(e) "")
if (!nzchar(.p) || !file.exists(.p)) {
  cat("SKIP: STRING parquet 未构建（先跑 data-raw/string/build_string_parquet.py）\n")
  quit(status = 0)
}

cat("=== 1) 正常路径：一小撮已知靶点 ===\n")
res <- run_ppi_impl(list(
  targets = c("TP53", "MDM2", "BRCA1", "EGFR", "AKT1", "MTOR", "CDK1", "CCNB1"),
  minScore = 700, req_id = 1
))
check("ok", isTRUE(res$ok), res$error)
check("kind=table", identical(res$kind, "table"), res$kind)
check("有边", isTRUE(res$ok) && length(res$table$rows) > 0,
      if (isTRUE(res$ok)) length(res$table$rows) else res$error)
check("列契约 = node1/node2/combined_score",
      isTRUE(res$ok) && identical(res$table$cols, c("node1", "node2", "combined_score")),
      if (isTRUE(res$ok)) paste(res$table$cols, collapse = ",") else "")
check("带 note（说明数据源与阈值）",
      isTRUE(res$ok) && grepl("STRING", res$note %||% ""), res$note)

cat("\n=== 2) 交集靶点直通（boss 的实际场景）===\n")
hit <- suppressWarnings(tcm_intersect_target("\u9ebb\u9ec4", "Asthma"))
res2 <- run_ppi_impl(list(targets = hit$target_symbol, minScore = 700, req_id = 2))
check("交集 1115 靶点 -> 有 PPI 边", isTRUE(res2$ok) && length(res2$table$rows) > 100,
      if (isTRUE(res2$ok)) length(res2$table$rows) else res2$error)
# 边表两端必须都来自交集靶点（子网，不是邻居扩展）
if (isTRUE(res2$ok)) {
  n1 <- vapply(res2$table$rows, function(r) r$node1, "")
  n2 <- vapply(res2$table$rows, function(r) r$node2, "")
  check("两端都在交集靶点内（子网）",
        all(n1 %in% hit$target_symbol) && all(n2 %in% hit$target_symbol),
        sprintf("%d/%d 端点越界", sum(!n1 %in% hit$target_symbol),
                sum(!n2 %in% hit$target_symbol)))
  check("边数 < 理论完全图（不是全连接）",
        length(res2$table$rows) < choose(length(hit$target_symbol), 2))
}

cat("\n=== 3) 输入校验与失败提示 ===\n")
r3 <- run_ppi_impl(list(targets = character(0), req_id = 3))
check("空靶点 -> ok=FALSE", !isTRUE(r3$ok), r3$error)

r4 <- suppressMessages(run_ppi_impl(list(targets = c("NOTAGENE1", "NOTAGENE2"), req_id = 4)))
check("不存在的基因 -> ok=FALSE", !isTRUE(r4$ok), r4$error)
check("提示可 actionable（含阈值/可能原因）",
      is.character(r4$error) && grepl("\u9608\u503c|symbol|STRING", r4$error), r4$error)

cat("\n=== 4) list 包装输入（GUI 的 JSON 转 list）===\n")
r5 <- run_ppi_impl(list(targets = list("TP53", "MDM2"), minScore = list(700), req_id = 5))
check("list 包装不崩且有边", isTRUE(r5$ok) && length(r5$table$rows) >= 1,
      if (isTRUE(r5$ok)) length(r5$table$rows) else r5$error)

cat("\n=== 5) 产物 shape 必须被前端识别为 ppi ===\n")
if (isTRUE(res$ok)) {
  cols <- res$table$cols
  check("含 node1+node2（前端 detectShape 判 ppi 的依据）",
        all(c("node1", "node2") %in% cols), paste(cols, collapse = ","))
}

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("PPI_GUI_ALL_PASS\n")
