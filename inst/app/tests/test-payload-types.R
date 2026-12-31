# ============================================================================
# GUI 层：JSON payload 类型宽容自测（防 2026-10-19 缺陷复发）
#
# 缺陷实录（boss 实测「富集又超时了」的真因）：
#   RDesk 把 JSON 的**顶层数组/字符串**转成 R `list`，而 run_enrich_impl 当时
#   直接把 payload$ont / payload$species 传给 tcm_enrich()，包内 match.arg()
#   遇到 list 抛 "'arg' must be NULL or a character vector"：
#     [19:53:16] enrich_begin  n_genes=1115 species=human
#     [19:53:18] enrich_unhandled error='arg' must be NULL or a character vector
#     [19:53:18] enrich_end   ok=FALSE secs=2.75
#   2.75 秒 = clusterProfiler/DOSE 的加载时间 —— 根本没进计算，用户却读成"超时"。
#
# 本文件按「RDesk 会怎么传」构造 payload（全 list 包装），逐个 handler 验证。
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-payload-types.R"
# ============================================================================

options(warn = 1)
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")

if (!exists("async_progress", mode = "function"))
  async_progress <- function(p, msg) invisible(NULL)

suppressPackageStartupMessages({
  source(file.path(app_dir, "R", "adapter.R"))
  source(file.path(app_dir, "R", "query-args.R"))   # normalize_query_args() 在此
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
as_l <- function(x) as.list(x)   # 模拟 JSON 数组 -> R list

cat("=== 0) .unwrap_scalar_lists 单元行为 ===\n")
check("list('x') -> 'x'",
      identical(.unwrap_scalar_lists(list("x")), "x"))
check("list(1)[[1]] -> 1",
      identical(.unwrap_scalar_lists(list(1)), 1))
check("带名字的 list 不动",
      identical(.unwrap_scalar_lists(list(a = 1, b = 2)), list(a = 1, b = 2)))
check("data.frame 不动",
      is.data.frame(.unwrap_scalar_lists(data.frame(a = 1))))
na <- .normalize_args(list(herb = list("mahuang"), n = list(30)))
check("normalize_args 拆标量", identical(na$herb, "mahuang") && identical(na$n, 30))

cat("\n=== 1) run_enrich_impl：全 list 包装（原崩溃场景）===\n")
hit <- suppressWarnings(tcm_intersect_target("\u9ebb\u9ec4", "Asthma"))
genes <- hit$target_symbol
check("前置：拿到交集基因", length(genes) > 1000L, length(genes))

res <- run_enrich_impl(list(
  genes = as_l(genes),
  species = as_l("human"),
  ont = as_l(c("GO", "Reactome", "WikiPathways")),
  pvalueCutoff = as_l(0.05),
  req_id = 1
))
check("enrich: ok（list payload 不再崩）", isTRUE(res$ok), res$error)
check("enrich: 有结果", isTRUE(res$ok) && length(res$table$rows) > 0,
      if (isTRUE(res$ok)) length(res$table$rows) else res$error)
check("enrich: 结果里 source 至少两源",
      isTRUE(res$ok) &&
        length(unique(vapply(res$table$rows, function(r) r$source, ""))) >= 2L)

cat("\n=== 2) run_intersect_impl：全 list 包装 ===\n")
r2 <- run_intersect_impl(list(
  herb = as_l(c("\u9ebb\u9ec4", "\u6842\u679d")), disease = as_l("Asthma"),
  type = as_l("Herb_cn_name"), match = as_l("exact"),
  ob = as_l(30), dl = as_l(0.18), minScore = as_l(0), req_id = 2
))
check("intersect: ok（list payload 不再崩）", isTRUE(r2$ok), r2$error)
check("intersect: 有结果", isTRUE(r2$ok) && length(r2$table$rows) > 1000,
      if (isTRUE(r2$ok)) length(r2$table$rows) else r2$error)

cat("\n=== 3) run_query_impl：args 内层 list 包装 ===\n")
r3 <- run_query_impl(list(
  fn = "herb_target",
  args = list(herb = as_l("\u9ebb\u9ec4"), type = as_l("Herb_cn_name"),
              OB.value = as_l(30), DL.value = as_l(0.18)),
  req_id = 3
))
check("query: ok（args 内 list 被拆开）", isTRUE(r3$ok), r3$error)
check("query: 有结果", isTRUE(r3$ok) && length(r3$table$rows) > 0,
      if (isTRUE(r3$ok)) length(r3$table$rows) else r3$error)

cat("\n=== 4) 宽容类型 ≠ 放过错误值（错值仍要给可读错误）===\n")
r4 <- run_enrich_impl(list(genes = as_l(c("TP53", "BRCA1")),
                           species = as_l("rat"), req_id = 4))
check("非法 species -> ok=FALSE", !isTRUE(r4$ok), r4$error)
check("非法 species -> 提示含 should be one of",
      is.character(r4$error) && grepl("should be one of", r4$error), r4$error)

cat("\n=== 5) 空输入的提示不能被类型归一吃掉 ===\n")
r5 <- run_enrich_impl(list(genes = list(character(0)), req_id = 5))
check("空基因 -> ok=FALSE 且提示输入",
      !isTRUE(r5$ok) && grepl("\u57fa\u56e0", r5$error), r5$error)

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("PAYLOAD_TYPES_ALL_PASS\n")
