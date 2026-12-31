# ============================================================================
# 交集靶点页后端自测（铁律 28：接了就要证伪）
#
# 验证链路：run_intersect_impl(payload) -> tcmnetpharma::tcm_intersect_target()
#          -> rdesk_df_to_list() -> 表格 {cols, rows}（前端 renderTable 消费）
#
# 为什么要单独测：交集页是新加的双实体入口，它的失败路径（药名错 / 病名错 /
# ADME 过严）都表现为"0 行"，若不区分会变成"看起来没结果 = 没有交集"。
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-intersect.R"
# ============================================================================

options(warn = 1)
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")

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

cat("=== 1) 正常路径：麻黄 × Asthma ===\n")
res <- run_intersect_impl(list(
  herb = "\u9ebb\u9ec4", disease = "Asthma",
  type = "Herb_cn_name", match = "exact",
  ob = 30, dl = 0.18, minScore = 0, req_id = 1
))
check("ok", isTRUE(res$ok), res$error)
check("kind=table", identical(res$kind, "table"), paste(res$kind))
check("rows > 1000", isTRUE(res$ok) && length(res$table$rows) > 1000,
      if (isTRUE(res$ok)) length(res$table$rows) else res$error)
check("cols 含 target_symbol", "target_symbol" %in% res$table$cols)
check("cols 含 disease_score", "disease_score" %in% res$table$cols)
check("cols 含 n_molecule", "n_molecule" %in% res$table$cols)
check("首行是 ADORA1（排序契约 + 生物学锚点）",
      isTRUE(res$ok) && identical(res$table$rows[[1]]$target_symbol, "ADORA1"),
      if (isTRUE(res$ok)) res$table$rows[[1]]$target_symbol else res$error)

cat("\n=== 2) 多味药 ===\n")
res2 <- run_intersect_impl(list(
  herb = c("\u9ebb\u9ec4", "\u6842\u679d"), disease = "Asthma",
  type = "Herb_cn_name", match = "exact", req_id = 2
))
check("多味药 ok", isTRUE(res2$ok), res2$error)
check("多味药行数 >= 单味药", isTRUE(res2$ok) &&
        length(res2$table$rows) >= length(res$table$rows),
      if (isTRUE(res2$ok)) length(res2$table$rows) else res2$error)

cat("\n=== 3) 输入校验（前端漏校验时后端必须兜住）===\n")
r_empty <- run_intersect_impl(list(herb = character(0), disease = "Asthma", req_id = 3))
check("空药材 -> ok=FALSE", !isTRUE(r_empty$ok))
r_nodis <- run_intersect_impl(list(herb = "\u9ebb\u9ec4", disease = "", req_id = 4))
check("空疾病 -> ok=FALSE", !isTRUE(r_nodis$ok))

cat("\n=== 4) 查不到时的提示必须可区分（不能笼统 0 行）===\n")
r_badherb <- suppressWarnings(run_intersect_impl(
  list(herb = "\u8fd9\u4e0d\u662f\u836f", disease = "Asthma", req_id = 5)))
check("药名错 -> ok=FALSE", !isTRUE(r_badherb$ok), r_badherb$error)
check("药名错 -> 提示含「交集」或「ADME」（可 actionable）",
      is.character(r_badherb$error) &&
        grepl("\u4ea4\u96c6|\u9608\u503c", r_badherb$error), r_badherb$error)

cat("\n=== 5) ADME 收紧后结果应单调减少 ===\n")
r_loose <- run_intersect_impl(list(herb = "\u9ebb\u9ec4", disease = "Asthma",
                                   ob = 0, dl = 0, req_id = 6))
r_tight <- run_intersect_impl(list(herb = "\u9ebb\u9ec4", disease = "Asthma",
                                   ob = 50, dl = 0.25, req_id = 7))
n_loose <- if (isTRUE(r_loose$ok)) length(r_loose$table$rows) else 0L
n_tight <- if (isTRUE(r_tight$ok)) length(r_tight$table$rows) else 0L
check("ADME 收紧 -> 行数不增", n_tight <= n_loose, sprintf("%d vs %d", n_tight, n_loose))

cat("\n=== 6) 富集进度回调链路（GUI 传 async_progress 给 tcm_enrich）===\n")
msgs <- character(0)
async_backup <- async_progress
async_progress <- function(p, m) { msgs <<- c(msgs, as.character(m)); invisible(NULL) }
er <- run_enrich_impl(list(
  genes = c("TP53", "BRCA1", "EGFR", "KRAS", "PTEN"), species = "human",
  ont = c("GO", "Reactome", "WikiPathways"), pvalueCutoff = 1, req_id = 8
))
async_progress <- async_backup
check("富集 ok", isTRUE(er$ok), er$error)
check("进度消息 >= 4 条（说明阶段真的上报了）", length(msgs) >= 4L,
      paste("msgs=", length(msgs)))
check("进度消息含 GO 阶段", any(grepl("GO", msgs)),
      paste(msgs, collapse = " | "))
check("进度消息含 WikiPathways 阶段", any(grepl("WikiPathways", msgs)),
      paste(msgs, collapse = " | "))

cat("\n=== req_id 必须出现在所有失败路径（2026-10-21「卡住」修复）===\n")
# 缺陷实录：boss 用拼错的疾病名（ulceativecolitis）点取交集，后端 1 秒返回空结果，
# 但返回体**缺 req_id**（13 处 return(fail(...)) 提前返回跳过了赋值），
# 前端无法按 id 收尾 -> 进度条一直挂着 -> 用户读作「卡住」。
# 修法：handler 出口统一 .with_req_id() 兜底。这里锁死这条契约。
fail_cases <- list(
  list(n = "疾病名拼错", r = run_intersect_impl(
    list(herb = "旋覆花", disease = "ulceativecolitis", req_id = 71))),
  list(n = "药材与疾病为空", r = run_intersect_impl(
    list(herb = "", disease = "", req_id = 72))),
  list(n = "其它 handler 空输入", r = run_enrich_impl(
    list(genes = character(0), req_id = 73)))
)
for (cs in fail_cases) {
  check(paste0(cs$n, "：ok=FALSE"), !isTRUE(cs$r$ok), cs$r$ok)
}
# 核心断言：经出口兜底后，任何失败体都必须带 req_id
w1 <- .with_req_id(run_intersect_impl(list(herb = "旋覆花",
                                          disease = "ulceativecolitis",
                                          req_id = 88)), 88)
check("空结果经兜底后携带 req_id", as.integer(w1$req_id) == 88L, w1$req_id)
w2 <- .with_req_id(run_intersect_impl(list(herb = "", disease = "", req_id = 89)), 89)
check("参数校验失败经兜底后携带 req_id", as.integer(w2$req_id) == 89L, w2$req_id)
w3 <- .with_req_id(run_enrich_impl(list(genes = character(0), req_id = 90)), 90)
check("富集空输入经兜底后携带 req_id", as.integer(w3$req_id) == 90L, w3$req_id)

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("INTERSECT_TEST_ALL_PASS\n")
