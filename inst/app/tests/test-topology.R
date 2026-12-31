# ============================================================================
# G1 拓扑 GUI 串联后端自测（铁律 28：接了就要证伪，不靠"没报错"）
#
# 验证链路：run_topology_impl() -> 三张表 {cols,rows}（核心节点 / 模块汇总 / 模块节点）
#          -> run_topology_plot_impl() -> module_barplot / module_netplot 出图
#
# ⚠️ "没有检查项" ≠ "通过"：除了正常路径，本测试还必须覆盖
#    - 列契约缺失（缺 herb/molecule/target）→ 友好拒绝而非崩溃
#    - 空网络 → 友好拒绝
#    - R 层 0 行输入 → 返回带正确列名的 0 行表（而非 NULL/报错）
#    - 契约校验必须**真的能失败**（喂缺列表给 module_barplot，证伪"假通过"）
#
# 仅桩掉 RDesk 的 async_progress（它只在 worker 异步上下文存在）；其余逻辑
# 全部走与 GUI 运行时相同的函数，确保"接入"是真实可用的。
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-topology.R"
# ============================================================================

options(warn = 1)
# ⚠️ 本会话默认 locale 是 LC_CTYPE=C。C locale 下读含中文的 R 文件会被截断，
# 且中文字符串处理会静默失效（详见 2026-10-17 排查记录）。这里强制切 UTF-8。
invisible(try(Sys.setlocale("LC_CTYPE", ".UTF-8"), silent = TRUE))
invisible(try(Sys.setlocale("LC_COLLATE", ".UTF-8"), silent = TRUE))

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

# 取一列（表格的 rows 是 list of list，列名在 cols 里）
colvals <- function(tab, col)
  vapply(tab$rows, function(r) as.character(r[[col]]), "")
numcol <- function(tab, col)
  suppressWarnings(as.numeric(colvals(tab, col)))

# 2026-10-28：tcm_centrality 增加 coreness 列（D5：与 degree/betweenness/
# closeness 同表给出，省掉用户手工 igraph::coreness 那一步）
CEN_COLS <- c("node", "class", "degree", "betweenness", "closeness", "coreness")
MOD_COLS <- c("module", "size", "hub", "top_targets", "density", "mean_mcode")
NODE_COLS <- c("node", "class", "module", "degree", "betweenness", "closeness",
               "coreness", "mcode_score")

# ============================================================================
cat("=== 1. 契约注册表完整性 ===\n")
reg <- .TCMNP_TOPOLOGY_PLOT
for (fn in c("module_barplot", "module_netplot")) {
  s <- reg[[fn]]
  check(paste0(fn, ": 有注册"), is.list(s))
  check(paste0(fn, ": first_arg"), is.character(s$first_arg) && nzchar(s$first_arg))
  check(paste0(fn, ": sources"), is.character(s$sources) && length(s$sources) > 0)
  check(paste0(fn, ": required 契约非空"),
        is.character(s$required) && length(s$required) > 0)
}
check("module_barplot 走 modules 表",
      identical(reg$module_barplot$first_arg, "modules"))
check("module_netplot 走 network.data 表",
      identical(reg$module_netplot$first_arg, "network.data"))

# ============================================================================
cat("\n=== 2. run_topology_impl（内置示例网络，louvain）===\n")
res <- run_topology_impl(list(
  source = "sample", algorithm = "louvain",
  rem.dis.inter = FALSE, class = NULL, top_n = NULL, req_id = 1
))
check("topo: ok", isTRUE(res$ok), res$error)
check("topo: kind=multi", identical(res$kind, "multi"))
check("topo: centrality 非空", length(res$centrality$rows) > 0)
check("topo: modules 非空", length(res$modules$rows) > 0)
check("topo: module_nodes 非空", length(res$module_nodes$rows) > 0)

for (c0 in CEN_COLS)
  check(paste0("centrality 含列 ", c0), c0 %in% res$centrality$cols)
for (c0 in MOD_COLS)
  check(paste0("modules 含列 ", c0), c0 %in% res$modules$cols)
for (c0 in NODE_COLS)
  check(paste0("module_nodes 含列 ", c0), c0 %in% res$module_nodes$cols)

# 排序契约：核心节点按 betweenness 降序；模块按 size 降序
bt <- numcol(res$centrality, "betweenness")
check("centrality 按 betweenness 降序",
      !is.unsorted(rev(bt)), paste(head(round(bt, 2), 3), collapse = ","))
sz <- as.integer(numcol(res$modules, "size"))
check("modules 按 size 降序", !is.unsorted(rev(sz)), paste(head(sz, 3), collapse = ","))

# MCODE 风格评分必须在 [0,1]（这是它作为"密度"的语义承诺）
ms <- numcol(res$module_nodes, "mcode_score")
check("mcode_score 全部在 [0,1]",
      all(ms >= 0 & ms <= 1, na.rm = TRUE),
      paste("range=", paste(round(range(ms, na.rm = TRUE), 3), collapse = "~")))
# 节点数与网络规模一致时才是有意义的
cat("  节点", length(res$module_nodes$rows), "个 / 模块",
    length(res$modules$rows), "个 / 核心节点",
    length(res$centrality$rows), "个\n")
check("模块 size 之和 == 节点总数",
      sum(sz) == length(res$module_nodes$rows),
      paste(sum(sz), "vs", length(res$module_nodes$rows)))

# ============================================================================
cat("\n=== 3. 三种社区发现算法都能跑通 ===\n")
for (alg in c("louvain", "infomap", "walktrap")) {
  r <- run_topology_impl(list(
    source = "sample", algorithm = alg,
    rem.dis.inter = FALSE, class = NULL, top_n = NULL, req_id = 2
  ))
  check(paste0(alg, ": ok"), isTRUE(r$ok), r$error)
  check(paste0(alg, ": 有模块"), length(r$modules$rows) > 0)
  m2 <- numcol(r$module_nodes, "mcode_score")
  check(paste0(alg, ": mcode_score∈[0,1]"),
        all(m2 >= 0 & m2 <= 1, na.rm = TRUE))
}

# ============================================================================
cat("\n=== 4. 节点类型过滤 + top_n（前端参数确实生效）===\n")
r_tgt <- run_topology_impl(list(
  source = "sample", algorithm = "louvain", rem.dis.inter = FALSE,
  class = "target", top_n = 5, req_id = 3
))
check("class=target: ok", isTRUE(r_tgt$ok), r_tgt$error)
clsv <- colvals(r_tgt$centrality, "class")
check("class=target: 只剩 target", length(unique(clsv)) == 1 && clsv[1] == "target",
      paste(unique(clsv), collapse = "/"))
check("top_n=5: 最多 5 行", length(r_tgt$centrality$rows) <= 5,
      paste("rows=", length(r_tgt$centrality$rows)))

# ============================================================================
cat("\n=== 5. 契约违约：缺列的网络 -> 友好拒绝（不是崩溃、不是假通过）===\n")
bad_nd <- list(cols = c("herb", "molecule"),
               rows = list(list(herb = "mahuang", molecule = "MOL1")))
r_bad <- run_topology_impl(list(
  source = "query", network = bad_nd, algorithm = "louvain",
  rem.dis.inter = FALSE, class = NULL, top_n = NULL, req_id = 4
))
check("缺 target 列: ok=FALSE", !isTRUE(r_bad$ok))
check("缺 target 列: 有明确中文错误", nzchar(r_bad$error %||% ""), r_bad$error)
check("缺 target 列: 错误里点名缺的列", grepl("target", r_bad$error %||% ""), r_bad$error)

# ============================================================================
cat("\n=== 6. 空网络 -> 友好拒绝 ===\n")
r_empty <- run_topology_impl(list(
  source = "query", network = NULL, algorithm = "louvain",
  rem.dis.inter = FALSE, class = NULL, top_n = NULL, req_id = 5
))
check("空网络(query,无 network): ok=FALSE", !isTRUE(r_empty$ok))
check("空网络: 有明确错误", nzchar(r_empty$error %||% ""), r_empty$error)

# R 层 0 行输入：必须返回**带正确列名**的 0 行表，而不是报错/NULL
empty_nd <- data.frame(herb = character(), molecule = character(),
                       target = character(), stringsAsFactors = FALSE)
cen0 <- tcmnetpharma::tcm_centrality(empty_nd)
mod0 <- tcmnetpharma::tcm_modules(empty_nd)
check("R 层 0 行: centrality 是 0 行 df", is.data.frame(cen0) && nrow(cen0) == 0)
check("R 层 0 行: centrality 列名完整",
      setequal(names(cen0), CEN_COLS), paste(names(cen0), collapse = ","))
check("R 层 0 行: modules$nodes 是 0 行 df",
      is.data.frame(mod0$nodes) && nrow(mod0$nodes) == 0)
check("R 层 0 行: modules$modules 列名完整",
      nrow(mod0$modules) == 0, paste(nrow(mod0$modules)))

# ============================================================================
cat("\n=== 7. run_topology_plot_impl（2 张图 -> base64 png）===\n")
for (fn in c("module_barplot", "module_netplot")) {
  pr <- run_topology_plot_impl(list(
    plot_fn = fn, result = res$modules, network = NULL, source = "sample",
    args = list(algorithm = "louvain"), req_id = 6
  ))
  check(paste0(fn, ": ok"), isTRUE(pr$ok), pr$error)
  check(paste0(fn, ": kind=image"), identical(pr$kind, "image"))
  check(paste0(fn, ": base64 png"),
        is.character(pr$image) && grepl("^data:image/png;base64,", pr$image))
}

# ============================================================================
cat("\n=== 8. 契约校验必须真能失败（证伪“假通过”）===\n")
# 喂一张缺 size 列的模块表给 module_barplot -> 必须被拒，而不是画出空图
trimmed <- list(
  cols = setdiff(res$modules$cols, "size"),
  rows = lapply(res$modules$rows, function(r) r[setdiff(names(r), "size")])
)
r_nosize <- run_topology_plot_impl(list(
  plot_fn = "module_barplot", result = trimmed,
  network = NULL, source = "sample", args = list(), req_id = 7
))
check("module_barplot 缺 size 列: 被拒绝", !isTRUE(r_nosize$ok), r_nosize$error)
check("module_barplot 缺 size 列: 点名 size", grepl("size", r_nosize$error %||% ""),
      r_nosize$error)

# 网络图缺 target 列 -> 必须被拒
r_notgt <- run_topology_plot_impl(list(
  plot_fn = "module_netplot", result = res$modules,
  network = bad_nd, source = "query", args = list(), req_id = 8
))
check("module_netplot 缺 target 列: 被拒绝", !isTRUE(r_notgt$ok), r_notgt$error)

# 未知图名 -> 必须被拒（防止前端传错 key 时静默画出别的图）
r_unk <- run_topology_plot_impl(list(
  plot_fn = "no_such_plot", result = res$modules,
  network = NULL, source = "sample", args = list(), req_id = 9
))
check("未知图名: 被拒绝", !isTRUE(r_unk$ok), r_unk$error)

# ============================================================================
cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("TOPO_TEST_ALL_PASS\n")
