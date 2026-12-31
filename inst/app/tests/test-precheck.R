# ============================================================================
# P2.4 网络画前预检 GUI 串联后端自测（铁律 28/41：接了就要证伪）
#
# 验证链路：run_network_precheck_impl() -> 对 tcm_net / ppi_plot / tcm_sankey
# 三种网络图，输入边表/三元组，返回 {ok, report, needs_confirm}。
#
# 必须覆盖：
#   - 正常路径：report 的节点/边计数与 tcm_filter_network 口径一致
#   - 超限（>300 节点）→ needs_confirm = TRUE
#   - 未超限 → needs_confirm = FALSE
#   - 缺列 → ok=FALSE 且 error 可读（不崩）
#   - 空数据 → ok=FALSE
#   - max_nodes 透传生效（改上限能改变 kept 数）
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-precheck.R"
# ============================================================================

options(warn = 1)
invisible(try(Sys.setlocale("LC_CTYPE", ".UTF-8"), silent = TRUE))
invisible(try(Sys.setlocale("LC_COLLATE", ".UTF-8"), silent = TRUE))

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

# 造一个大网络三元组（>300 节点），验证 needs_confirm
make_big_net <- function(n_mol = 400, seed = 7) {
  set.seed(seed)
  mols <- paste0("MOL", seq_len(n_mol))
  data.frame(
    herb = rep("HerbA", n_mol),
    molecule = mols,
    target = paste0("TGT", seq_len(n_mol)),
    stringsAsFactors = FALSE
  )
}

# 造一个大 PPI 边表（>300 节点）
make_big_ppi <- function(n = 400, seed = 7) {
  set.seed(seed)
  nodes <- paste0("G", seq_len(n))
  # 链式相连，保证连通且边数充足
  data.frame(
    node1 = nodes[-n],
    node2 = nodes[-1],
    stringsAsFactors = FALSE
  )
}

# ---- 1. tcm_net 正常路径：report 口径与 tcm_filter_network 一致 ----
test1 <- function() {
  df <- make_big_net()
  payload <- list(fn = "tcm_net", source = "query",
                  cols = c("herb", "molecule", "target"),
                  args = list(data = list(cols = names(df),
                                          rows = unname(split(df, seq_len(nrow(df))))),
                              max_nodes = 100, min_degree = 1, keep = "top_degree"),
                  req_id = 1L)
  res <- run_network_precheck_impl(payload)
  check("tcm_net 预检 ok", isTRUE(res$ok), res$error)
  check("tcm_net kept 节点 <= 100", res$report$n_nodes_kept <= 100L,
        paste(res$report$n_nodes_kept))
  check("tcm_net 原始节点 > 300（触发二次确认前提）", res$report$n_nodes_orig > 300L)
  check("tcm_net needs_confirm（kept>300 时）",
        identical(res$needs_confirm, res$report$n_nodes_kept > 300L))
  check("tcm_net 边数守恒（kept<=orig）",
        res$report$n_edges_kept <= res$report$n_edges_orig)
}

# ---- 2. ppi_plot：min_degree / keep 透传 ----
test2 <- function() {
  df <- make_big_ppi()
  payload <- list(fn = "ppi_plot", source = "query",
                  cols = c("node1", "node2"),
                  args = list(data = list(cols = names(df),
                                          rows = unname(split(df, seq_len(nrow(df))))),
                              max_nodes = 80, min_degree = 1, keep = "top_degree"),
                  req_id = 2L)
  res <- run_network_precheck_impl(payload)
  check("ppi_plot 预检 ok", isTRUE(res$ok), res$error)
  check("ppi_plot kept 节点 <= 80", res$report$n_nodes_kept <= 80L)
  # 链式网络每条边至少一端度 >= 2，min_degree=1 不误删核心链
  check("ppi_plot 边数 > 0（不丢线）", res$report$n_edges_kept > 0L)
}

# ---- 3. tcm_sankey：分层过滤节点数 ----
test3 <- function() {
  df <- data.frame(
    herb = paste0("H", rep(1:5, each = 8)),
    molecule = paste0("M", sample(1:40, 40, replace = TRUE)),
    target = paste0("T", sample(1:40, 40, replace = TRUE)),
    stringsAsFactors = FALSE
  )
  payload <- list(fn = "tcm_sankey", source = "query",
                  cols = names(df),
                  args = list(data_sankey = list(cols = names(df),
                                                 rows = unname(split(df, seq_len(nrow(df))))),
                              max_per_level = 5),
                  req_id = 3L)
  res <- run_network_precheck_impl(payload)
  check("sankey 预检 ok", isTRUE(res$ok), res$error)
  check("sankey 过滤后节点 <= 原始节点",
        res$report$n_nodes_kept <= res$report$n_nodes_orig)
  check("sankey 过滤后行数 <= 原始行数",
        res$report$n_edges_kept <= res$report$n_edges_orig)
  check("sankey 有 truncation 报告", !is.null(res$report$rule))
}

# ---- 4. 缺列 → 可读拒绝（不崩） ----
test4 <- function() {
  df <- data.frame(a = 1:3, b = 4:6)
  payload <- list(fn = "tcm_net", source = "query", cols = c("a", "b"),
                  args = list(data = list(cols = c("a", "b"),
                                          rows = unname(split(df, seq_len(nrow(df))))),
                              max_nodes = 10),
                  req_id = 4L)
  res <- run_network_precheck_impl(payload)
  check("缺列 → ok=FALSE", !isTRUE(res$ok))
  check("缺列 → 有可读 error", nzchar(res$error %||% ""))
}

# ---- 5. 空数据 → ok=FALSE ----
test5 <- function() {
  payload <- list(fn = "tcm_net", source = "query", cols = character(0),
                  args = list(data = list(cols = character(0), rows = list())),
                  req_id = 5L)
  res <- run_network_precheck_impl(payload)
  check("空数据 → ok=FALSE", !isTRUE(res$ok))
}

# ---- 6. sample 源也能预检（内置 network_data / ppi_data） ----
test6 <- function() {
  res <- run_network_precheck_impl(list(fn = "tcm_net", source = "sample",
                                        cols = character(0),
                                        args = list(max_nodes = 100), req_id = 6L))
  check("sample tcm_net 预检 ok", isTRUE(res$ok), res$error)
  res2 <- run_network_precheck_impl(list(fn = "ppi_plot", source = "sample",
                                         cols = character(0),
                                         args = list(max_nodes = 100), req_id = 7L))
  check("sample ppi_plot 预检 ok", isTRUE(res2$ok), res2$error)
}

test1(); test2(); test3(); test4(); test5(); test6()

cat(sprintf("\n结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0L) quit(status = 1L)
