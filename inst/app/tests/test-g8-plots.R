# ============================================================================
# G8 / PPI / TF 绘图接线自测（铁律 28：接了就要证伪，不靠"没报错"）
#
# 验证链路：run_plot_impl(payload) -> 契约校验 -> 首参名注入 -> 绘图 ->
#          run_and_capture(ggplot) / run_plot_captured(grid) -> base64 png
#
# 覆盖：
#   1) 契约表完整性（11 图，arg / capture / sample 字段齐全）
#   2) 7 个新图 × 内置示例 -> 真出 png（不是"没报错"）
#   3) 原有图回归（改动不能打破既有能力）
#   4) 契约拒绝路径：query 源但列不符 -> ok=FALSE 且**报出缺哪些列**
#   5) TCMNP_SAMPLE_MAP 与契约 sample 逐项一致（防"两处声明"再次漂移）
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-g8-plots.R"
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

is_png_b64 <- function(x) is.character(x) && length(x) == 1L &&
  grepl("^data:image/png;base64,", x)

new_plots <- c("ppi_plot", "degree_plot", "tf_cirplot", "tcm_sankey", "cir_plot")
old_plots <- c("tcm_net", "venn_plot")   # bar_plot 已于 2026-10-23 下线
all_plots <- c(old_plots, new_plots)

cat("=== 1) 契约表完整性 ===\n")
for (fn in all_plots) {
  s <- .TCMNP_PLOT_CONTRACT[[fn]]
  check(paste0(fn, ": 在契约内"), !is.null(s))
  if (is.null(s)) next
  check(paste0(fn, ": arg 已声明"), is.character(s$arg) && nzchar(s$arg))
  check(paste0(fn, ": capture 合法"),
        s$capture %in% c("ggplot", "grid", "mixed"), paste("capture=", s$capture))
  # 2026-10-28 改：sample 要么是**真能取到**的数据集名，要么显式登记为
  # 「该图不内置示例」（哨兵 .TCMNP_SAMPLE_LIVE_ENRICH）。原先只检查
  # `nzchar(sample)`，于是写了个不存在的 "kegg.filter" 也能通过 —— 假通过。
  is_live <- .tcmnp_sample_is_live(fn)
  check(paste0(fn, ": sample 字段已声明"),
        is.character(s$sample) && nzchar(s$sample))
  if (is_live) {
    check(paste0(fn, ": 哨兵带可执行说明"),
          is.character(s$sample_note) && nzchar(s$sample_note))
  } else {
    check(paste0(fn, ": 示例数据真能取到"), !is.null(get_sample_df(fn)),
          "契约登记了 sample 但 get_sample_df() 取不到 —— 悬空引用")
  }
}

cat("\n=== 2) 白名单一致性（SAMPLE_MAP 必须由契约派生）===\n")
check("白名单图数 == 契约图数",
      length(TCMNP_SAMPLE_MAP) == length(.TCMNP_PLOT_CONTRACT),
      sprintf("%d vs %d", length(TCMNP_SAMPLE_MAP), length(.TCMNP_PLOT_CONTRACT)))
for (fn in all_plots) {
  same <- identical(as.character(TCMNP_SAMPLE_MAP[[fn]]),
                    as.character(.TCMNP_PLOT_CONTRACT[[fn]]$sample))
  check(paste0(fn, ": 白名单 sample 与契约一致"), same,
        sprintf("%s vs %s", TCMNP_SAMPLE_MAP[[fn]], .TCMNP_PLOT_CONTRACT[[fn]]$sample))
}

cat("\n=== 3) 7 个新图 × 内置示例 -> 真出图 ===\n")
for (fn in new_plots) {
  arg_nm <- .TCMNP_PLOT_CONTRACT[[fn]]$arg
  args <- list(); args[[arg_nm]] <- NULL
  if (.tcmnp_sample_is_live(fn)) {
    # 按设计不内置示例（富集结果不随包分发）：断言**报错可执行**，
    # 而不是原来那句自解不了的 "no sample for cir_plot"。
    pr <- run_plot_impl(list(fn = fn, source = "sample", args = args, req_id = 10))
    msg <- if (is.null(pr$error)) "" else as.character(pr$error)[1]
    check(paste0(fn, ": 无示例时 ok=FALSE"), !isTRUE(pr$ok))
    check(paste0(fn, ": 不再给 'no sample' 这种无用提示"),
          !grepl("no sample", msg, fixed = TRUE), msg)
    check(paste0(fn, ": 提示指向「富集」页 / 上传"),
          grepl("\u5bcc\u96c6", msg) && grepl("\u4e0a\u4f20|\u8868", msg), msg)
    # 真断言：示例缺失不影响功能 —— 喂一份符合契约的表（query 源）必须出图
    if (identical(fn, "cir_plot")) {
      demo <- data.frame(
        ID = paste0("GO:00000", 1:6),
        Description = paste("demo term", 1:6),
        GeneRatio = paste0(1:6, "/20"),
        BgRatio = paste0(30 + 1:6, "/2000"),
        p.adjust = c(1e-5, 2e-5, 3e-5, 4e-5, 5e-5, 6e-5),
        Count = 6:1,
        stringsAsFactors = FALSE
      )
      rows <- lapply(seq_len(nrow(demo)), function(i) as.list(demo[i, , drop = FALSE]))
      pr2 <- run_plot_impl(list(
        fn = fn, source = "query", cols = names(demo),
        args = list(data = list(cols = names(demo), rows = rows)),
        req_id = 14
      ))
      check(paste0(fn, ": 上传同契约的表可出图"), isTRUE(pr2$ok), pr2$error)
      check(paste0(fn, ": 上传路径真拿到 png"), is_png_b64(pr2$image), pr2$error)
    }
    next
  }
  pr <- run_plot_impl(list(fn = fn, source = "sample", args = args, req_id = 10))
  check(paste0(fn, ": ok"), isTRUE(pr$ok), pr$error)
  check(paste0(fn, ": kind=image"), identical(pr$kind, "image"), paste(pr$kind))
  check(paste0(fn, ": 真拿到 png"), is_png_b64(pr$image),
        if (isTRUE(pr$ok)) "image 非 png base64 或为空" else pr$error)
}

cat("\n=== 4) 原有图回归 ===\n")
for (fn in old_plots) {
  arg_nm <- .TCMNP_PLOT_CONTRACT[[fn]]$arg
  args <- list(); args[[arg_nm]] <- NULL
  if (fn == "venn_plot") args$type <- 1
  pr <- run_plot_impl(list(fn = fn, source = "sample", args = args, req_id = 11))
  check(paste0(fn, ": ok（回归）"), isTRUE(pr$ok), pr$error)
  check(paste0(fn, ": 真拿到 png（回归）"), is_png_b64(pr$image), pr$error)
}

cat("\n=== 5) 契约拒绝路径（不得静默换数据）===\n")
# 给 degree_plot 一份只有 2 列的数据 -> 必须报缺列，且提示里出现缺失列名
bad_rows <- lapply(1:3, function(i) list(herb = paste0("H", i), molecule = paste0("M", i)))
pr <- run_plot_impl(list(
  fn = "degree_plot", source = "query",
  cols = c("herb", "molecule"),
  args = list(data = list(cols = c("herb", "molecule"), rows = bad_rows)),
  req_id = 12
))
check("degree_plot 缺 target 列：ok=FALSE", !isTRUE(pr$ok), pr$error)
check("degree_plot 缺列时提示含 'target'",
      is.character(pr$error) && grepl("target", pr$error),
      paste("实际:", pr$error))

# 未知图：必须显式拒绝，不能落到某条兜底分支静默出图
pr <- run_plot_impl(list(fn = "no_such_plot", source = "sample", args = list(), req_id = 13))
err_txt <- if (is.null(pr$error)) "" else as.character(pr$error)
check("未知图：ok=FALSE 且提示 unknown",
      !isTRUE(pr$ok) && grepl("unknown", err_txt), err_txt)

cat("\n=== 6) 首参名正确性（tcm_sankey 用 data_sankey）===\n")
check("tcm_sankey 契约 arg == data_sankey",
      identical(.TCMNP_PLOT_CONTRACT$tcm_sankey$arg, "data_sankey"),
      .TCMNP_PLOT_CONTRACT$tcm_sankey$arg)
# 用 query 源真跑一遍（走 args[[arg_nm]] 取值 + 注入两条路径）
sk <- tryCatch({
  e <- new.env(); suppressWarnings(data(list = "sankey_data", package = "tcmnetpharma", envir = e))
  get("sankey_data", envir = e)
}, error = function(x) NULL)
if (!is.null(sk)) {
  rows <- lapply(seq_len(min(10, nrow(sk))), function(i) as.list(sk[i, , drop = FALSE]))
  pr <- run_plot_impl(list(
    fn = "tcm_sankey", source = "query", cols = names(sk),
    args = list(data_sankey = list(cols = names(sk), rows = rows)), req_id = 14
  ))
  check("tcm_sankey query 源可用（首参名走通）", isTRUE(pr$ok), pr$error)
  check("tcm_sankey query 源出 png", is_png_b64(pr$image), pr$error)
} else {
  check("sankey_data 可载入", FALSE, "载入失败")
}

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("G8_TEST_ALL_PASS\n")
