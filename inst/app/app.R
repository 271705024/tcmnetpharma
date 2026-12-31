# tcmnetpharma GUI 入口（薄入口，业务逻辑一律在 R/*.R）
#
# 遵循 RDesk 五层规范：app.R 只做 source + 后端探测 + App$new + init_handlers + app$run。
# 铁律：主进程不 library 重包（重计算全走 async worker）；tcmnetpharma 仅在 worker 内加载。

# app_dir 定位：
#   打包运行   -> R_BUNDLE_APP 已设，getwd() 即 bundle 根
#   开发运行   -> Rscript 从 gui-app/ 目录启动，getwd() 即 app 根
# 两者统一用 getwd()，RDesk 打包时会把工作目录切到 bundle。
app_dir <- getwd()

library(RDesk)

# 动态 source 后端模块（RDesk 目录打包 / 热重载依赖此模式）
# 放在后端探测之前，是为了能用 R/*.R 里的 .log_info 把探测结果写进运行日志。
lapply(
  list.files(file.path(app_dir, "R"), pattern = "\\.R$", full.names = TRUE),
  source
)

# 跨设备分发 locale 兜底（2026-10-15，P0+P1）
# 即使 runtime/R/etc/Renviron.site 与 bundle .Renviron 被用户机器环境覆盖，
# 主进程也强制 UTF-8，并把实际 locale 写进运行日志（铁律 28 可见性）。
# 注：worker 子进程（tcmnetpharma 在此加载）的 locale 由 Renviron.site 固化保障。
.tcmnp_ensure_utf8 <- function() {
  if (l10n_info()[["UTF-8"]]) {
    .log_info("tcmnetpharma locale (主进程): ", Sys.getlocale())
    return(invisible(NULL))
  }
  # 主键 .UTF-8（语言中立、跨机必支持），en_US.UTF-8 作为可用时的英文回退
  for (loc in c(".UTF-8", "en_US.UTF-8")) {
    ok <- suppressWarnings(
      !inherits(try(Sys.setlocale("LC_ALL", loc), silent = TRUE), "try-error"))
    if (ok && l10n_info()[["UTF-8"]]) break
  }
  .log_info("tcmnetpharma locale (主进程): ", Sys.getlocale())
  if (!l10n_info()[["UTF-8"]]) {
    warning("tcmnetpharma: 主进程 locale 仍非 UTF-8（", Sys.getlocale(),
            "），中文数据可能静默失效；请确认系统支持 .UTF-8 / en_US.UTF-8")
  }
  invisible(NULL)
}
.tcmnp_ensure_utf8()

# ---------------------------------------------------------------------------
# async 后端选型（2026-12-19）：**默认 mirai，callr 需环境变量显式强制**
#
# RDesk 有两种后端（RDesk:::rdesk_async 内读 `getOption("rdesk.async_backend")`，
# 且该选项**每次调用现读** —— 见其源码第 15 行）：
#   "mirai" —— 取消**只抑制回调**，任务仍在守护进程里继续跑（源码原文：
#     The running task cannot be interrupted; only callbacks are suppressed）。
#   "callr" —— `rdesk_cancel_job()` 会 `job$kill()`，**真正杀掉进程**。
#
# 2026-12-19 决策：**默认降级 mirai**（boss 拍板）。背景——
#   历史上默认「probe 实测 callr 能不能起 → 能则 callr」的策略，在真机 exe 下
#   反复踩坑（见 docs/exe-B-acceptance-2026-12-18.md §5/§6）：
#   * callr worker 在真机 exe（CEF launcher 环境）偶发 "could not start R,
#     exited with non-zero status"（R 启动即崩、stderr/stdout 均空、is_alive=FALSE）；
#   * 该故障与 supervise 开关无关（TRUE/FALSE 均复现）、与序列化内容无关
#     （无窗口完全复刻 args 连续 5-8 次全成功）、仅真机 exe 环境敏感；
#   * warmup 能起、run_query 偶发失败，呈环境敏感，无窗口无法复现，短期难根治。
#   为保证分发版可用，默认走稳定已验证的 mirai；callr 保留为逃生口：
#     设 TCMNP_ASYNC_BACKEND=callr  → 强制 callr（取消真杀进程，偶发失败风险自担）
#     设 TCMNP_ASYNC_BACKEND=mirai → 强制 mirai
#     未设                          → 默认 mirai
# ---------------------------------------------------------------------------
options(rdesk.async_backend = local({
  .forced <- Sys.getenv("TCMNP_ASYNC_BACKEND", "")
  if (nzchar(.forced)) {
    .log_info("async_backend", chosen = .forced, source = "env_forced")
    return(.forced)
  }
  .chosen <- "mirai"
  .log_info("async_backend", chosen = .chosen, source = "default",
            note = "cancel=callback suppression only; callr 偶发启动失败，默认降级 mirai")
  .chosen
}))

app <- App$new(
  title  = "tcmnetpharma 中药网络药理学分析",
  width  = 1200L,
  height = 800L,
  www    = file.path(app_dir, "www")
)

init_handlers(app)
app$run()
