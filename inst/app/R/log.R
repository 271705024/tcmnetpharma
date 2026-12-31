# ============================================================================
# TCMNP GUI 运行日志 (log.R)
#
# 目的（2026-09-28，boss 要求「每次测试有日志方便定位」）：
#   GUI 出问题时必须能拿到**可定位**的现场记录，而不是只有「点了没反应」。
#
# ⚠️ 缺陷史（2026-09-28 第二轮加固）：
#   旧实现把**整行格式化 + 写盘**都包在 `try(..., silent = TRUE)` 里。
#   GUI 实测出现「同一次会话里 2 条 ui_query_result 无声消失」（后端确认已发送，
#   RDesk app.log 有 `Sending message to UI [type=run_query_result]` 记录）
#   —— 一旦 sprintf/writeBin 因多字节字符或环境差异出错，那一行就**静默蒸发**。
#   日志是排查的唯一依据，「日志自己悄悄丢行」比「报错」危险得多（铁律 27）。
#   → 现改为三段式：
#     ① 正常格式化（并对非 ASCII 显式标 UTF-8，保证 substr 按字符截断）；
#     ② 失败则写**纯 ASCII 降级行**（保住「某事件发生过」这个事实）；
#     ③ 连写盘都失败则退到 stderr，绝不静默。
#   另外每行带 `#序号` 与 `pid`：序号跳号即说明有丢行，多进程交错也一眼可辨。
#
# 设计约束：
#   - 必须在 async worker 进程内也能用 → 自包含，不碰 app$ 任何方法
#   - 中文安全 → 以**二进制追加 UTF-8 字节**写盘，绕开 R 的 locale
#     （铁律 14：R 生成含中文产物时不要依赖 locale）
#   - 位置：%LOCALAPPDATA%/tcmnetpharma/logs/gui-YYYYMMDD.log（兜底 tempdir()）
#
# 用法：
#   .log_info("query_begin", fn = "herb_target", keyword = "mahuang")
#   .log_error("query_fail", fn = "x", error = conditionMessage(e))
# ============================================================================

.tcmnp_log_dir <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      base <- Sys.getenv("LOCALAPPDATA", unset = "")
      if (!nzchar(base) || !dir.exists(base)) base <- tempdir()
      d <- file.path(base, "tcmnetpharma", "logs")
      if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
      cached <<- d
    }
    cached
  }
})

.tcmnp_log_path <- function() {
  file.path(.tcmnp_log_dir(), paste0("gui-", format(Sys.Date(), "%Y%m%d"), ".log"))
}

# 单调序号（每进程独立；配合 pid 可定位丢行/交错）
.tcmnp_log_seq <- local({
  n <- 0L
  function() { n <<- n + 1L; n }
})

# 任意值 -> 一行短文本（截断，避免单条日志撑爆）
# list 展开成 k=v 形式：前端上报的 detail 经 JSON→R 就是 named list，
# 直接 as.character() 会丢掉键名，定位时看不出是哪个字段。
.tcmnp_log_fmt <- function(x, max_chars = 400L) {
  s <- tryCatch({
    if (is.list(x)) x <- unlist(x, use.names = TRUE)
    if (!is.null(names(x)) && any(nzchar(names(x)))) {
      paste(sprintf("%s=%s", names(x), as.character(x)), collapse = ";")
    } else {
      paste(as.character(x), collapse = ",")
    }
  }, error = function(e) "<unprintable>")
  if (length(s) != 1L || is.na(s)) s <- "<unprintable>"
  # 控制字符转义 —— 保住「一行一事件」不变量。
  # 若 detail 含真实换行（前端上报的 error 文本很可能带换行），
  # 直接落盘会把 1 条事件拆成 2 行 → 行数统计/序号连续性全部失真
  # （自测 T4 抓到的真实缺陷）。反斜杠必须最先转义，否则会二次转义。
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  # 非 ASCII 一律显式标 UTF-8：这样 nchar(,"chars")/substr 按**字符**而非字节
  # 截断，不会把一个多字节字符切成两半（旧实现正是缺了这一步）。
  if (nzchar(s) && any(charToRaw(s) > as.raw(127))) {
    Encoding(s) <- "UTF-8"
  }
  nc <- tryCatch(nchar(s, "chars"), error = function(e) NA_integer_)
  if (!is.na(nc) && nc > max_chars) {
    s <- paste0(substr(s, 1L, max_chars), "...(truncated)")
  }
  s
}

# 统一行格式：[时间] [级别] #序号 pid=xxxxx 事件名 detail
.tcmnp_log_build <- function(level, event, detail) {
  sprintf("[%s] [%-5s] #%06d pid=%-6d %-22s %s\n",
          format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          level, .tcmnp_log_seq(), Sys.getpid(), event, detail)
}

.tcmnp_log <- function(level, event, ...) {
  fields <- list(...)
  detail <- tryCatch({
    if (length(fields) && !is.null(names(fields))) {
      paste(vapply(seq_along(fields), function(i) {
        nm <- names(fields)[i]
        if (is.null(nm) || !nzchar(nm)) nm <- paste0("arg", i)
        sprintf("%s=%s", nm, .tcmnp_log_fmt(fields[[i]]))
      }, character(1L)), collapse = " ")
    } else ""
  }, error = function(e) "<detail_unavailable>")

  lines <- character(0)
  # ① 正常行
  ok_line <- tryCatch(.tcmnp_log_build(level, event, detail), error = function(e) NULL)
  if (!is.null(ok_line) && !is.na(ok_line)) lines <- c(lines, ok_line)
  # ② 降级行（纯 ASCII，保证「事件发生过」这一事实不丢）
  if (!length(lines)) {
    lines <- tryCatch(sprintf("[%s] [ERROR] #%06d pid=%-6d log_format_failed level=%s event=%s\n",
                              format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                              .tcmnp_log_seq(), Sys.getpid(),
                              gsub("[^ -~]", "?", as.character(level)),
                              gsub("[^ -~]", "?", as.character(event))),
                      error = function(e) character(0))
  }
  if (!length(lines)) return(invisible(FALSE))

  # ③ 写盘；失败退 stderr（绝不静默）
  ok <- tryCatch({
    con <- file(.tcmnp_log_path(), open = "ab")
    on.exit(close(con), add = TRUE)
    writeBin(charToRaw(enc2utf8(lines[1])), con)
    TRUE
  }, error = function(e) FALSE)

  if (!isTRUE(ok)) {
    try(cat(lines[1], file = stderr()), silent = TRUE)
  }
  invisible(ok)
}

.log_info  <- function(event, ...) .tcmnp_log("INFO",  event, ...)
.log_warn  <- function(event, ...) .tcmnp_log("WARN",  event, ...)
.log_error <- function(event, ...) .tcmnp_log("ERROR", event, ...)

# 供前端/用户查看：日志文件路径
.log_path <- function() .tcmnp_log_path()


# ---------------------------------------------------------------------------
# 缓存/垃圾清理（2026-10-20 boss 问「每次运行产生的缓存都在哪，有自动清理吗」）
#
# 程序自身产生的东西只有三处，**都在这台机器的用户目录里，不在安装目录**：
#   1. 运行日志   %LOCALAPPDATA%/tcmnetpharma/logs/gui-YYYYMMDD.log（每天一个，几十 KB）
#   2. R 临时目录 %TEMP%/RtmpXXXX（每次调用 R 建一个；正常退出会自动删，
#                 但异常退出/被强杀会残留 —— 实测累积了 935 个）
#   3. WebView2 缓存（RDesk 自己的 user-data-dir，由 WebView2 管理）
# 用户导出 的 CSV/PNG 不在此列（他自己选路径）。
#
# 清理策略（保守，只删"确定是自己的 + 确定够旧"）：
#   · Rtmp*：仅当目录名以 Rtmp 开头、位于 tempdir 下、且最后修改 > KEEP_DAYS 天
#   · 日志：仅删 %LOCALAPPDATA%/tcmnetpharma/logs 下超过 KEEP_DAYS 天的 gui-*.log
# 绝不动 tempdir 下其它程序的文件，也绝不动用户文档。
# ---------------------------------------------------------------------------
.tcmnp_cleanup_cache <- function(keep_days = 3L, log_keep_days = 7L) {
  res <- list(rtmp_removed = 0L, rtmp_bytes = 0, log_removed = 0L, log_bytes = 0)
  now <- Sys.time()
  dir_bytes <- function(p) {
    f <- list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE)
    if (!length(f)) return(0)
    sum(file.info(f)$size, na.rm = TRUE)
  }
  try({
    td <- tempdir()
    cand <- list.dirs(td, recursive = FALSE, full.names = TRUE)
    cand <- cand[grepl("^Rtmp", basename(cand))]
    for (d in cand) {
      mt <- suppressWarnings(file.info(d)$mtime)
      if (is.na(mt) || as.numeric(difftime(now, mt, units = "days")) < keep_days) next
      sz <- dir_bytes(d)
      ok <- suppressWarnings(unlink(d, recursive = TRUE, force = TRUE))
      if (identical(ok, 0L)) {
        res$rtmp_removed <- res$rtmp_removed + 1L
        res$rtmp_bytes <- res$rtmp_bytes + sz
      }
    }
  }, silent = TRUE)
  try({
    d <- .tcmnp_log_dir()
    fs <- list.files(d, pattern = "^gui-\\d{8}\\.log$", full.names = TRUE)
    for (f in fs) {
      mt <- suppressWarnings(file.info(f)$mtime)
      if (is.na(mt) || as.numeric(difftime(now, mt, units = "days")) < log_keep_days) next
      sz <- file.info(f)$size
      if (identical(suppressWarnings(unlink(f, force = TRUE)), 0L)) {
        res$log_removed <- res$log_removed + 1L
        res$log_bytes <- res$log_bytes + sz
      }
    }
  }, silent = TRUE)
  res
}
