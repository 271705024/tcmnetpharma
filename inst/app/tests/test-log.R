# =============================================================================
# log.R 对抗性自测
#
# 背景：GUI 实测出现 2 条 ui_query_result **无声消失**（后端确认已发送，
#       RDesk app.log 有对应 `Sending message to UI` 记录）。
#       日志是排查的唯一依据，因此「日志丢行」必须被测试抓住。
#
# ⚠️ 本测试自身必须对 locale 免疫（MEMORY 铁律 32）：
#   C locale 下 R **不解码 `\uXXXX`**，且 `grepl()` 会尝试把 pattern 转成
#   本地编码 → 中文 pattern 匹配必失败。故：
#     ① 中文字面量统一用 rawToChar(<显式 UTF-8 字节>) 构造；
#     ② 比对一律 useBytes = TRUE（原始字节比较，与 locale 无关）。
#
# 每个检查项都配「能证伪它」的用例：
#   - 写入条数必须与读回条数一致（丢行即 FAIL）
#   - 序号必须连续（跳号即 FAIL）
#   - 中文必须原样可读（乱码即 FAIL）
#   - 超长多字节串截断后必须仍是**合法 UTF-8**（切成半个字符即 FAIL）
#   - 正例/反例对照：检测器要能证明"含标记"确实可检出
#
# 运行（两种 locale 都要过）：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#     "D:/R/R-4.6.1/bin/Rscript.exe" --vanilla gui-app/tests/test-log.R
#   LC_ALL=C ... 同上
# =============================================================================

suppressWarnings(suppressMessages({
  if (!requireNamespace("testthat", quietly = TRUE)) stop("需要 testthat")
}))
library(testthat)

# --- 中文字面量：显式 UTF-8 字节，不依赖 locale 的解码 ------------------------
cn <- function(bytes) rawToChar(as.raw(bytes))
CN_DAI_DAI_HUA    <- cn(c(0xE7, 0x8E, 0xB3, 0xE7, 0x8E, 0xB3, 0xE8, 0x8A, 0xB1))          # 玳玳花
CN_KW_EMPTY       <- cn(c(0xE5, 0x85, 0xB3, 0xE9, 0x94, 0xAE, 0xE8, 0xAF, 0x8D,
                          0xE4, 0xB8, 0xBA, 0xE7, 0xA9, 0xBA))                          # 关键词为空
CN_TCM_NETPHARM   <- cn(c(0xE4, 0xB8, 0xAD, 0xE8, 0x8D, 0xAF, 0xE7, 0xBD, 0x91,
                          0xE7, 0xBB, 0x9C, 0xE8, 0x8D, 0xAF, 0xE7, 0x90, 0x86,
                          0xE5, 0xAD, 0xA6))                                            # 中药网络药理学
# 自证：字节构造的值就是目标字（用字节比较，locale 无关）
stopifnot(length(charToRaw(CN_DAI_DAI_HUA)) == 9L)
stopifnot(identical(charToRaw(CN_KW_EMPTY),
                    as.raw(c(0xE5,0x85,0xB3,0xE9,0x94,0xAE,0xE8,0xAF,0x8D,0xE4,0xB8,0xBA,0xE7,0xA9,0xBA))))

# --- 隔离日志目录：抢在 source 之前设好 LOCALAPPDATA --------------------------
.tmp_home <- file.path(tempdir(), paste0("tcmnp-logtest-", Sys.getpid()))
dir.create(.tmp_home, recursive = TRUE, showWarnings = FALSE)
Sys.setenv(LOCALAPPDATA = .tmp_home)

.env <- new.env(parent = globalenv())
sys.source("D:/update new R/gui-app/R/log.R", envir = .env)

.logpath <- .env$.log_path()
if (file.exists(.logpath)) unlink(.logpath)

read_all <- function() {
  if (!file.exists(.logpath)) return(character(0))
  raw <- readBin(.logpath, "raw", file.info(.logpath)$size)
  strsplit(rawToChar(raw), "\n", fixed = TRUE)[[1]]
}
# 字节级包含判断（locale 免疫）
has_bytes <- function(hay, needle) {
  any(vapply(hay, function(h) grepl(needle, h, fixed = TRUE, useBytes = TRUE), logical(1L)))
}

test_that("T1 含中文的 detail 不丢行、不乱码、序号连续", {
  before <- length(read_all())
  .env$.log_info("ui_query_send", detail = list(fn = "herb_target", args.herb = CN_DAI_DAI_HUA))
  .env$.log_info("ui_query_result", detail = list(fn = "etcm", ok = FALSE, rows = 0L,
                                                  error = CN_KW_EMPTY))
  .env$.log_info("ui_query_result", detail = list(fn = "herb_target", ok = TRUE, rows = 298L, error = ""))
  lines <- read_all()
  expect_equal(length(lines) - before, 3L)                 # 丢行即 FAIL
  expect_true(has_bytes(lines, CN_DAI_DAI_HUA))            # 中文原样落盘（未乱码）
  expect_true(has_bytes(lines, CN_KW_EMPTY))
  expect_true(any(grepl("ui_query_result", lines)))
})

test_that("T2 序号单调递增无跳号（发现丢行的探针）", {
  .env$.log_info("seq_probe", n = 1)
  .env$.log_info("seq_probe", n = 2)
  lines <- read_all()
  seqs <- as.integer(sub(".*#([0-9]{6}).*", "\\1", grep("#[0-9]{6}", lines, value = TRUE)))
  expect_gt(length(seqs), 0L)
  expect_equal(seqs, seq_len(length(seqs)))                # 1..N 无缺口
})

test_that("T3 超长多字节 detail 截断后仍是合法 UTF-8（不切半个字符）", {
  long_cn <- paste(rep(CN_TCM_NETPHARM, 120L), collapse = "")   # 720 字
  .env$.log_info("long_detail", detail = long_cn)
  lines <- read_all()
  last <- lines[length(lines)]
  expect_true(grepl("...(truncated)", last, fixed = TRUE))
  expect_true(validUTF8(last))                             # 关键：不能被切坏
})

test_that("T4 emoji / 换行 / 制表符 / NULL 字段也不丢行", {
  before <- length(read_all())
  .env$.log_info("weird", detail = list(
    emoji = "\U0001F9EA", nl = "a\nb", tab = "c\td", nul = NULL,
    num = 3.14, lgl = NA
  ))
  lines <- read_all()
  expect_equal(length(lines) - before, 1L)
  expect_true(validUTF8(paste(lines, collapse = "\n")))
  expect_true(any(grepl("weird", lines)))
})

test_that("T5 0 字段与非法输入不得静默失败（必须有明确返回）", {
  r <- .env$.tcmnp_log("INFO", "no_fields")
  expect_true(isTRUE(r) || identical(r, FALSE))
  expect_true(any(grepl("no_fields", read_all())))
})

test_that("T6 正例/反例对照：检测器确能检出存在的标记、检不出不存在的", {
  marker <- "T6_UNIQUE_MARKER"
  .env$.log_info(marker, k = CN_DAI_DAI_HUA)
  lines <- read_all()
  expect_true(any(grepl(marker, lines)))                    # 正例
  expect_false(any(grepl("T6_DEFINITELY_ABSENT_MARKER", lines)))  # 反例
})

test_that("T7 每行都有时间/级别/序号/pid 四要素", {
  lines <- grep("#[0-9]{6}", read_all(), value = TRUE)
  expect_gt(length(lines), 0L)
  expect_true(all(grepl("^\\[\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}\\] \\[", lines)))
  expect_true(all(grepl("pid=", lines, fixed = TRUE)))
})

cat("\n日志文件：", .logpath, "\n")
cat("总行数  ：", length(read_all()), "\n")
cat("LC_CTYPE：", Sys.getlocale("LC_CTYPE"), "\n")
