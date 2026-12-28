#!/usr/bin/env Rscript
# tcmnetpharma 外部化数据拉取脚本
# ---------------------------------------------------------------------------
# 背景：inst/extdata/*.parquet（19 个运行时数据文件，共 ~183 MB）按 1b 决策
#       已从 git 历史中移除、不入库。数据通过 GitHub Releases 或 Zenodo(DOI)
#       分发，本脚本将其下载到 inst/extdata/ 供本地构建 / 测试 / exe 打包使用。
#
# 用法：
#   Rscript tools/fetch-data.R                    # 默认从 Zenodo 拉取（推荐）
#   Rscript tools/fetch-data.R <BASE_URL>         # 覆盖数据源
#   或 export TCMNETPHARMA_DATA_URL=<BASE_URL> 再 Rscript tools/fetch-data.R
# 默认 <BASE_URL> = https://zenodo.org/records/23681367/files
#        （数据集概念 DOI 10.5281/zenodo.23681366，始终解析最新版；但下载端点必须用
#         版本记录 23681367 以锁定 v1.3.0 的 19 个 parquet——概念记录 /files 实测 404，
#         不可直接改成概念记录号，否则本机 fetch / CI / exe 打包全部断流）
# 其他源：任何提供同名 19 个 parquet 的 HTTP 目录 / 对象存储镜像（传参或设 env 覆盖）
#
# 韧性（bug 1228 / BUG-06 / NEW-BUG-01，2026-12-28）：
#   · 逐文件按 tools/data-sha256sums.txt 校验大小与 SHA-256，完整则跳过；
#   · 一律下载到 <file>.part，仅大小与 SHA-256 全部通过后原子提交为 <file>，
#     半成品与损坏内容永不落进目标路径；
#   · 半截 .part 自动 curl -C - 断点续传；同大小/超长损坏删除 .part 全量重下；
#   · curl 内置 --retry 5 + R 侧 3 轮重试，弱网中断后重跑恢复成本近零；
#   · 官方 Zenodo 源严格校验哈希；自定义镜像仅把清单当提示，不误拒合法镜像。
# ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)

# 默认数据源：Zenodo（概念 DOI 10.5281/zenodo.23681366，始终解析最新版；
#            default_data_url 用版本记录 23681367 锁定 v1.3.0 数据，勿改概念记录号）
default_data_url <- "https://zenodo.org/records/23681367/files"

data_url <- Sys.getenv("TCMNETPHARMA_DATA_URL", unset = "")
if (length(args) >= 1 && !grepl("^--", args[1])) data_url <- args[1]
if (data_url == "") data_url <- default_data_url
base <- sub("/$", "", data_url)
strict <- identical(base, default_data_url)

message("数据源: ", base, if (strict) "（官方 Zenodo v1.3.0，严格校验 SHA-256）" else "（自定义镜像，哈希仅提示）")

files <- c(
  "disease_main.parquet", "disease_target.parquet",
  "etcm2_disease_gene.parquet", "etcm2_herb_property.parquet",
  "etcm2_herb_target.parquet", "etcm2_mol_adme.parquet",
  "herb_key_collapse.parquet", "herb_key_map.parquet", "herb_main.parquet",
  "layer_a_disease_ontology_map.parquet", "mol_entity_alias.parquet",
  "provenance_rows.parquet", "provenance_tables.parquet", "raw_unmapped.parquet",
  "standard_herb_mol_target.parquet", "string_ppi_human.parquet",
  "tcm_mol_indication.parquet", "tcm_network_compat.parquet", "tcm_target_moa.parquet"
)

dest_dir <- file.path("inst", "extdata")
dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

# --- SHA-256 / 大小清单 -----------------------------------------------------
script_dir <- {
  a <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(a)) dirname(sub("^--file=", "", a[[1]])) else getwd()
}
manifest_path <- c(
  file.path(script_dir, "data-sha256sums.txt"),
  file.path(getwd(), "tools", "data-sha256sums.txt")
)
manifest_path <- manifest_path[file.exists(manifest_path)]

expected_hash <- setNames(character(0), character(0))
expected_size <- setNames(numeric(0), character(0))
if (length(manifest_path)) {
  lines <- trimws(readLines(manifest_path[[1]], warn = FALSE))
  # 兼容标准 sha256sum -c：# <file> <size> 注释行提供离线大小，免 19 次 HEAD
  sz_lines <- grep("^#\\s+\\S+\\s+[0-9]+\\s*$", lines, value = TRUE)
  sz_parts <- strsplit(trimws(sub("^#\\s+", "", sz_lines)), "\\s+")
  sz_map <- vapply(sz_parts, function(p) as.numeric(p[[2]]), numeric(1))
  names(sz_map) <- vapply(sz_parts, `[[`, character(1), 1L)

  body <- lines[nzchar(lines) & !grepl("^#", lines)]
  m <- regexec("^([0-9a-fA-F]{64})[[:space:]]+[*]?([^[:space:]]+)$", body)
  hit <- vapply(m, length, integer(1)) == 3L
  if (any(hit)) {
    parts <- regmatches(body[hit], m[hit])
    expected_hash <- vapply(parts, function(p) tolower(p[[2]]), character(1))
    names(expected_hash) <- vapply(parts, function(p) p[[3]], character(1))
    expected_size <- sz_map[names(expected_hash)]
  }
  message("校验清单: ", manifest_path[[1]], "（", length(expected_hash), " 项）")
} else {
  warning("未找到 tools/data-sha256sums.txt，仅按远端 Content-Length 校验完整性")
}

sha256_file <- function(path) {
  if (exists("sha256sum", envir = asNamespace("tools"))) {
    return(unname(tools::sha256sum(path)))
  }
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(file = path, algo = "sha256"))
  }
  if (nzchar(Sys.which("sha256sum"))) {
    out <- system2("sha256sum", path, stdout = TRUE)
    return(sub("[[:space:]].*$", "", out[[1]]))
  }
  stop("无法计算 SHA-256：请安装 digest 包或使用 R >= 4.5")
}

remote_size <- function(url) {
  if (!nzchar(Sys.which("curl"))) return(NA_real_)
  out <- suppressWarnings(system2("curl", c("-sIL", "--max-time", "30", url), stdout = TRUE))
  cl <- out[grepl("^content-length:", out, ignore.case = TRUE)]
  if (!length(cl)) return(NA_real_)
  suppressWarnings(as.numeric(trimws(sub("^[^:]+:", "", cl[[length(cl)]]))))
}

file_size <- function(p) if (file.exists(p)) file.info(p)$size else 0

has_curl <- nchar(Sys.which("curl")) > 0
# --retry-all-errors 需 curl >= 7.71；老系统（如部分 Win10 自带 curl）需降级
curl_ver <- if (has_curl) {
  first <- suppressWarnings(system2("curl", "--version", stdout = TRUE))[1L]
  m <- regmatches(first, regexec("curl ([0-9]+)\\.([0-9]+)", first))[[1L]]
  if (length(m) == 3L) as.numeric(m[[2L]]) * 100 + as.numeric(m[[3L]]) else 0
} else 0
curl_retry_all <- if (curl_ver >= 771L) "--retry-all-errors" else character()
max_tries <- 3L
ok <- 0L

for (f in files) {
  dest <- file.path(dest_dir, f)
  part <- paste0(dest, ".part")
  url <- paste0(base, "/", f)
  want_hash <- if (f %in% names(expected_hash)) unname(expected_hash[[f]]) else NA_character_
  want_size <- if (f %in% names(expected_size)) unname(expected_size[[f]]) else NA_real_
  if (is.na(want_size)) want_size <- remote_size(url)

  hash_matches <- function(path) {
    !strict || is.na(want_hash) ||
      (file_size(path) > 0 && identical(sha256_file(path), want_hash))
  }

  # ① 目标已完整（大小 + 哈希均匹配）→ 直接跳过
  cur <- file_size(dest)
  if (cur > 0 && !is.na(want_size) && cur == want_size && hash_matches(dest)) {
    cat(sprintf("SKIP %s (%d bytes, 已完整)\n", f, cur))
    unlink(part)
    ok <- ok + 1L
    next
  }

  # ② 目标存在但不合格：半截文件转为 .part 复用已下字节，其余删除
  if (cur > 0) {
    if (is.na(want_size) || cur < want_size) {
      if (file_size(part) == 0) file.rename(dest, part) else unlink(dest)
    } else {
      if (cur == want_size && strict && !is.na(want_hash) && !hash_matches(dest)) {
        warning(sprintf("%s 大小一致但 SHA-256 不符（expect %s, got %s），删除损坏文件并完整重下",
                        f, want_hash, sha256_file(dest)))
      } else {
        message(sprintf("  %s 本地文件不合格 (%d/%s bytes)，删除后重下",
                        f, cur, if (is.na(want_size)) "?" else as.character(want_size)))
      }
      unlink(dest)
    }
  }

  # ③ 清理不合格 .part：超长或同大小哈希不符一律删除，避免 -C - 空转
  pcur <- file_size(part)
  if (pcur > 0 && !is.na(want_size)) {
    if (pcur > want_size) {
      message(sprintf("  %s 临时文件超出预期大小 (%d > %d)，删除重下", f, pcur, want_size))
      unlink(part)
      pcur <- 0
    } else if (pcur == want_size && !hash_matches(part)) {
      warning(sprintf("%s 大小一致但 SHA-256 不符（expect %s, got %s），删除损坏临时文件并完整重下",
                      f, want_hash, sha256_file(part)))
      unlink(part)
      pcur <- 0
    }
  }
  cat(sprintf("Fetching %s ...\n", f))

  done <- FALSE
  for (attempt in seq_len(max_tries)) {
    # -C - 仅在 .part 确为半截文件时启用；否则全量下载到 .part
    resume <- has_curl && pcur > 0 && (!is.na(want_size) && pcur < want_size)
    if (has_curl) {
      curl_args <- c("-fL", "--silent", "--show-error",
                     "--retry", "5", "--retry-delay", "2", curl_retry_all,
                     "--connect-timeout", "30", "--max-time", "1800")
      if (resume) curl_args <- c(curl_args, "-C", "-")
      rc <- system2("curl", c(curl_args, "-o", part, url))
    } else {
      rc <- tryCatch({
        method <- if (capabilities("libcurl")) "libcurl" else "auto"
        download.file(url, part, mode = "wb", method = method, quiet = TRUE)
        0L
      }, error = function(e) 1L)
    }
    got <- file_size(part)
    size_ok <- is.na(want_size) || got == want_size
    hash_ok <- rc == 0 && hash_matches(part)
    if (rc == 0 && size_ok && hash_ok) {
      # 原子提交：校验通过前目标路径不出现半成品（Windows 下 rename 不覆盖，先 unlink）
      unlink(dest)
      if (!file.rename(part, dest)) {
        stop(sprintf("提交失败：无法将 %s 重命名为 %s", part, dest), call. = FALSE)
      }
      done <- TRUE
      break
    }
    # 归一化 .part 状态：同大小/超长哈希不符 → 删除全量重下；半截保留续传
    if (!is.na(want_size) && got > want_size) {
      unlink(part)
      pcur <- 0
    } else if (size_ok && !hash_ok) {
      warning(sprintf("  %s 大小达标但 SHA-256 不符，删除损坏临时文件后完整重下", f))
      unlink(part)
      pcur <- 0
    } else {
      pcur <- got
    }
    if (attempt < max_tries) {
      message(sprintf("  第 %d 次未通过（rc=%d, %d/%s bytes），%s重试 %d/%d ...",
                      attempt, rc, got,
                      if (is.na(want_size)) "?" else as.character(want_size),
                      if (pcur == 0) "全量" else "续传", attempt + 1L, max_tries))
    } else {
      stop(sprintf(
        "拉取失败：%s（rc=%d，%d/%s bytes）。已重试 %d 次，可重跑本脚本继续恢复。",
        f, rc, got, if (is.na(want_size)) "?" else as.character(want_size), max_tries
      ), call. = FALSE)
    }
  }
  cat(sprintf("  -> %s (%d bytes%s)\n", dest, file_size(dest),
              if (strict && !is.na(want_hash)) ", SHA-256 OK" else ""))
  ok <- ok + 1L
}

cat(sprintf("完成：%d 个 parquet 已就绪于 %s/\n", ok, dest_dir))
