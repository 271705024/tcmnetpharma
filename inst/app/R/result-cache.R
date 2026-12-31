# ============================================================================
# 结果缓存 + 预览裁剪（2026-12-19 A 路线：result_ref）
# ----------------------------------------------------------------------------
# 背景：RDesk::App$send() 用 jsonlite::toJSON(auto_unbox=TRUE) 序列化整包结果；
#   61,537 行 × 6 列实测 7.85 s / 8.1 MB（前端只渲染前 500 行），造成 11 s 投递延迟。
# 方案：大表只发前 500 行预览 + total_rows + ref；完整表放本地磁盘缓存
#   （cachem::cache_disk，Shiny 同款缓存后端；bundle 已自带 cachem 1.1.0）。
# 生命周期：缓存目录用 dirname(tempdir()) 下的固定名 → 主进程与 mirai/callr
#   worker 共享同一路径（Shiny 官方对多进程共享缓存的同款写法，见 bindCache 文档）；
#   max_size / max_n / max_age + LRU 自动淘汰；不放网络盘、不做 exists()+get()
#   （直接 get(missing=NULL) + tryCatch，规避 prune 竞态）。
# 安全：缓存未命中（过期/清空）时调用方返回「结果缓存已过期，请重新运行…」，
#   绝不静默用预览 500 行冒充全表。
# ============================================================================

.TCMNP_PREVIEW_N <- 500L
.TCMNP_CACHE_DIR_NAME <- "tcmnp-result-cache"

.tcmnp_cache_dir <- function() {
  d <- file.path(dirname(tempdir()), .TCMNP_CACHE_DIR_NAME)
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

.tcmnp_cache <- local({
  obj <- NULL
  function() {
    if (is.null(obj)) {
      obj <<- cachem::cache_disk(
        dir = .tcmnp_cache_dir(),
        max_size = 300 * 1024^2,
        max_n = 30,
        max_age = 7200,
        evict = "lru",
        destroy_on_finalize = FALSE
      )
    }
    obj
  }
})

# 写入完整表（list(cols=..., rows=list(...))），返回不透明 ref；失败返回 NULL
.tcmnp_cache_put <- function(tab) {
  ref <- tryCatch(
    paste0("ref_", Sys.getpid(), "_",
           digest::digest(list(Sys.time(), runif(1)), algo = "crc32")),
    error = function(e) paste0("ref_", Sys.getpid(), "_", sample.int(1e9, 1))
  )
  ok <- tryCatch({
    .tcmnp_cache()$set(ref, tab)
    TRUE
  }, error = function(e) {
    tryCatch(.log_warn("result_cache_set_fail", error = conditionMessage(e)),
             error = function(e2) NULL)
    FALSE
  })
  if (isTRUE(ok)) ref else NULL
}

# 读完整表；未命中/损坏一律返回 NULL（不抛错、不误用预览）
.tcmnp_cache_get <- function(ref) {
  if (is.null(ref) || !is.character(ref) || length(ref) != 1L || !nzchar(ref)) return(NULL)
  tryCatch({
    v <- .tcmnp_cache()$get(ref, missing = NULL)
    if (is.null(v) || !is.list(v) || is.null(v$cols) || is.null(v$rows)) NULL else v
  }, error = function(e) NULL)
}

# 从完整表抽「优先基因列」的去重值，供前端「用上次查询结果基因 / 送去富集 /
# 交集→PPI / 从当前数据生成 PPI 子网」使用（避免只拿到 500 行预览）
.tcmnp_gene_meta <- function(tab) {
  cols <- tab$cols
  rows <- tab$rows
  if (is.null(cols) || !length(cols) || is.null(rows) || !length(rows)) return(list())
  low <- tolower(as.character(cols))
  pri <- c("target_symbol", "gene", "symbol", "target", "gene_symbol", "\u9776\u70b9", "\u57fa\u56e0")
  idx <- match(pri, low)
  idx <- idx[!is.na(idx)]
  if (!length(idx)) return(list())
  col <- as.character(cols)[idx[1]]
  # 用 原生 `[[` + unlist（C 级循环）取列，避免 R 闭包逐行调用；
  # 实测在 exe 的 R 进程里闭包版 vapply 61,537 行要 11–13 s，primitive 版 <0.5 s。
  vals_list <- lapply(rows, "[[", col)
  flat <- tryCatch(unlist(vals_list, use.names = FALSE), error = function(e) NULL)
  if (!is.null(flat) && length(flat) == length(rows)) {
    vals <- trimws(as.character(flat))
  } else {
    vals <- vapply(seq_along(rows), function(i) {
      z <- vals_list[[i]]
      if (is.null(z) || !length(z)) "" else trimws(as.character(z[[1]]))
    }, character(1), USE.NAMES = FALSE)
  }
  vals <- unique(vals[nzchar(vals) & !is.na(vals)])
  if (!length(vals)) return(list())
  list(gene_col = col, genes = I(vals))
}

# worker 侧提取基因元数据（worker 的常规 R 进程里逐行 vapply 很快；
# 主进程在 RDesk 事件循环下逐行循环慢 ~100x，故必须提前在 worker 算好随结果带回）
.tcmnp_attach_gene_meta <- function(res) {
  if (!is.list(res) || !isTRUE(res$ok)) return(res)
  for (nm in c("table", "centrality", "modules", "module_nodes")) {
    tab <- res[[nm]]
    if (is.list(tab) && !is.null(tab$cols) && !is.null(tab$rows)) {
      # 交集结果每行带着 herb_targets/disease_targets 的属性（全量字符向量副本）：
      # 1115 行 → RDS 27 MB / 写缓存 4 s。缓存与预览只需 names，先在 worker 剥掉。
      rows0 <- tab$rows
      if (length(rows0) && is.list(rows0[[1]])) {
        a1 <- attributes(rows0[[1]])
        if (!is.null(a1) && length(setdiff(names(a1), "names")) > 0L) {
          tab$rows <- lapply(rows0, function(r) {
            nm <- names(r)
            attributes(r) <- if (is.null(nm)) NULL else list(names = nm)
            r
          })
        }
      }
    }
    if (is.list(tab) && !is.null(tab$cols) && !is.null(tab$rows) && is.null(tab$gene_col)) {
      t0 <- Sys.time()
      meta <- tryCatch(.tcmnp_gene_meta(tab), error = function(e) list())
      if (length(meta)) {
        tab$gene_col <- meta$gene_col
        tab$genes <- meta$genes
      }
      res[[nm]] <- tab
      if (length(tab$rows) >= 500L) {
        tryCatch(.log_info("gene_meta_worker", field = nm, rows = length(tab$rows),
                           secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)),
                 error = function(e) NULL)
      }
    }
  }
  res
}

# 表 → 预览信封：始终带 total_rows；>500 行时写缓存并发前 500 行 + ref
# （缓存写失败则不裁剪：宁可慢，不可丢数据）
.tcmnp_shrink_table <- function(tab) {
  if (!is.list(tab) || is.null(tab$cols) || is.null(tab$rows)) return(tab)
  t0 <- Sys.time()
  rows <- tab$rows
  n <- length(rows)
  out <- list(cols = tab$cols, rows = rows, total_rows = n)
  meta <- if (!is.null(tab$gene_col) && !is.null(tab$genes)) {
    list(gene_col = tab$gene_col, genes = tab$genes)
  } else {
    tryCatch(.tcmnp_gene_meta(tab), error = function(e) list())
  }
  if (length(meta)) out <- c(out, meta)
  t1 <- Sys.time()
  put_secs <- 0
  if (n > .TCMNP_PREVIEW_N) {
    ref <- .tcmnp_cache_put(tab)
    put_secs <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
    if (!is.null(ref)) {
      out$rows <- rows[seq_len(.TCMNP_PREVIEW_N)]
      out$ref <- ref
    }
  }
  if (n > .TCMNP_PREVIEW_N) {
    tryCatch(.log_info("result_shrink_table", rows = n, cols = length(tab$cols),
                       meta_secs = round(as.numeric(difftime(t1, t0, units = "secs")), 2),
                       put_secs = round(put_secs, 2),
                       total_secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
                       cached = !is.null(out$ref)), error = function(e) NULL)
  }
  out
}

# 富集结果按 source 拆子表（每源一个 ref；大子表同样只带 50 行预览，
# 小子表保留全量 rows 即可直接绘图）。返回 list(source, n, cols, rows, total_rows[, ref])
.tcmnp_source_datasets <- function(full_tab) {
  if (!is.list(full_tab) || is.null(full_tab$cols) || is.null(full_tab$rows)) return(NULL)
  cols <- full_tab$cols
  rows <- full_tab$rows
  si <- match("source", as.character(cols))
  if (is.na(si) || !length(rows)) return(NULL)
  src_col <- as.character(cols)[si]
  keys <- vapply(rows, function(r) {
    v <- if (is.list(r)) r[[src_col]] else NULL
    z <- if (is.null(v) || !length(v)) "" else as.character(v[[1]])[1]
    if (is.na(z) || !nzchar(z)) "other" else z
  }, character(1), USE.NAMES = FALSE)
  out <- list()
  for (s in unique(keys)) {
    sub_rows <- rows[keys == s]
    n <- length(sub_rows)
    sub <- list(cols = cols, rows = sub_rows)
    item <- list(source = s, n = n, cols = cols, rows = sub_rows, total_rows = n)
    if (n > .TCMNP_PREVIEW_N) {
      ref <- .tcmnp_cache_put(sub)
      if (!is.null(ref)) {
        item$ref <- ref
        item$rows <- sub_rows[seq_len(50L)]
      }
    }
    out[[length(out) + 1L]] <- item
  }
  out
}

# .async_handler 成功出口统一调用：把已知表字段裁成预览+ref；富集附加 source_datasets
.tcmnp_shrink_result <- function(type, res) {
  if (!is.list(res) || !isTRUE(res$ok)) return(res)
  orig <- res
  for (nm in c("table", "centrality", "modules", "module_nodes")) {
    if (!is.null(res[[nm]]) && is.list(res[[nm]]) && !is.null(res[[nm]]$rows)) {
      res[[nm]] <- .tcmnp_shrink_table(res[[nm]])
    }
  }
  if (identical(type, "run_enrich")) {
    sd <- tryCatch(.tcmnp_source_datasets(orig$table), error = function(e) NULL)
    if (!is.null(sd) && length(sd)) res$source_datasets <- sd
  }
  res
}

# 把 {data_ref: "ref_xxx"} 解析成完整表；未命中返回 NULL
.tcmnp_resolve_ref <- function(x) {
  if (!is.list(x) || is.null(x$data_ref)) return(x)
  .tcmnp_cache_get(x$data_ref)
}

# 解析绘图 args 中任意 {data_ref} 参数。返回 list(args=, missing=TRUE/FALSE)
.tcmnp_hydrate_args <- function(args) {
  if (is.null(args) || !is.list(args)) return(list(args = args, missing = FALSE))
  for (nm in names(args)) {
    a <- args[[nm]]
    if (is.list(a) && !is.null(a$data_ref)) {
      t <- .tcmnp_cache_get(a$data_ref)
      if (is.null(t)) return(list(args = NULL, missing = TRUE))
      args[[nm]] <- t
    }
  }
  list(args = args, missing = FALSE)
}
