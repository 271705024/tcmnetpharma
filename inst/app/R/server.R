# ============================================================================
# TCMNP GUI 后端消息处理 (server.R)
#
# 遵循 RDesk IPC 契约：app$on_message(type, fn)；fn 返回 list 自动以
# "<type>_result" 回传前端。
#
# ⚠️ 三条硬约束（2026-09-28 依 RDesk 1.0.7 源码核定，逐条都有实测依据）：
#   1. 前端必须用 rdesk.on("<type>_result", handler) 接收 —— rdesk.send() 是同步
#      调用且**不返回 Promise**（4 份 rdesk.js 实现均无 return）。
#   2. **async handler 绝不能抛错**：RDesk 的 on_error 只 `toast()` + 关遮罩，
#      **不发送 `<type>_result`** → 前端永远收不到响应，表现为「转圈到死/超时」。
#      故本文件所有 async 逻辑一律 tryCatch 收敛为 ok=FALSE 的**返回值**。
#   3. 长任务必须 async_progress() 上报，否则 RDesk 原生进度条不显示
#      （`payload.progress == null` → 进度条隐藏）。
#
# 计算逻辑一律定义在**顶层**（worker 会 source R/*.R，天然可见），
# 不放进 init_handlers 闭包 —— 避免闭包环境（含 app 对象）被序列化到 worker。
#
# 首版 MVP 函数（10 个，docs/GUI设计方案-2026-09-22.md §1）：
#   查询类（C，返回 data.frame）：herb_target / molecule_serch / target_serch /
#                                target_herb / tcm_prescription
#   绘图类（A，返回 ggplot）    ：tcm_net / bar_plot / bubble_plot
#   混合类（venn_plot）         ：type=1 -> ggplot；type=2 -> UpSetR 直绘
# ============================================================================

# ---------------------------------------------------------------------------
# 常量
# ---------------------------------------------------------------------------
# 查询白名单。注意：`etcm()` **不是**关键词查询（它整理用户上传的 ETCM 导出
# 数据框），首版 MVP 未开放上传 → 见 run_query_impl 里的显式拒绝分支。
TCMNP_QUERY_FNS <- c("herb_target", "molecule_serch", "target_serch", "target_herb", "disease_target")

# 图 -> 内置示例数据：**由契约表派生，不手写第二份**。
# ⚠️ 2026-10-19 接 G8/PPI/TF 时踩到过：契约表新增 7 个图，这份手写映射忘了同步
#    → 契约认识、白名单不认识 → 前端一点就 "unknown plot fn"。
#    MEMORY 铁律 54：同一事实多地声明必漏。
TCMNP_SAMPLE_MAP <- vapply(
  .TCMNP_PLOT_CONTRACT,
  function(s) if (is.null(s$sample)) NA_character_ else as.character(s$sample),
  character(1)
)

# 从归一化后的 args 取用户实际输入（供「查不到」时给候选）
query_vals <- function(fn, args) {
  switch(fn,
         herb_target    = args$herb,
         molecule_serch = args$molecule,
         target_serch   = args$target,
         target_herb    = args$gene,
         disease_target = args$disease,
         character(0))
}

# 统一的失败返回体（保证键集合恒定，便于前端与契约自测）
fail <- function(fn, error, kind = NULL) {
  list(ok = FALSE, fn = fn, kind = kind, table = NULL, image = NULL,
       hints = character(0), error = as.character(error))
}


# ---------------------------------------------------------------------------
# 拆开「单元素 list 包装」
#
# 背景（2026-10-19 实测缺陷）：RDesk 的 JSON→R 转换会把**顶层数组/字符串**
# 转成 R `list`，而包内大量参数校验用 `match.arg()`，它只接受 character vector
# —— 遇到 list 抛 "'arg' must be NULL or a character vector"，用户看到的是
# "内部错误"，极易误判成卡死（实证：GUI 送 1,115 基因富集，加载完依赖后
# 2.75 秒即失败）。
#
# 本函数只拆「长度 1 且非 data.frame」的 list，其余原样返回：
#   list("Herb_cn_name") -> "Herb_cn_name"        （拆）
#   list(cols=..., rows=...) -> 原样               （不动，长度 2）
# 这样既修掉类型陷阱，又不会改变合法的复合参数。
# ---------------------------------------------------------------------------
.unwrap_scalar_lists <- function(x) {
  if (!is.list(x) || is.data.frame(x)) return(x)
  if (length(x) == 1L && is.null(names(x))) {
    v <- x[[1]]
    if (is.null(v) || is.list(v)) return(v)
    return(v)
  }
  x
}

.normalize_args <- function(args) {
  if (is.null(args) || !is.list(args) || is.data.frame(args)) return(args)
  lapply(args, .unwrap_scalar_lists)
}


# ---------------------------------------------------------------------------
# 统一给返回体补 req_id（2026-10-21 修「取交集卡住」）
#
# 缺陷成因：各 impl 里有 **13 处** `return(fail(...))` 提前返回（参数校验 / 空结果 /
# 缺列 …），每一处都会**跳过后面的 `res$req_id <- payload$req_id`**。
# 返回体缺 req_id 时前端无法按 id 收尾 → 进度条一直挂着 → 用户看到「卡住」，
# 而后端其实 1 秒就返回了（实测日志：intersect_empty 之后再无任何记录）。
#
# 与其在 13 个分支逐个补、以后新增分支还会漏，不如在 handler **出口统一补一次**：
# 任何分支（正常 / 提前 return / tryCatch error）都会被覆盖。
# 幂等：已有 req_id 的不覆盖。
# ---------------------------------------------------------------------------
.with_req_id <- function(res, id) {
  if (is.list(res) && is.null(res$req_id)) res$req_id <- id
  res
}


# ---------------------------------------------------------------------------
# 估算「这张图实际会画多少行」—— 用于自适应画布高度
#
# 背景（2026-10-19 boss 实测）：GO 富集柱状图 y 轴标签互相压住。根因是画布
# 固定 8x6 英寸而标签最多 3 本体 × top 行 = 30 行，换行后仍挤成一团。
# 各类图取数规则不同，必须分开算，否则高度会对不上：
#   · go_barplot / go_dotplot：按 ONTOLOGY 分组各取 top 行 → 总和
#   · pathway_ccplot：整体取 top 行
#   · 其余：按数据行数
# ---------------------------------------------------------------------------
.estimate_plot_rows <- function(df, fn, args) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(10L)
  top <- suppressWarnings(as.integer(unlist(args$top, use.names = FALSE)))
  top <- top[!is.na(top) & top > 0]
  top <- if (length(top)) top[[1]] else 10L

  # go_*：按本体分组各取 top → 3 个本体时最多 3*top 行
  if (grepl("^go_", fn) && "ONTOLOGY" %in% names(df)) {
    g <- split(df, as.character(df$ONTOLOGY))
    return(as.integer(sum(vapply(g, function(d) min(nrow(d), top), integer(1)))))
  }
  # degree_plot：内部按 herb / molecule / target 三类各取 top
  if (identical(fn, "degree_plot")) {
    return(as.integer(min(3L * top, nrow(df))))
  }
  # 其余带 top 的图（bar/bubble/dot/cir/pathway_*）：整体取 top
  if (identical(fn, "pathway_ccplot") || identical(fn, "pathway_cirplot") ||
      identical(fn, "bar_plot") || identical(fn, "bubble_plot") ||
      identical(fn, "dot_plot") || identical(fn, "cir_plot")) {
    return(as.integer(min(nrow(df), top)))
  }
  as.integer(nrow(df))
}


# ---------------------------------------------------------------------------
# 容量裁剪（2026-10-20 重构的核心）
#
# 为什么必须有：同一套参数对不同图意味着完全不同的事 —— 实测 top=10 对
# go_barplot 合适、pathway_ccplot 勉强、pathway_cirplot **直接崩**
# （gap.degree 超 360°，top>=6 即失败），而它在 top=5 时要跑 14 秒。
# 所以每张图在契约里登记 `max_items`，超出时**自动截断并回报 note**，
# 绝不静默丢数据、也不让用户白等一次失败。
#
# 两类图规则不同：
#   · top 型（bar/cir/degree/go_*/pathway_ccplot）：限制 args$top
#     degree_plot 的 top 是「每类 top」，总量 = 3*top，故上限要除以 3
#   · 行型（tf_cirplot）：直接截断数据行（TF 环形图按行 = 一条 TF-靶点对，
#     截断只减少条数，不撕裂结构）
#   · 网络型（tcm_net/ppi_plot/tcm_sankey）：**不做行截断** —— 网络/桑基图的
#     「行」是一条关系边/路径，按行 head() 会把整张网络撕成碎片子图 + 一堆孤立点
#     （2026-10-22 boss 实测 PPI 图残缺即由此而来：2594 条边被砍到前 300 行；
#     sankey 截行会把「药-成分-靶点」路径截成半截）。节点容量交给包函数内部
#     裁剪：tcm_net/ppi_plot 走 tcm_filter_network（按度数保留核心节点），
#     tcm_sankey 走 .sankey_filter_levels（每层 top-N + 完整路径）。
#     ⚠️ 2026-10-23 更正：注释原先写「tcm_net 的 induced_subgraph」—— **不实**，
#       grep 确认 tcm_net.R 里没有 induced_subgraph，tcm_net 当时没有任何容量
#       控制（大数据量「图形爆炸」的直接原因）。已由 P2 统一管线修复。
#     GUI 不重复实现裁剪逻辑（铁律 54 单一事实源）。
# ---------------------------------------------------------------------------
.apply_capacity <- function(fn, spec, df, args) {
  # 网络图豁免：全量数据交给包函数，由包内按节点度数保留核心结构。
  # 这里若仍按 max_items 截断，会抢在包内正确裁剪**之前**把网络撕裂。
  # ⚠️ 2026-10-23 P2：tcm_sankey 也加入豁免 —— 它的 max_items=50 曾是
  #    「按行 head()」的截断点，会把药-成分-靶点路径截成半截、产生孤节点
  #    （与 tcm_net/ppi_plot 被 head 撕裂同源）。现在包内 .sankey_filter_levels
  #    按「每层 top-N + 完整路径」过滤，节点数天然可控，GUI 不应再按行截。
  if (fn %in% c("tcm_net", "ppi_plot", "tcm_sankey")) {
    return(list(df = df, args = args, note = NULL))
  }

  mx <- spec$max_items
  if (is.null(mx) || (length(mx) == 1L && is.na(mx))) {
    return(list(df = df, args = args, note = NULL))
  }
  mx <- as.integer(mx[[1]])

  top_capped <- c("bar_plot", "cir_plot", "degree_plot", "bubble_plot", "dot_plot",
                  "pathway_ccplot", "go_barplot", "go_dotplot")
  if (fn %in% top_capped) {
    tp <- suppressWarnings(as.integer(unlist(args$top, use.names = FALSE)))
    tp <- if (length(tp) && !is.na(tp[[1]])) tp[[1]] else 10L
    eff <- if (identical(fn, "degree_plot")) max(1L, mx %/% 3L) else mx
    if (tp > eff) {
      args$top <- eff
      return(list(df = df, args = args, note = sprintf(
        "\u672c\u56fe\u6700\u591a\u663e\u793a %d \u9879\uff08\u539f\u8bf7\u6c42 %d\uff09\uff0c\u5df2\u81ea\u52a8\u622a\u53d6\u524d %d \u9879\u3002",
        eff, tp, eff)))
    }
    # 未超限也统一成整数类型（前端传的多是 numeric，下游若用 identical 比较会假失败）
    args$top <- tp
    return(list(df = df, args = args, note = NULL))
  }

  if (is.data.frame(df) && nrow(df) > mx) {
    note <- sprintf(
      "\u672c\u56fe\u6700\u591a\u663e\u793a %d \u884c\uff08\u539f %d \u884c\uff09\uff0c\u5df2\u81ea\u52a8\u622a\u53d6\u524d %d \u884c\u3002",
      mx, nrow(df), mx)
    return(list(df = utils::head(df, mx), args = args, note = note))
  }
  list(df = df, args = args, note = NULL)
}


# ---------------------------------------------------------------------------
# style 取值防御（2026-10-22 加风格预设时补）
#
# 为什么必须有：前端「一套控件服务多张图」会把同一个 style 传给所有图，
# 而各函数的合法取值不同（bar_plot 不认 cytoscape、ppi_plot 不认 classic）。
# 直接把非法值交给 match.arg 会抛错 → 用户看到「绘图失败」，而这本可以只是
# 一次「风格不适用」。故：**不在契约白名单里就丢弃并记日志**，图照常按默认
# 风格出（可追溯：日志 style_dropped）。
# 白名单的单一事实源 = 契约的 styles 字段（tests/test-style-presets.R 双向断言）。
# ---------------------------------------------------------------------------
.sanitize_style <- function(fn, args, spec) {
  if (is.null(args$style)) return(args)
  allowed <- spec$styles
  if (is.null(allowed) || !length(allowed)) {
    args$style <- NULL
    .log_info("style_dropped", fn = fn, reason = "fn_takes_no_style")
    return(args)
  }
  want <- as.character(unlist(args$style, use.names = FALSE))
  want <- if (length(want)) want[[1]] else ""
  if (!nzchar(want) || !want %in% allowed) {
    args$style <- NULL
    .log_info("style_dropped", fn = fn, want = want,
              allowed = paste(allowed, collapse = "/"))
    return(args)
  }
  args$style <- want
  args
}


# ---------------------------------------------------------------------------
# palette 取值防御（2026-10-22 加配色体系时补，与 .sanitize_style 同口径）
#
# 语义差别：style 的合法集**逐图不同**，palette 的合法集是**全局一张表**
# （所有接了 palette 的图共用 .TCMNP_PALETTE_CHOICES）。所以：
#   · 图压根没有 palette 形参 -> 丢弃（否则 tcm_net 之类收到未知参数会报错）
#   · 名字不在全局白名单 -> 丢弃并记日志，不把「配色不存在」升级成「绘图失败」
# 与 style 一致：非法值只降级为默认配色，图照常出。
# ---------------------------------------------------------------------------
.sanitize_palette <- function(fn, args, spec) {
  if (is.null(args$palette)) return(args)
  allowed <- spec$palettes
  if (is.null(allowed) || !length(allowed)) {
    args$palette <- NULL
    .log_info("palette_dropped", fn = fn, reason = "fn_takes_no_palette")
    return(args)
  }
  want <- as.character(unlist(args$palette, use.names = FALSE))
  want <- if (length(want)) want[[1]] else ""
  if (!nzchar(want) || !want %in% allowed) {
    args$palette <- NULL
    .log_info("palette_dropped", fn = fn, want = want)
    return(args)
  }
  args$palette <- want
  args
}


# ---------------------------------------------------------------------------
# 画布尺寸：按契约的 canvas 字段
#   auto   -> 高度随行数（0.42*行 + 2.4，实测参数：str_wrap 会把长标签折成
#             2-3 行，0.30 在 MF 面仍会压住）
#   square -> 9x9（环形图 / 网络图，方形才不挤）
# ---------------------------------------------------------------------------
.canvas_for <- function(spec, n_rows) {
  if (identical(spec$canvas, "square")) {
    return(list(width = 9, height = 9))
  }
  h <- max(6, min(24, 0.42 * n_rows + 2.4))
  list(width = 8, height = round(h, 1))
}


# ---------------------------------------------------------------------------
# run_query_impl：查询主逻辑（在 worker 内执行；永不抛错）
# ---------------------------------------------------------------------------
run_query_impl <- function(payload) {
  t0 <- Sys.time()
  fn <- as.character(payload$fn)
  args <- .normalize_args(payload$args)
  .log_info("query_begin", fn = fn, args = args)

  res <- tryCatch({

    # etcm() 不是查询函数 —— 它是对**用户上传的 ETCM 导出数据**做整理，
    # 需要 data.frame 而不是关键词。MVP 未开放上传，故明确拒绝而非静默出错。
    if (identical(fn, "etcm")) {
      .log_warn("query_reject", fn = fn, reason = "needs_uploaded_dataframe")
      fail(fn, "\u201cETCM \u8865\u5145\u201d\u9700\u8981\u4e0a\u4f20 ETCM \u5bfc\u51fa\u7684\u6570\u636e\u6587\u4ef6\uff0c\u5f53\u524d\u7248\u672c\u672a\u5f00\u653e\uff1b\u8bf7\u6539\u7528\u5176\u4f59\u56db\u79cd\u67e5\u8be2\u3002")
    } else if (!fn %in% TCMNP_QUERY_FNS) {
      .log_warn("query_reject", fn = fn, reason = "not_whitelisted")
      fail(fn, paste("unknown query fn:", fn))
    } else {

      async_progress(10, "\u6b63\u5728\u89e3\u6790\u5173\u952e\u8bcd\u2026")

      # 交互层容错（拼音去空格/小写、分子名大小写解析）—— 详见 query-args.R
      nm <- normalize_query_args(fn, args)
      args <- nm$args
      for (w in nm$warn) .log_info("query_normalized", fn = fn, note = w)

      # P0 别名反向映射：用户可能直接搜「界面上看到的规范名」（如 Ginkgolide B），
      # 而库里存的仍是源库写法（Gbgb）→ 先在**输入侧**翻回去。否则 0 结果会被
      # 误判成「替换引入的 bug」。见 adapter.R 的 .tcmnp_alias_reverse()。
      if (identical(fn, "molecule_serch")) {
        mv <- args$molecule
        mapped <- tryCatch(.tcmnp_alias_map_input(mv), error = function(e) mv)
        if (!identical(mapped, as.character(mv))) {
          args$molecule <- mapped
          .log_info("query_alias_reverse", fn = fn,
                    n = sum(mapped != as.character(mv)))
        }
      }

      vals <- query_vals(fn, args)
      if (!length(vals)) {
        .log_warn("query_reject", fn = fn, reason = "empty_keyword")
        fail(fn, "\u5173\u952e\u8bcd\u4e3a\u7a7a\u3002")
      } else {
        async_progress(35, "\u6b63\u5728\u67e5\u8be2\u6570\u636e\u5e93\u2026")
        f <- getExportedValue("tcmnetpharma", fn)
        r <- run_and_capture(f, args, capture_hint = "table")

        # P0 展示层：成分名缩写 -> PubChem 规范名（替换在 adapter.R 的
        # .tcmnp_apply_alias() 内完成，这里只记录与透传）
        if (!is.null(r$alias_replaced) && r$alias_replaced > 0L) {
          .log_info("query_alias_applied", fn = fn,
                    replaced = r$alias_replaced, total = r$alias_total)
        }

        n_rows <- if (!is.null(r$table)) length(r$table$rows) else NA_integer_
        async_progress(85, "\u6b63\u5728\u6574\u7406\u7ed3\u679c\u2026")

        # 「查不到」时给可操作候选（子串包含，大小写不敏感）
        hints <- character(0)
        if (isTRUE(r$ok) && identical(n_rows, 0L)) {
          hint_col <- if (identical(fn, "herb_target")) {
            if (identical(args$type, "Herb_name_pin_yin")) "Herb_name_pin_yin" else "Herb_cn_name"
          } else {
            .suggest_col_for(fn)
          }
          if (!is.null(hint_col)) {
            hints <- tryCatch(.suggest_like(hint_col, vals),
                              error = function(e) {
                                .log_warn("hint_fail", error = conditionMessage(e))
                                character(0)
                              })
          }
        }
        r$fn <- fn
        r$hints <- hints
        r
      }
    }
  }, error = function(e) {
    # 兜底：任何未预期错误都收敛成返回值，绝不抛（抛了前端就收不到响应）
    .log_error("query_unhandled", fn = fn, error = conditionMessage(e))
    fail(fn, paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)))
  })

  # 回传请求号：前端据此丢弃「超时后才回来的迟到响应」
  res$req_id <- payload$req_id
  # 键集恒定：成功体与失败体必须带同一组键（契约自测据此校验），
  # 否则前端要写两套取值分支。别名替换数在两种路径下都要存在。
  if (is.null(res$alias_replaced)) res$alias_replaced <- 0L
  if (is.null(res$alias_total)) res$alias_total <- 0L

  n_rows <- if (!is.null(res$table)) length(res$table$rows) else NA_integer_
  .log_info("query_end", fn = fn, ok = isTRUE(res$ok), rows = n_rows,
            hints = length(res$hints),
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_intersect_impl：药物靶点 ∩ 疾病靶点（网络药理学主线第一步）
#
# 为什么单列一个 handler：它的输入是**双实体**（药 + 病），塞进 run_query
# 的单实体查询模型会把 query 的取值/提示逻辑搞得很难读；而它又是富集的
# 自然上游，所以做成独立页「交集靶点」，结果可一键送去富集。
#
# 依赖：tcmnetpharma::tcm_intersect_target()（2026-10-19 新增），内部即 herb_target
#       ∩ disease_target（SYMBOL 口径），不引入新映射表。
# ---------------------------------------------------------------------------
run_intersect_impl <- function(payload) {
  t0 <- Sys.time()

  # 同样的 JSON 类型归一（详见 run_enrich_impl 的注释）：
  # 顶层数组/字符串可能被转成 list，不能直接当 character 用。
  chr_vec <- function(x) {
    if (is.null(x)) return(character(0))
    y <- trimws(as.character(unlist(x, use.names = FALSE)))
    y[nzchar(y)]
  }
  chr1 <- function(x, default = NULL) {
    y <- chr_vec(x)
    if (length(y)) y[[1]] else default
  }
  num1 <- function(x, default) {
    y <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
    y <- y[!is.na(y)]
    if (length(y)) y[[1]] else default
  }

  herb <- chr_vec(payload$herb)
  disease <- chr1(payload$disease, "")

  if (!length(herb) || !nzchar(disease)) {
    .log_info("intersect_reject", reason = "empty_input",
              n_herb = length(herb), disease = disease)
    return(fail("intersect", "\u8bf7\u540c\u65f6\u586b\u5199\u836f\u6750\u4e0e\u75be\u75c5\u3002",
                kind = "table"))
  }
  .log_info("intersect_begin", herb = paste(herb, collapse = "/"), disease = disease)

  res <- tryCatch({
    async_progress(20, "\u6b63\u5728\u53d6\u836f\u7269\u9776\u70b9\u2026")
    hit <- withCallingHandlers(
      tcm_intersect_target(
        herb, disease,
        type         = chr1(payload$type, "Herb_cn_name"),
        disease_type = chr1(payload$diseaseType, "disease_name"),
        match        = chr1(payload$match, "exact"),
        OB.value     = num1(payload$ob, 30),
        DL.value     = num1(payload$dl, 0.18),
        min_score    = num1(payload$minScore, 0)
      ),
      # 包内用 warning 表达"某侧没查到"；GUI 里要把它变成可读提示，
      # 而不是弹一堆 R warning（RDesk 的 console 用户看不到）
      warning = function(w) {
        .log_warn("intersect_warning", msg = conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    if (is.null(hit) || !nrow(hit)) {
      .log_info("intersect_empty", herb = paste(herb, collapse = "/"), disease = disease)
      # ⚠️ 这里**不能 return()**（2026-10-21 实测 bug）：
      # return() 会直接从 run_intersect_impl 跳出，跳过后面的
      # `res$req_id <- payload$req_id` 与 `intersect_end` 日志 ——
      # 返回体缺 req_id，前端无法按 req_id 收尾，进度条一直挂着，
      # 用户看到的就是「取交集卡住」（实际后端 1 秒就返回了）。
      # 统一出口：失败也走 res$req_id / intersect_end 这段。
      fail("intersect", paste0(
        "\u4e24\u8fb9\u90fd\u67e5\u5230\u4e86\uff0c\u4f46\u6ca1\u6709\u4ea4\u96c6\u9776\u70b9\u3002",
        "\u53ef\u80fd\u539f\u56e0\uff1a\u2460 \u836f\u6750\u540d\u6216\u75be\u75c5\u540d\u4e0d\u5728\u6570\u636e\u96c6\u91cc\uff08\u6ce8\u610f\u5206\u7c7b\u578b\u9009\u9519\uff09\uff1b",
        "\u2461 ADME \u9608\u503c\uff08OB/DL\uff09\u8fc7\u4e25\uff1b\u2462 \u75be\u75c5\u4fa7 min_score \u8fc7\u9ad8\u3002",
        "\u5efa\u8bae\u5148\u628a OB \u8c03\u5230 30\u3001DL \u8c03\u5230 0.18 \u518d\u8bd5\u3002"
      ), kind = "table")
    } else {
      async_progress(85, "\u6b63\u5728\u6574\u7406\u4ea4\u96c6\u7ed3\u679c\u2026")
      # 带上两侧全集供「药物 ∩ 疾病」韦恩图（零额外查询：tcm_intersect_target
      # 内部已算好，用 attribute 带出来）。前端拿到后可直接画韦恩，不必再查一次。
      hs <- attr(hit, "herb_targets")
      ds <- attr(hit, "disease_targets")
      list(ok = TRUE, fn = "intersect", kind = "table",
           table = rdesk_df_to_list(hit), image = NULL, error = NULL,
           venn = if (length(hs) && length(ds)) list(
             herb_label = paste0("\u836f\u7269\u9776\u70b9\uff08", paste(herb, collapse = "/"), "\uff09"),
             disease_label = paste0("\u75be\u75c5\u9776\u70b9\uff08", disease, "\uff09"),
             herb = as.character(hs),
             disease = as.character(ds),
             both = length(intersect(hs, ds))
           ) else NULL)
    }
  }, error = function(e) {
    .log_error("intersect_unhandled", error = conditionMessage(e))
    fail("intersect", paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)),
         kind = "table")
  })

  res$req_id <- payload$req_id
  .log_info("intersect_end", ok = isTRUE(res$ok),
            rows = if (isTRUE(res$ok)) length(res$table$rows) else 0,
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_ppi_impl：把「靶点列表」变成 PPI 边表（STRING v12.0 physical subnetwork）
#
# 为什么必须单独一步：PPI 需要**配对**（node1/node2），而交集/查询结果只是
# 节点列表 —— 这就是 boss 问「交集靶点数据也不行？」的答案：形状不对。
# 这一步做「列表 → 子网」的转换，产物 shape = ppi，可直接喂 ppi_plot。
#
# 数据：inst/extdata/string_ppi_human.parquet，见 docs/data-license-string-2026-10-20.md
# ---------------------------------------------------------------------------
run_ppi_impl <- function(payload) {
  t0 <- Sys.time()
  chr_vec <- function(x) {
    if (is.null(x)) return(character(0))
    y <- trimws(as.character(unlist(x, use.names = FALSE)))
    y[nzchar(y)]
  }
  num1 <- function(x, default) {
    y <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
    y <- y[!is.na(y)]
    if (length(y)) y[[1]] else default
  }

  targets <- chr_vec(payload$targets)
  if (!length(targets)) {
    .log_info("ppi_reject", reason = "empty_targets")
    return(fail("ppi", "\u8bf7\u5148\u63d0\u4f9b\u9776\u70b9\u5217\u8868\u3002", kind = "table"))
  }
  ms <- num1(payload$minScore, 700)
  .log_info("ppi_begin", n_targets = length(targets), min_score = ms)

  res <- tryCatch({
    async_progress(30, "\u6b63\u5728\u68c0\u7d22 PPI \u8fb9\u2026")
    edges <- getExportedValue("tcmnetpharma", "tcm_ppi")(targets, min_score = ms)
    if (is.null(edges) || !nrow(edges)) {
      .log_info("ppi_empty", n_targets = length(targets), min_score = ms)
      return(fail("ppi", paste0(
        "\u8fd9 ", length(targets), " \u4e2a\u9776\u70b9\u4e4b\u95f4\u5728 STRING\uff08score \u2265 ", ms,
        "\uff09\u6ca1\u6709\u4e92\u4f5c\u8fb9\u3002",
        "\u53ef\u80fd\u539f\u56e0\uff1a\u2460 \u9776\u70b9\u540d\u4e0d\u662f HGNC symbol\uff1b",
        "\u2461 \u8fd9\u4e9b\u9776\u70b9\u5728 STRING \u91cc\u672c\u8eab\u4e0d\u5b58\u5728\uff1b",
        "\u2462 \u7f6e\u4fe1\u5ea6\u9608\u503c\u8fc7\u9ad8\u3002\u53ef\u8bd5\u7740\u628a\u9608\u503c\u964d\u5230 400\uff08medium\uff09\u3002"),
        kind = "table"))
    }
    async_progress(85, "\u6b63\u5728\u6574\u7406\u8fb9\u8868\u2026")
    n_node <- length(unique(c(as.character(edges$node1), as.character(edges$node2))))
    list(ok = TRUE, fn = "ppi", kind = "table",
         table = rdesk_df_to_list(edges), image = NULL, error = NULL,
         note = sprintf(
           "STRING v12.0 physical subnetwork\uff08score \u2265 %.0f\uff09\uff1a%d \u4e2a\u9776\u70b9 \u2192 %d \u6761\u8fb9 / %d \u4e2a\u8282\u70b9\u3002",
           ms, length(targets), nrow(edges), n_node))
  }, error = function(e) {
    .log_error("ppi_unhandled", error = conditionMessage(e))
    fail("ppi", paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)), kind = "table")
  })

  res$req_id <- payload$req_id
  .log_info("ppi_end", ok = isTRUE(res$ok),
            rows = if (isTRUE(res$ok)) length(res$table$rows) else 0,
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_enrich_impl：功能富集主逻辑（在 worker 内执行；永不抛错）
#
# 入参 payload：{ genes (字符向量), species, ont (向量), pvalueCutoff,
#                qvalueCutoff, pAdjustMethod, minGSSize, maxGSSize, req_id }
# 调用 tcmnetpharma::tcm_enrich()（GO + Reactome + WikiPathways 离线富集），把返回的
# enrichResult 列表扁平化为一张 data.frame（追加 source 列）回传前端表格展示。
# 富集是重计算（GO ~90s），故走 async + async_progress 上报。
# ---------------------------------------------------------------------------
run_enrich_impl <- function(payload) {
  t0 <- Sys.time()

  # ---- JSON 参数类型归一（⚠️ 2026-10-19 实测缺陷）--------------------------
  # RDesk 的 JSON→R 转换会把**顶层数组/字符串转成 R list**。而包内
  # `match.arg()` 只接受 character vector，遇到 list 就报
  # "'arg' must be NULL or a character vector" —— 用户看到的却是
  # "内部错误"，误以为是"超时/卡死"（日志实证：交集页送 1,115 基因，
  # enrich_begin 之后 **2.75 秒**就失败，那 2.75 秒只是 clusterProfiler/DOSE
  # 的加载时间，根本没进计算）。
  # → 进来先归一到标量/字符向量，绝不让类型差异传到包内。
  chr_vec <- function(x) {
    if (is.null(x)) return(character(0))
    y <- trimws(as.character(unlist(x, use.names = FALSE)))
    y[nzchar(y)]
  }
  chr1 <- function(x, default = NULL) {
    y <- chr_vec(x)
    if (length(y)) y[[1]] else default
  }
  num1 <- function(x, default) {
    y <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
    y <- y[!is.na(y)]
    if (length(y)) y[[1]] else default
  }

  genes <- chr_vec(payload$genes)
  if (!length(genes)) {
    .log_info("enrich_reject", reason = "empty_genes")
    return(fail("enrich", "\u8bf7\u8f93\u5165\u57fa\u56e0\u5217\u8868\u3002", kind = "table"))
  }
  species <- chr1(payload$species, "human")
  ont <- chr_vec(payload$ont)
  if (!length(ont)) ont <- c("GO", "Reactome", "WikiPathways")
  args <- list(
    gene          = genes,
    species       = species,
    ont           = ont,
    pvalueCutoff  = num1(payload$pvalueCutoff, 0.05),
    qvalueCutoff  = num1(payload$qvalueCutoff, 0.05),
    pAdjustMethod = chr1(payload$pAdjustMethod, "BH"),
    minGSSize     = num1(payload$minGSSize, 3),
    maxGSSize     = num1(payload$maxGSSize, 500),
    # 阶段回调 —— tcm_enrich 在 GO / Reactome / WikiPathways 各阶段回报百分比。
    # 为什么必须有：富集耗时几乎全是**固定开销**（实测 8/30/100/200 基因均约 20 s，
    # 主要花在加载 clusterProfiler/DOSE + 基因集），不报阶段时用户只能干等，
    # 既无法判断"还在算"还是"卡死"，也容易直接关窗口。
    progress      = function(pct, msg) async_progress(pct, msg)
  )
  .log_info("enrich_begin", n_genes = length(args$gene), species = species,
            ont = paste(ont, collapse = "/"))

  res <- tryCatch({
    async_progress(8, "\u6b63\u5728\u52a0\u8f7d\u57fa\u56e0\u96c6\u4e0e\u6ce8\u91ca\u2026")
    er <- do.call(getExportedValue("tcmnetpharma", "tcm_enrich"), args)
    df <- flatten_enrich_to_df(er)
    if (!nrow(df)) {
      .log_warn("enrich_empty", n_genes = length(args$gene))
      return(fail("enrich",
                  "\u672a\u627e\u5230\u663e\u8457\u5bcc\u96c6\u901a\u8def\uff08\u8bf7\u653e\u7a00 p \u503c\u95e8\u9650\uff0c\u6216\u68c0\u67e5\u57fa\u56e0\u5217\u8868\u662f\u5426\u4e3a\u89c4\u8303 SYMBOL\uff09\u3002",
                  kind = "table"))
    }
    async_progress(85, "\u6b63\u5728\u6574\u7406\u7ed3\u679c\u2026")
    # 按来源统计行数（go/kegg/reactome/wikipathways 各多少行），前端据此
    # 动态生成「去绘图」按钮组 —— 只列出真正产出了数据的来源，KEGG 失败则
    # 不出 KEGG 按钮（设计 doc §1）。source 列由 flatten_enrich_to_df 保证存在。
    src_tab <- if ("source" %in% names(df)) table(as.character(df$source)) else NULL
    sources <- if (is.null(src_tab)) list() else as.list(as.integer(src_tab))
    kegg_snap <- attr(df, "kegg_snapshot", exact = TRUE)
    list(ok = TRUE, fn = "enrich", kind = "table",
         table = rdesk_df_to_list(df), image = NULL, error = NULL,
         sources = sources,
         kegg_snapshot = if (is.null(kegg_snap)) NULL else as.character(kegg_snap)[[1]])
  }, error = function(e) {
    .log_error("enrich_unhandled", error = conditionMessage(e))
    fail("enrich", paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)),
         kind = "table")
  })

  res$req_id <- payload$req_id
  .log_info("enrich_end", ok = isTRUE(res$ok),
            rows = if (isTRUE(res$ok)) length(res$table$rows) else 0,
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_enrich_plot_impl：富集结果可视化（在 worker 内执行；永不抛错）
#
# 入参 payload：{ plot_fn, result (cols+rows), args (额外绘图参数), req_id }
# 按 .TCMNP_ENRICH_PLOT 注册表：
#   - 把 result 还原成 df，按 sources 过滤（go 图只吃 GO，pathway 图只吃
#     reactome/wikipathways）；
#   - 列契约校验（缺列直接报错，不静默换数据）；
#   - 把 df 喂到对应首参（go.diff / data），run_and_capture 自动判定 ggplot。
# ---------------------------------------------------------------------------
run_enrich_plot_impl <- function(payload) {
  t0 <- Sys.time()
  fn <- as.character(payload$plot_fn)
  spec <- .TCMNP_ENRICH_PLOT[[fn]]
  if (is.null(spec)) {
    .log_warn("enrich_plot_reject", fn = fn, reason = "unknown")
    return(fail(fn, paste("unknown enrich plot fn:", fn), kind = "image"))
  }
  res <- tryCatch({
    async_progress(15, "\u6b63\u5728\u51c6\u5907\u6570\u636e\u2026")
    raw <- payload$result
    df <- if (is.null(raw)) NULL else list_to_df(raw)
    if (is.null(df) || !nrow(df)) {
      return(fail(fn, "\u6ca1\u6709\u5bcc\u96c6\u7ed3\u679c\u53ef\u7528\u4e8e\u7ed8\u56fe\u3002", kind = "image"))
    }
    # 按来源过滤：go 图只吃 GO；pathway 图只吃 reactome / wikipathways
    if ("source" %in% names(df)) {
      keep <- df$source %in% spec$sources
      df <- df[keep, , drop = FALSE]
    }
    if (!nrow(df)) {
      return(fail(fn,
                  paste0("\u5f53\u524d\u5bcc\u96c6\u7ed3\u679c\u4e2d\u6ca1\u6709\u6765\u6e90\u4e3a [",
                         paste(spec$sources, collapse = "/"), "] \u7684\u901a\u8def\u3002"),
                  kind = "image"))
    }
    # 丢列：bind_rows 合并 GO/pathway 结果会引入「整列 NA」（如 GO 独有的
    # ONTOLOGY 在 pathway 行是 NA）。下游 pathway_ccplot 内部 drop_na() 会把
    # 这些 NA 行整批删掉导致 0 行 -> 必须先把全 NA 列剔除。
    all_na_cols <- colSums(is.na(df)) >= nrow(df)
    if (any(all_na_cols)) df <- df[, !all_na_cols, drop = FALSE]
    # 列契约校验
    miss <- setdiff(spec$required, names(df))
    if (length(miss)) {
      return(fail(fn,
                  paste0("\u6570\u636e\u7f3a\u5c11\u5217\uff1a", paste(miss, collapse = "\u3001"),
                         "\u3002\u8bf7\u5148\u8fd0\u884c\u5bf9\u5e94\u6765\u6e90\u7684\u5bcc\u96c6\u3002"),
                  kind = "image"))
    }
    args <- .normalize_args(payload$args) %||% list()
    # 风格取值防御：不在本图契约白名单里的 style 直接丢弃（否则 match.arg 抛错）
    args <- .sanitize_style(fn, args, spec)
    # 配色取值防御：口径同上（全局白名单，不是逐图）
    args <- .sanitize_palette(fn, args, spec)
    # 容量裁剪（富集图同样有容量：pathway_ccplot 超过 10 项就糊成一团；
    # 已下线的 pathway_cirplot 在 top>=6 时直接崩）
    cap <- .apply_capacity(fn, spec, df, args)
    df <- cap$df
    args <- cap$args
    args[[spec$first_arg]] <- df
    async_progress(55, "\u6b63\u5728\u7ed8\u5236\u56fe\u5f62\u2026")
    f <- getExportedValue("tcmnetpharma", fn)
    # 只保留目标函数真正接受的形参（同 run_plot_impl 的口径）：
    # 前端「一套控件服务多张图」会多传 args，do.call 遇到未知形参会直接
    # "unused argument" 硬失败。契约的单一事实源 = 各函数自己的 formals。
    args <- args[intersect(names(args), names(formals(f)))]

    # ---- 画布按行数自适应（2026-10-19 boss 实测：GO 富集柱状图 y 轴标签互相压住）
    # 根因不是没换行（go_barplot 里已有 str_wrap），而是**画布写死 8x6 英寸**：
    # 3 本体 × top 10 = 30 行标签塞进 6 英寸，换不换行都挤。
    # 系数 0.42（不是 0.30）：str_wrap 把长标签折成 2-3 行，一行实际占 2-3 个
    # 文字高度 —— 0.30 在 MF 面仍会压住（出图目视验证过）。
    n_plot <- .estimate_plot_rows(df, fn, args)
    cv <- .canvas_for(spec, n_plot)
    # 行数多时自动缩小字号（12pt 在 8x14 英寸里偏大）；用户显式传值则尊重
    if (grepl("^go_", fn) && is.null(args$text.size)) {
      args$text.size <- if (n_plot > 24) 9L else if (n_plot > 15) 10L else 12L
    }
    # 环形网络图（pathway_ccplot）：节点数 ≈ 通路数 + 去重基因数，
    # 上千基因时外圈标签必然密集 -> 字号要跟着节点数缩。
    # （2026-10-20 boss 实测：中心通路名全挤在一起）
    if (isTRUE(spec$node_text) && is.null(args$text.size)) {
      g <- unlist(strsplit(as.character(df$geneID), "/", fixed = TRUE))
      n_nodes <- length(unique(g[nzchar(g)])) + nrow(df)
      args$text.size <- if (n_nodes > 400) c(1.2, 1.8)
                         else if (n_nodes > 200) c(2, 2.5)
                         else c(3, 4)
      .log_info("enrich_plot_nodes", fn = fn, n_nodes = n_nodes,
                text_size = paste(args$text.size, collapse = "/"))
    }
    .log_info("enrich_plot_canvas", fn = fn, rows = n_plot,
              w = cv$width, h = cv$height, text_size = args$text.size,
              clipped = !is.null(cap$note))

    # 按注册表的抓图方式分发：ggplot 走 run_and_capture，直绘型走 run_plot_captured
    # dpi 统一（2026-10-23）：原先 ggplot 分支吃 run_and_capture 默认 96、
    # grid 分支写死 res=120，与绘图页用户可选 96/150/300 口径不一。
    # 现统一读 payload$dpi（前端复用绘图页的「出图清晰度」设置），缺省 96。
    dpi <- suppressWarnings(as.integer(unlist(payload$dpi, use.names = FALSE)))
    dpi <- if (length(dpi) && !is.na(dpi[[1]]) && dpi[[1]] >= 72 && dpi[[1]] <= 600) {
      dpi[[1]]
    } else {
      96L
    }
    out <- if (identical(spec$capture, "grid")) {
      run_plot_captured(f, args, width = cv$width, height = cv$height, res = dpi)
    } else {
      run_and_capture(f, args, capture_hint = "auto",
                      width = cv$width, height = cv$height, dpi = dpi)
    }
    out$note <- cap$note
    out
  }, error = function(e) {
    .log_error("enrich_plot_unhandled", fn = fn, error = conditionMessage(e))
    fail(fn, paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)), kind = "image")
  })

  res$fn <- fn
  res$req_id <- payload$req_id
  .log_info("enrich_plot_end", fn = fn, ok = isTRUE(res$ok),
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_topology_impl：拓扑模块识别主逻辑（worker 内；永不抛错）
#
# 入参 payload：{ network (cols+rows | NULL), source ("sample"|"query"),
#                algorithm, rem.dis.inter, top_n, class, req_id }
# 调用 tcmnetpharma::tcm_centrality()（degree/betweenness/closeness）+ tcmnetpharma::tcm_modules()
# （社区发现 + MCODE 风格 k-core/密度评分），返回 centrality / modules /
# module_nodes 三张表（节点名经别名层规范化展示）。
# ---------------------------------------------------------------------------
run_topology_impl <- function(payload) {
  t0 <- Sys.time()
  .log_info("topo_begin", algorithm = payload$algorithm %||% "louvain")

  res <- tryCatch({
    if (!is.null(payload$network) && is.list(payload$network) && !is.null(payload$network$data_ref)) {
      net_full <- .tcmnp_cache_get(payload$network$data_ref)
      if (is.null(net_full)) {
        return(fail("topology",
                    "结果缓存已过期，请重新运行查询或分析。",
                    kind = "table"))
      }
      payload$network <- net_full
    }
    # 网络数据：优先用前端传来的查询结果；否则按 source=sample 加载内置 network_data
    nd <- if (!is.null(payload$network) && !is.null(payload$network$rows) &&
             length(payload$network$rows)) {
      list_to_df(payload$network)
    } else NULL
    if (is.null(nd) && identical(payload$source, "sample")) {
      nd <- tryCatch(getExportedValue("tcmnetpharma", "network_data"), error = function(e) NULL)
    }
    if (is.null(nd) || !nrow(nd)) {
      return(fail("topology",
                  "\u7f3a\u5c11\u7f51\u7edc\u6570\u636e\uff08\u8bf7\u5148\u67e5\u8be2\u6216\u7528\u5185\u7f6e\u793a\u4f8b\uff09\u3002",
                  kind = "table"))
    }
    need <- c("herb", "molecule", "target")
    if (!all(need %in% names(nd))) {
      return(fail("topology",
        paste0("\u7f51\u7edc\u6570\u636e\u7f3a\u5c11\u5217\uff1a",
               paste(setdiff(need, names(nd)), collapse = "\u3001"),
               "\uff08\u9700 herb/molecule/target\uff09\u3002"),
        kind = "table"))
    }

    async_progress(15, "\u6b63\u5728\u8ba1\u7b97\u4e2d\u5fc3\u6027\u2026")
    algorithm <- payload$algorithm %||% "louvain"
    rem <- isTRUE(payload$rem.dis.inter)
    top_n <- payload$top_n
    if (!is.null(top_n) && (!is.numeric(top_n) || top_n <= 0)) top_n <- NULL

    cen <- do.call(getExportedValue("tcmnetpharma", "tcm_centrality"),
                   list(network.data = nd, class = payload$class %||% NULL,
                        rem.dis.inter = rem, top_n = top_n))
    # P0 别名：节点名中的成分缩写/外部库编号 -> PubChem 规范名（仅展示层）
    cen_a <- .tcmnp_apply_alias(cen, "node")

    async_progress(55, "\u6b63\u5728\u8bc6\u522b\u6a21\u5757\u2026")
    mod <- do.call(getExportedValue("tcmnetpharma", "tcm_modules"),
                   list(network.data = nd, algorithm = algorithm, rem.dis.inter = rem))
    nodes_a <- .tcmnp_apply_alias(mod$nodes, "node")
    mods_a  <- .tcmnp_apply_alias(mod$modules, "hub")

    async_progress(85, "\u6b63\u5728\u6574\u7406\u7ed3\u679c\u2026")
    list(ok = TRUE, fn = "topology", kind = "multi",
         centrality   = rdesk_df_to_list(cen_a$df),
         modules      = rdesk_df_to_list(mods_a$df),
         module_nodes = rdesk_df_to_list(nodes_a$df),
         error = NULL)
  }, error = function(e) {
    .log_error("topo_unhandled", error = conditionMessage(e))
    fail("topology", paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)),
         kind = "table")
  })

  res$req_id <- payload$req_id
  .log_info("topo_end", ok = isTRUE(res$ok),
            cen = if (isTRUE(res$ok)) length(res$centrality$rows) else 0,
            mod = if (isTRUE(res$ok)) length(res$modules$rows) else 0,
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_topology_plot_impl：拓扑可视化（worker 内；永不抛错）
#
# 入参 payload：{ plot_fn, result (modules 表), network (cols+rows|NULL),
#                source, args (algorithm 等), req_id }
# 按 .TCMNP_TOPOLOGY_PLOT 注册表取首参对应的 df：
#   module_barplot -> result（模块汇总表）；module_netplot -> network.data
#   （network 为空且 source=sample 时加载内置 network_data）
# 列契约校验通过后 run_and_capture 出图。
# ---------------------------------------------------------------------------
run_topology_plot_impl <- function(payload) {
  t0 <- Sys.time()
  fn <- as.character(payload$plot_fn)
  spec <- .TCMNP_TOPOLOGY_PLOT[[fn]]
  if (is.null(spec)) {
    .log_warn("topo_plot_reject", fn = fn, reason = "unknown")
    return(fail(fn, paste("unknown topology plot fn:", fn), kind = "image"))
  }
  res <- tryCatch({
    if (!is.null(payload$result) && is.list(payload$result) && !is.null(payload$result$data_ref)) {
      rt <- .tcmnp_cache_get(payload$result$data_ref)
      if (is.null(rt)) {
        return(fail(fn, "\u7ed3\u679c\u7f13\u5b58\u5df2\u8fc7\u671f\uff0c\u8bf7\u91cd\u65b0\u8fd0\u884c\u5206\u6790\u3002", kind = "image"))
      }
      payload$result <- rt
    }
    if (!is.null(payload$network) && is.list(payload$network) && !is.null(payload$network$data_ref)) {
      nt <- .tcmnp_cache_get(payload$network$data_ref)
      if (is.null(nt)) {
        return(fail(fn, "\u7ed3\u679c\u7f13\u5b58\u5df2\u8fc7\u671f\uff0c\u8bf7\u91cd\u65b0\u8fd0\u884c\u67e5\u8be2\u6216\u5206\u6790\u3002", kind = "image"))
      }
      payload$network <- nt
    }
    async_progress(15, "\u6b63\u5728\u51c6\u5907\u6570\u636e\u2026")
    if (identical(spec$first_arg, "modules")) {
      df <- list_to_df(payload$result)
    } else {
      df <- if (!is.null(payload$network) && !is.null(payload$network$rows) &&
               length(payload$network$rows)) {
        list_to_df(payload$network)
      } else NULL
      if (is.null(df) && identical(payload$source, "sample")) {
        df <- tryCatch(getExportedValue("tcmnetpharma", "network_data"), error = function(e) NULL)
      }
    }
    if (is.null(df) || !nrow(df)) {
      return(fail(fn, "\u6ca1\u6709\u53ef\u7528\u7684\u62d3\u6251\u6570\u636e\u3002", kind = "image"))
    }
    # 丢列：tcm_modules 返回的节点表可能含全 NA 的 pass_kcore 等列，绘图前剔除
    all_na_cols <- colSums(is.na(df)) >= nrow(df)
    if (any(all_na_cols)) df <- df[, !all_na_cols, drop = FALSE]
    miss <- setdiff(spec$required, names(df))
    if (length(miss)) {
      return(fail(fn,
                  paste0("\u6570\u636e\u7f3a\u5c11\u5217\uff1a", paste(miss, collapse = "\u3001"), "\u3002"),
                  kind = "image"))
    }
    args <- .normalize_args(payload$args) %||% list()
    # 网络图节点容量（2026-10-23 P2）：不再在 GUI 侧用 .cap_network_nodes 裁，
    # 改由包层 module_netplot 内部走统一管线 tcm_filter_network（与 ppi_plot/
    # tcm_net 同源，铁律 54 单一事实源）。max_nodes/min_degree/keep 从 args 透传，
    # 前端画前预检会先把裁剪报告算好展示给用户。
    args[[spec$first_arg]] <- df
    f <- getExportedValue("tcmnetpharma", fn)
    # 只保留目标函数真正接受的形参：前端「一套控件服务两张图」会多传 args
    # （如给 module_barplot 也传 algorithm），不过滤会报 "unused argument" 硬失败。
    # 契约的单一事实源 = 各函数自己的 formals，不在前端重复声明。
    args <- args[intersect(names(args), names(formals(f)))]
    async_progress(55, "\u6b63\u5728\u7ed8\u5236\u56fe\u5f62\u2026")
    if (identical(spec$capture, "grid")) {
      run_plot_captured(f, args, width = 8, height = 8, res = 120)
    } else {
      run_and_capture(f, args, capture_hint = "auto")
    }
  }, error = function(e) {
    .log_error("topo_plot_unhandled", fn = fn, error = conditionMessage(e))
    fail(fn, paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)), kind = "image")
  })

  res$fn <- fn
  res$req_id <- payload$req_id
  .log_info("topo_plot_end", fn = fn, ok = isTRUE(res$ok),
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_plot_impl：绘图主逻辑（在 worker 内执行；永不抛错）
#
# 数据来源（payload$source）：
#   "sample"  -> 包内内置示例数据集（**默认**，契约必然满足）
#   "query"   -> 前端最近一次查询结果（须通过列契约校验）
# 契约不符时**不静默换数据**，而是明确告知缺哪些列 —— 见 adapter.R 的
# check_plot_contract()。
# ---------------------------------------------------------------------------
run_plot_impl <- function(payload) {
  t0 <- Sys.time()
  fn <- as.character(payload$fn)
  args <- .normalize_args(payload$args)
  hy <- .tcmnp_hydrate_args(args)
  if (isTRUE(hy$missing)) {
    return(fail(fn, "结果缓存已过期，请重新运行查询或分析。", kind = "image"))
  }
  args <- hy$args
  source_kind <- if (is.null(payload$source)) {
    if (isTRUE(payload$use_sample)) "sample" else "query"
  } else as.character(payload$source)
  .log_info("plot_begin", fn = fn, source = source_kind)

  res <- tryCatch({
    if (!fn %in% names(TCMNP_SAMPLE_MAP)) {
      .log_warn("plot_reject", fn = fn, reason = "unknown_plot_fn")
      fail(fn, paste("unknown plot fn:", fn), kind = "image")
    } else {
      spec <- .TCMNP_PLOT_CONTRACT[[fn]]
      # 数据参数名以契约为准：tcm_sankey 的首参是 data_sankey（不是 data），
      # 写死 args$data 会让它报「缺参数」且错误信息不指向根因。
      arg_nm <- if (is.null(spec$arg)) "data" else as.character(spec$arg)
      async_progress(15, "\u6b63\u5728\u51c6\u5907\u6570\u636e\u2026")

      df <- NULL
      bad_msg <- NULL
      if (identical(source_kind, "sample")) {
        df <- get_sample_df(fn)
        if (is.null(df)) {
          bad_msg <- if (.tcmnp_sample_is_live(fn)) {
            .tcmnp_sample_note(fn)
          } else {
            paste("no sample for", fn)
          }
        }
      } else {
        raw <- args[[arg_nm]]
        df <- list_to_df(raw, cols = payload$cols)
        ck <- check_plot_contract(fn, df)
        if (!isTRUE(ck$ok)) {
          miss <- if (length(ck$missing)) paste(ck$missing, collapse = "\u3001") else "\u2014"
          .log_warn("plot_contract_fail", fn = fn, missing = miss,
                    ncol = ck$ncol, source = source_kind)
          bad_msg <- paste0(
            "\u6570\u636e\u4e0d\u7b26\u5408\u672c\u56fe\u9700\u8981\u7684\u5217\u7ed3\u6784\u3002",
            "\u672c\u56fe\u9700\u8981\uff1a", ck$hint, "\u3002",
            if (length(ck$missing)) paste0("\u7f3a\u5c11\u5217\uff1a", miss, "\u3002") else "",
            "\u5f53\u524d\u6570\u636e\u5217\uff1a",
            if (is.null(df) || !ncol(df)) "\u65e0" else paste(names(df), collapse = "\u3001"),
            "\u3002\u8bf7\u628a\u201c\u6570\u636e\u6765\u6e90\u201d\u6539\u4e3a\u201c\u5185\u7f6e\u793a\u4f8b\u6570\u636e\u201d\uff0c\u6216\u5148\u505a\u76f8\u5e94\u7684\u5bcc\u96c6\u5206\u6790\u3002"
          )
        }
      }

      if (!is.null(bad_msg)) {
        fail(fn, bad_msg, kind = "image")
      } else {
        # 风格取值防御（同 run_enrich_plot_impl）：非法 style 丢弃而非崩图
        args <- .sanitize_style(fn, args, spec)
        # 配色取值防御（口径同 style）
        args <- .sanitize_palette(fn, args, spec)
        # 容量裁剪：超出本图容量就截断并回报（不静默丢数据，也不让用户白等一次失败）
        cap <- .apply_capacity(fn, spec, df, args)
        df <- cap$df
        args <- cap$args
        args[[arg_nm]] <- df

        # 桑基语义三列投影（2026-10-24）：前端按语义优先级选出 herb/molecule/
        # target 三列，这里把 df 投影到这三列再喂给包函数。根因：旧实现
        # make_long(colnames(data_sankey)) 把**所有列**当层级，MOL 编号等中间列
        # 频率=1 使分层过滤失效、节点爆炸。投影只发生在 GUI 侧，包函数语义不变。
        if (identical(fn, "tcm_sankey") && !is.null(args$sankey_cols) &&
            is.data.frame(df) && ncol(df) > 0L) {
          want <- as.character(unlist(args$sankey_cols, use.names = FALSE))
          want <- want[nzchar(want)]
          keep <- intersect(want, names(df))
          if (length(keep) >= 3L) {
            args[[arg_nm]] <- df[, keep, drop = FALSE]
          }
          args$sankey_cols <- NULL   # 非包函数形参，消费后移除
        }

        async_progress(55, "\u6b63\u5728\u7ed8\u5236\u56fe\u5f62\u2026")
        f <- getExportedValue("tcmnetpharma", fn)
        # 只保留目标函数真正接受的形参：前端「一套控件服务多张图」会多传 args
        # （如给 ppi_plot 传 style、给别的图也带上 style），不过滤会报
        # "unused argument" 硬失败。契约的单一事实源 = 各函数自己的 formals。
        args <- args[intersect(names(args), names(formals(f)))]

        # 抓图方式按契约的 capture 字段分发（取值来自实测，不是猜）：
        #   ggplot  -> run_and_capture
        #   grid    -> run_plot_captured（base 直绘型，函数返回 NULL）
        #   mixed   -> venn_plot 专属：type=1 返回 ggplot，type=2 直绘 UpSetR
        # 出图清晰度（2026-10-21 boss 要求「另提供高分辨率出图选项」）
        # 96=屏幕 / 150=文档 / 300=期刊投稿；不是函数参数，是抓图参数。
        dpi <- suppressWarnings(as.integer(unlist(payload$dpi, use.names = FALSE)))
        dpi <- if (length(dpi) && !is.na(dpi[[1]]) && dpi[[1]] >= 72 && dpi[[1]] <= 600) dpi[[1]] else 96L

        n_plot <- .estimate_plot_rows(df, fn, args)
        cv <- .canvas_for(spec, n_plot)
        # 网络图标签密度：只给「度数最高的前 N 个」节点加标签。
        # 为什么用**固定数量**而不是分位数或绝对阈值：
        #   · 绝对阈值（3/10/15）—— 示例网络 72 节点平均度 2.8 会"全标"，
        #     793 节点的 PPI 子网平均度 6.5 只标出 1 个（2026-10-20 实测）；
        #   · 分位数（top 2%）—— 793 节点时只有 2 个节点达到阈值，仍然太少。
        # 固定标前 12 个，无论网络大小信息量都稳定。
        if (fn %in% c("tcm_net", "ppi_plot") && is.null(args$label.degree)) {
          cols_n <- seq_len(min(3L, ncol(df)))
          nd <- unlist(lapply(cols_n, function(i) as.character(df[[i]])), use.names = FALSE)
          nd <- nd[!is.na(nd) & nzchar(nd)]
          tb <- table(nd)
          n_lab <- min(12L, length(tb))
          ord <- sort(as.integer(tb), decreasing = TRUE)
          thr <- if (n_lab > 0L) max(2L, ord[[n_lab]]) else 3L
          args$label.degree <- thr
          .log_info("plot_label_degree", fn = fn, nodes = length(tb),
                    max_deg = if (length(tb)) as.integer(max(tb)) else 0L,
                    label_degree = thr, n_labelled_approx = sum(as.integer(tb) >= thr))
        }
        .log_info("plot_canvas", fn = fn, rows = n_plot,
                  w = cv$width, h = cv$height, clipped = !is.null(cap$note))

        out <- if (identical(spec$capture, "mixed")) {
          tp <- args$type
          if (is.null(tp) || as.integer(tp) == 1L) {
            run_and_capture(f, args, capture_hint = "ggplot",
                            width = cv$width, height = cv$height, dpi = dpi)
          } else {
            run_plot_captured(f, args, width = 9, height = 7, res = dpi)
          }
        } else if (identical(spec$capture, "grid")) {
          run_plot_captured(f, args, width = cv$width, height = cv$height, res = dpi)
        } else {
          run_and_capture(f, args, capture_hint = "auto",
                          width = cv$width, height = cv$height, dpi = dpi)
        }
        out$note <- cap$note
        out
      }
    }
  }, error = function(e) {
    .log_error("plot_unhandled", fn = fn, error = conditionMessage(e))
    fail(fn, paste0("\u5185\u90e8\u9519\u8bef\uff1a", conditionMessage(e)), kind = "image")
  })

  res$fn <- fn
  res$req_id <- payload$req_id
  .log_info("plot_end", fn = fn, ok = isTRUE(res$ok), kind = res$kind,
            has_image = !is.null(res$image),
            secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2),
            error = res$error)
  res
}


# ---------------------------------------------------------------------------
# run_network_precheck_impl：网络类图画前预检（P2.4，2026-10-23）
#
# 为什么需要：大数据量网络图会「爆炸」或「只有点没有线」。与其等整张图画完
# 才发现糊成一团，不如**点出图时先只跑筛选**，把裁剪报告回给前端——
# 前端据此显示「将画 X 节点 / Y 边（原始 A / B）」，超过阈值（默认 300）时
# 要求用户二次确认才真正渲染。
#
# 口径与 tcm_net / ppi_plot 内部**完全一致**：链路构造方式、tcm_filter_network
# 参数逐字对齐（铁律 55：报告数字必须与最终图一致，不能各自算一套）。
#   tcm_net   -> links = (herb→molecule) ∪ (molecule→target) 去重
#   ppi_plot  -> links = (node1→node2) 去重
#   tcm_sankey -> 分层过滤（每层 top-N），节点数 = 过滤后路径端点数
#
# @param payload { fn, source, cols, args }（与 run_plot 同源）
# @return list(ok, report, needs_confirm, fn, req_id)
# ---------------------------------------------------------------------------
run_network_precheck_impl <- function(payload) {
  fn <- as.character(payload$fn)
  args <- .normalize_args(payload$args) %||% list()
  hy <- .tcmnp_hydrate_args(args)
  if (isTRUE(hy$missing)) {
    return(list(ok = FALSE, report = NULL, needs_confirm = FALSE,
                error = "结果缓存已过期，请重新运行查询或分析。",
                fn = fn))
  }
  args <- hy$args
  source_kind <- if (is.null(payload$source)) {
    if (isTRUE(payload$use_sample)) "sample" else "query"
  } else as.character(payload$source)

  res <- tryCatch({
    # 取数：与 run_plot_impl 同口径（sample 走内置示例，query 走 list_to_df）
    if (identical(source_kind, "sample")) {
      df <- get_sample_df(fn)
    } else {
      raw <- args[["data"]]
      if (is.null(raw)) raw <- args[["network.data"]]
      if (is.null(raw)) raw <- args[["data_sankey"]]
      df <- list_to_df(raw, cols = payload$cols)
    }
    if (is.null(df) || !nrow(df)) {
      return(list(ok = FALSE, report = NULL, needs_confirm = FALSE,
                  error = "\u6ca1\u6709\u53ef\u7528\u7684\u7f51\u7edc\u6570\u636e\u3002", fn = fn))
    }

    if (identical(fn, "tcm_sankey")) {
      # 桑基语义三列投影（与 run_plot_impl 同口径，2026-10-24）：预检报告必须
      # 与最终图一致（铁律 55），故这里也要先把 df 投影到 herb/molecule/target。
      if (!is.null(args$sankey_cols) && ncol(df) > 0L) {
        want <- as.character(unlist(args$sankey_cols, use.names = FALSE))
        want <- want[nzchar(want)]
        keep <- intersect(want, names(df))
        if (length(keep) >= 3L) df <- df[, keep, drop = FALSE]
      }
      # 桑基图：分层 top-N。节点数 = 过滤后路径的端点数（列名是层）。
      mpl <- suppressWarnings(as.numeric(args[["max_per_level"]] %||% 10)[[1]])
      if (is.na(mpl) || mpl <= 0) mpl <- Inf
      rows0 <- nrow(df)
      nodes0 <- length(unique(unlist(lapply(seq_len(ncol(df)),
        function(j) as.character(df[[j]])), use.names = FALSE)))
      kept <- if (is.finite(mpl)) {
        .sankey_precheck_rows(df, as.integer(mpl))
      } else {
        seq_len(nrow(df))
      }
      nodes_kept <- if (length(kept)) {
        sub <- df[kept, , drop = FALSE]
        length(unique(unlist(lapply(seq_len(ncol(sub)),
          function(j) as.character(sub[[j]])), use.names = FALSE)))
      } else 0L
      # max_nodes 硬闸口径（与包层 tcm_sankey 一致）：过滤后端点仍超限则收紧
      mn <- suppressWarnings(as.numeric(args[["max_nodes"]] %||% 60)[[1]])
      if (is.na(mn) || !is.finite(mn)) mn <- Inf
      rule <- sprintf("sankey max_per_level(%d)", as.integer(mpl))
      if (is.finite(mn) && nodes_kept > mn) {
        rule <- sprintf("sankey max_nodes(%d)\uff08\u81ea\u52a8\u6536\u7d27\u6bcf\u5c42\u6761\u76ee\u6570\uff09", as.integer(mn))
        # 逐层收紧直到达标（仅用于报告估算；最终图由包层 .sankey 硬闸保证）
        est_mpl <- as.integer(mpl)
        while (nodes_kept > mn && est_mpl > 1L) {
          est_mpl <- max(1L, floor(est_mpl / 2L))
          k2 <- .sankey_precheck_rows(df, est_mpl, strict = TRUE)
          if (length(k2)) {
            s2 <- df[k2, , drop = FALSE]
            nodes_kept <- length(unique(unlist(lapply(seq_len(ncol(s2)),
              function(j) as.character(s2[[j]])), use.names = FALSE)))
            kept <- k2
          } else { nodes_kept <- 0L; kept <- integer(0) }
        }
      }
      report <- list(
        n_nodes_orig = as.integer(nodes0), n_edges_orig = as.integer(rows0),
        n_nodes_kept = as.integer(nodes_kept), n_edges_kept = as.integer(length(kept)),
        n_nodes_dropped = as.integer(nodes0 - nodes_kept),
        n_edges_dropped = as.integer(rows0 - length(kept)),
        rule = rule,
        truncated = length(kept) < rows0
      )
      return(list(ok = TRUE, report = report, needs_confirm = nodes_kept > 300L, fn = fn))
    }

    # tcm_net / ppi_plot：构造 links（与绘图函数内部逐字一致）
    if (identical(fn, "tcm_net")) {
      need <- c("herb", "molecule", "target")
      if (!all(need %in% names(df))) {
        return(list(ok = FALSE, report = NULL, needs_confirm = FALSE,
                    error = paste0("\u6570\u636e\u7f3a\u5217\uff1a",
                                   paste(setdiff(need, names(df)), collapse = "\u3001")), fn = fn))
      }
      links <- rbind(
        data.frame(from = as.character(df$herb), to = as.character(df$molecule),
                   stringsAsFactors = FALSE),
        data.frame(from = as.character(df$molecule), to = as.character(df$target),
                   stringsAsFactors = FALSE)
      )
      links <- links[!duplicated(links), , drop = FALSE]
    } else { # ppi_plot
      need <- c("node1", "node2")
      if (!all(need %in% names(df))) {
        return(list(ok = FALSE, report = NULL, needs_confirm = FALSE,
                    error = paste0("\u6570\u636e\u7f3a\u5217\uff1a",
                                   paste(setdiff(need, names(df)), collapse = "\u3001")), fn = fn))
      }
      links <- data.frame(from = as.character(df$node1), to = as.character(df$node2),
                          stringsAsFactors = FALSE)
      links <- links[!duplicated(links), , drop = FALSE]
    }

    max_nodes <- suppressWarnings(as.numeric(args[["max_nodes"]] %||% 150)[[1]])
    if (is.na(max_nodes)) max_nodes <- 150
    min_degree <- suppressWarnings(as.numeric(args[["min_degree"]] %||% 1)[[1]])
    if (is.na(min_degree)) min_degree <- 1
    keep <- as.character(args[["keep"]] %||% "top_degree")[[1]]
    if (!keep %in% c("top_degree", "ego")) keep <- "top_degree"

    flt <- tcmnetpharma::tcm_filter_network(links, max_nodes = max_nodes,
                                            min_degree = min_degree, keep = keep)
    report <- flt$report
    list(ok = TRUE, report = report,
         needs_confirm = as.integer(report$n_nodes_kept) > 300L, fn = fn)
  }, error = function(e) {
    .log_error("net_precheck_unhandled", fn = fn, error = conditionMessage(e))
    list(ok = FALSE, report = NULL, needs_confirm = FALSE,
         error = paste0("\u9884\u68c0\u5931\u8d25\uff1a", conditionMessage(e)), fn = fn)
  })

  res$req_id <- payload$req_id
  .log_info("net_precheck_end", fn = fn, ok = isTRUE(res$ok),
            n_nodes_kept = if (isTRUE(res$ok)) res$report$n_nodes_kept else NA_integer_,
            needs_confirm = isTRUE(res$needs_confirm))
  res
}

# 桑基图分层过滤的**行选择**（与包内 .sankey_filter_levels 同口径，但只返回
# 保留行下标，供预检算节点数，不复制整份过滤逻辑的副作用）。
# ---------------------------------------------------------------------------
# 桑基预检的行筛选（返回保留行号）
#
# 必须与包层 .sankey_filter_levels **同口径**，否则预检报告与最终图对不上
# （铁律 55：报告数字必须与产物一致）。包层两处用法不同：
#   · 首轮 max_per_level 过滤 = 宽松（并列第 N 名全保留）
#   · max_nodes 收紧循环     = strict（按位置硬截前 N 个）
# 故本函数也带 strict 开关，调用方按所处阶段传对应值。
#
# ⚠️ 2026-10-24 修正：原实现固定用 `head(tb, top_n)`（= strict），而包层首轮
#   是宽松 —— 遇到「某层全部并列」的数据，预检报的节点数会比实际图**少**，
#   用户看到的裁剪报告不可信。现按阶段对齐。
# ---------------------------------------------------------------------------
.sankey_precheck_rows <- function(df, top_n, strict = FALSE) {
  keep <- rep(TRUE, nrow(df))
  for (j in seq_len(ncol(df))) {
    v <- as.character(df[[j]])
    v[is.na(v)] <- ""
    tb <- sort(table(v[v != ""]), decreasing = TRUE)
    if (length(tb) > top_n) {
      top_vals <- if (isTRUE(strict)) {
        names(utils::head(tb, top_n))
      } else {
        cutoff <- as.integer(tb[[top_n]])
        names(tb)[as.integer(tb) >= cutoff]
      }
      keep <- keep & (v %in% top_vals)
    }
  }
  which(keep)
}



#    payload$rows 是「每行一个 named list」，as.data.frame 会把它当成
#    「每列一个元素」→ 得到 **1 行 × N 列** 的横版表。
#    现改为 list_to_df()（逐列收集，保留类型），并以 **UTF-8 BOM** 写出，
#    使 Excel 双击即可正确显示中文（无 BOM 时会乱码）。
# ---------------------------------------------------------------------------
write_rows_csv <- function(path, cols, rows) {
  df <- list_to_df(list(cols = cols, rows = rows), cols = cols)
  if (is.null(df)) df <- data.frame()
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  # 显式 UTF-8 BOM：Excel(Windows) 靠它识别编码
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  if (nrow(df) > 0) {
    utils::write.csv(df, con, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  } else {
    # 0 行也要给出表头，避免用户拿到空文件以为失败
    utils::write.csv(df, con, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  }
  list(nrow = nrow(df), ncol = ncol(df))
}


# ---------------------------------------------------------------------------
# .loaded_pkgs / .async_handler：自建 async 注册（2026-12-18，替代 RDesk async()）
#
# 为什么不用 RDesk 的 async()（RDesk 1.0.7）：
#   async() 的 on_error 只做 `loading_done()` + `toast()`，**从不发 `<type>_result`**
#   （RDesk 源码实证，见 docs/fix-plan-callr-async-error-2026-12-18.md）。
#   于是「worker bootstrap 阶段就失败」（library(.pkgs) / source(app/R/*.R) /
#   args 反序列化）的任务会让前端 pending 永不消解 → 干等 60s 看门狗超时，
#   且真实错误消息只进 toast、**不进任何日志**（2026-12-18 exe 真机复现：
#   RDesk app.log 有 `__loading__` + `__toast__`、无 `run_query_result`）。
#
# 本函数保证：
#   1. on_done **和 on_error** 都发 `<type>_result`（带 req_id）→ 前端不再挂死；
#   2. on_error 把 conditionMessage + **worker stderr** 写进项目日志 → 错误不再丢；
#   3. 父进程侧 r_bg 抛错也兜住（原先被路由 tryCatch 静默吞掉）。
#
# 2026-12-19 根治（方案 A）：callr 分支**不再经 `rdesk_async()`**，改为
#   `callr::r_bg(supervise = FALSE)` 直调，理由两条（见 exe-B-acceptance §6）：
#   a) RDesk 1.0.7 的 rdesk_async callr 分支硬编码 `supervise = TRUE`，而本机
#      processx supervisor 起不来（app.R:56-60 早已记录）→ worker 偶发
#      "could not start R, exited with non-zero status"；supervise=FALSE 稳定。
#   b) RDesk 的 rdesk_poll_jobs 用 `as.character(get_result() 的 error)` 把
#      worker stderr 丢掉，且 job 在 on_error 前就被 rm —— 项目侧拿不到真实错误。
#   直调后 job 对象在自己手里，on_error 通过闭包捕获 job 即可 `read_error()` 拿
#   完整 stderr 落盘。job entry 仍塞回 RDesk 私有环境 `.rdesk_jobs`（借壳 poll +
#   取消：rdesk_cancel_job 用 exists(job_id) 找到 entry 再 job$kill()，结构兼容）。
#   mirai 分支仍走 rdesk_async（mirai 无此问题，别动）。
#
# task 模板照抄 async()（先 library(.pkgs) → source(app/R/*.R) → .fn(.payload)），
# 保持 worker 行为与既有 mirai 路径一致；进度仍走 async_progress()（progress_file）。
#
# 返回 handler，便于无窗口环境直接调用做复现/自测。
#
# ⚠️ 调用点必须写成 `app$on_message("<type>", .async_handler(app, "<type>", fn, ...))`
#   —— 保留字面量 `app$on_message("<type>"` 供 IPC 契约自测
#   （gui-app/tests/test-ipc-contract.py 用正则静态提取 handler 类型）扫描；
#   若改成在工厂内部注册，检测器会误报 C2/C4「消息无人处理」。
# ---------------------------------------------------------------------------
.loaded_pkgs <- function() {
  base_pkgs <- c("base", "methods", "datasets", "utils", "grDevices",
                 "graphics", "stats", "R6", "jsonlite", "digest",
                 "processx", "callr", "mirai")
  tryCatch({
    loaded <- search()
    pkg_names <- gsub("^package:", "", grep("^package:", loaded, value = TRUE))
    unique(c(setdiff(pkg_names, base_pkgs), "RDesk"))
  }, error = function(e) character(0))
}

# 把直调的 callr job 塞回 RDesk 私有环境，借壳 rdesk_poll_jobs（poll+进度+取消）。
# .rdesk_jobs 环境本身未锁定（binding 锁定但可 assign 元素），entry 结构需与
# RDesk 期望一致（list(job, backend, on_done, on_error, started, timeout_sec,
# app_id, progress_file, last_progress)）。
.tcmnp_register_callr_job <- function(job_id, entry) {
  tryCatch({
    ns <- asNamespace("RDesk")
    .jobs <- get(".rdesk_jobs", ns)
    assign(job_id, entry, envir = .jobs)
    TRUE
  }, error = function(e) FALSE)
}

.async_handler <- function(app, type, fn,
                           loading_message = NULL, cancellable = TRUE) {
  res_type <- paste0(type, "_result")
  handler <- function(payload) {
    req_id  <- payload$req_id
    fn_name <- tryCatch(as.character(payload$fn), error = function(e) "")
    if (length(fn_name) != 1L || is.na(fn_name)) fn_name <- ""

    send_result <- function(res) {
      try(app$send(res_type, .with_req_id(res, req_id)), silent = TRUE)
    }
    launch_fail <- function(stage, err) {
      msg <- paste0(stage, "：", conditionMessage(err))
      .log_error("async_launch_fail", type = type, fn = fn_name, error = msg)
      try(app$loading_done(), silent = TRUE)
      send_result(fail(fn = fn_name, error = msg))
      invisible(NULL)
    }

    # worker 内 task 模板：library(.pkgs) → source(app/R/*.R) → .fn(.payload)
    task_fun <- function(.fn, .pkgs, .payload, .app_dir) {
      invisible(lapply(.pkgs, function(p) {
        tryCatch(library(p, character.only = TRUE, quietly = TRUE,
                         warn.conflicts = FALSE),
                 error = function(e) NULL)
      }))
      if (!is.null(.app_dir) && dir.exists(file.path(.app_dir, "R"))) {
        r_files <- sort(list.files(file.path(.app_dir, "R"),
                                   pattern = "\\.R$", full.names = TRUE))
        invisible(lapply(r_files, function(path) source(path, local = .GlobalEnv)))
      }
      res <- .fn(.payload)
      # 2026-12-19 A：基因元数据在 worker 算（主进程逐行循环在 RDesk 事件循环下慢 ~100x）
      tryCatch(.tcmnp_attach_gene_meta(res), error = function(e) res)
    }

    .app_dir <- tryCatch(app$get_dir(), error = function(e) NULL)
    .pkgs <- .loaded_pkgs()
    backend <- getOption("rdesk.async_backend", "callr")

    if (backend == "callr") {
      # ---- callr 分支：r_bg(supervise=FALSE) 直调（绕开 supervisor + 拿 stderr）
      job_id <- paste0("job_", digest::digest(runif(1), algo = "crc32"))
      progress_file <- tempfile(pattern = paste0("rdesk_progress_", job_id, "_"),
                                fileext = ".json")
      job <- tryCatch(
        callr::r_bg(
          func = function(.task, .args, .progress_file) {
            options(rdesk.progress_file = .progress_file)
            do.call(.task, .args)
          },
          args = list(.task = task_fun,
                      .args = list(.fn = fn, .pkgs = .pkgs,
                                   .payload = payload, .app_dir = .app_dir),
                      .progress_file = progress_file),
          supervise = FALSE
        ),
        error = function(e) NULL
      )
      if (is.null(job)) {
        # r_bg 本身抛错（极少见，连进程都没建起来）——这里拿不到 stderr
        launch_fail("任务启动失败", simpleError("callr::r_bg 未能创建 worker 进程"))
        return(invisible(NULL))
      }

      # on_error 闭包捕获 job，供 read_error()/read_output() 拿完整 stderr/stdout
      # （job 稍后会被 poll rm）。read_error() 在管道无内容/已关闭时会抛错或返空，
      # 故把异常也记下，区分「stderr 空」vs「read_error 抛错」。
      job_ref <- job
      on_error_fn <- function(err) {
        cond_msg <- conditionMessage(err)
        stderr_txt <- tryCatch(paste(job_ref$read_error(), collapse = "\n"),
                               error = function(e) paste0("<read_error 抛错: ",
                                                          conditionMessage(e), ">"))
        stdout_txt <- tryCatch(paste(job_ref$read_output(), collapse = "\n"),
                               error = function(e) paste0("<read_output 抛错: ",
                                                          conditionMessage(e), ">"))
        alive <- tryCatch(job_ref$is_alive(), error = function(e) NA)
        .log_error("async_worker_error", type = type, fn = fn_name,
                   error = cond_msg, stderr = stderr_txt, stdout = stdout_txt,
                   is_alive = alive)
        msg <- paste0("后台任务失败：", cond_msg)
        try(app$loading_done(), silent = TRUE)
        send_result(fail(fn = fn_name, error = msg))
        try(app$toast(msg, type = "error"), silent = TRUE)
      }

      entry <- list(job = job, backend = "callr",
                    on_done = function(result) {
                      try(app$loading_done(), silent = TRUE)
                      result <- tryCatch(.tcmnp_shrink_result(type, result),
                                         error = function(e) {
                                           .log_error("result_shrink_fail", type = type,
                                                      error = conditionMessage(e))
                                           result
                                         })
                      send_result(result)
                    },
                    on_error = on_error_fn,
                    started = Sys.time(), timeout_sec = NULL,
                    app_id = tryCatch(app$.__enclos_env__$private$.id,
                                      error = function(e) NULL),
                    progress_file = progress_file, last_progress = NULL)
      if (!.tcmnp_register_callr_job(job_id, entry)) {
        # 借壳注册失败（.rdesk_jobs 拿不到）——兜底：同步等结果，避免挂死
        try(job$wait(30000), silent = TRUE)
        r <- tryCatch(job$get_result(), error = function(e) e)
        try(job$kill(), silent = TRUE)
        if (inherits(r, "error")) on_error_fn(r) else entry$on_done(r)
        return(invisible(NULL))
      }
    } else {
      # ---- mirai 分支：仍走 rdesk_async（mirai 稳定，无 supervise 问题）
      job_id <- tryCatch(
        rdesk_async(
          task = task_fun,
          args = list(.fn = fn, .pkgs = .pkgs, .payload = payload,
                      .app_dir = .app_dir),
          on_done = function(result) {
            try(app$loading_done(), silent = TRUE)
            result <- tryCatch(.tcmnp_shrink_result(type, result),
                               error = function(e) {
                                 .log_error("result_shrink_fail", type = type,
                                            error = conditionMessage(e))
                                 result
                               })
            send_result(result)
          },
          on_error = function(err) {
            msg <- paste0("后台任务失败：", conditionMessage(err))
            .log_error("async_worker_error", type = type, fn = fn_name, error = msg)
            try(app$loading_done(), silent = TRUE)
            send_result(fail(fn = fn_name, error = msg))
            try(app$toast(msg, type = "error"), silent = TRUE)
          },
          app_id = tryCatch(app$.__enclos_env__$private$.id,
                            error = function(e) NULL)
        ),
        error = function(e) launch_fail("任务启动失败", e)
      )
    }

    if (is.null(job_id)) return(invisible(NULL))
    try(app$loading_start(message = loading_message, cancellable = cancellable,
                          job_id = job_id), silent = TRUE)
    invisible(job_id)
  }
  handler
}


# ---------------------------------------------------------------------------
# init_handlers：注册所有消息处理器
# ---------------------------------------------------------------------------
init_handlers <- function(app) {

  .log_info("session_start", r = R.version.string, wd = getwd(),
            log = .log_path(),
            lc_ctype = Sys.getlocale("LC_CTYPE"),
            async_backend = getOption("rdesk.async_backend", "callr"))

  # -------------------------------------------------------------------------
  # on_ready：窗口就绪后推送包身份 + 初始状态
  # -------------------------------------------------------------------------
  app$on_ready(function() {
    info <- tryCatch(
      list(build_info = tcmnetpharma::tcmnp_build_info(),
           identity   = tcmnetpharma::tcmnp_identity(),
           plot_contract = .TCMNP_PLOT_CONTRACT,
           # 富集绘图契约也下发：前端据此按图型渲染「出图风格」选项
           # （styles 字段是风格白名单的单一事实源，见 adapter.R）
           enrich_plot_contract = .TCMNP_ENRICH_PLOT,
           # 配色目录：前端按 kind 分组渲染下拉，并把 source 显示成出处
           palette_catalog = .tcmnp_palette_catalog()),
      error = function(e) {
        .log_error("app_info_fail", error = conditionMessage(e))
        list(build_info = list(version = "?", build_id = "", data_version = ""),
             identity   = NULL, plot_contract = list(),
             enrich_plot_contract = list(), palette_catalog = data.frame())
      }
    )
    # 前端据此把「取消」的措辞说准：callr=真杀进程；mirai=只能抑制回调
    # （app.R 已做能力探测 + 缓存，见那里的注释）
    info$build_info$async_backend <- getOption("rdesk.async_backend", "callr")
    .log_info("app_ready", version = info$build_info$version,
              build_id = info$build_info$build_id,
              async_backend = info$build_info$async_backend)
    # 顺带下发契约的键名清单：前端据此核对「按名取字段」是否可用
    # （2026-10-20 排查发现 R named list 传到前端后可能按键取不到，
    #   前端已改为「内置兜底表优先」，这条日志用于确认问题是否真实存在）
    .log_info("plot_contract", n = length(.TCMNP_PLOT_CONTRACT),
              keys = paste(names(.TCMNP_PLOT_CONTRACT), collapse = ","))
    app$send("app_info", info)

    # 启动时清一次垃圾（3 天前的 R 临时目录 + 7 天前的日志）。
    # 放在 app_info 之后、异步不阻塞首屏；失败静默（清理不该影响使用）。
    try({
      cl <- .tcmnp_cleanup_cache(keep_days = 3L, log_keep_days = 7L)
      if (cl$rtmp_removed || cl$log_removed) {
        .log_info("cache_cleanup", rtmp = cl$rtmp_removed,
                  rtmp_mb = round(cl$rtmp_bytes / 1024^2, 1),
                  logs = cl$log_removed, log_kb = round(cl$log_bytes / 1024))
      }
    }, silent = TRUE)

    # -------------------------------------------------------------------------
    # worker 预热（2026-10-22「PPI 图首次点击无响应」根治）
    #
    # 现象（日志 gui-20261022.log 两次会话同模式）：用户第一次点绘图后 1~2 分钟
    # 无任何反应，点第二次 3~5 秒出图；第一次的迟到结果被 stale 防抖按设计丢弃。
    # 根因：RDesk callr 后端**每个任务冷启动一个新 R 进程**，首次冷启动要把
    #   TCMNP 全部重依赖（ggplot2/ggraph/clusterProfiler/...）从冷盘读入并过
    #   Defender 实时扫描 —— 这段耗时**不产生任何日志**（plot_begin 是用户代码
    #   开始执行才记），用户看到的就是「点了没反应」。第二次点击时文件已进 OS
    #   文件缓存，新进程 3~5 秒即可完成（两次会话实测一致）。
    #
    # 为什么预热有效：预热不能复用进程（callr 每任务新进程是 RDesk 的设计），
    #   但**OS 文件缓存是跨进程共享的** —— 启动时让一个后台 worker 把包完整
    #   加载一遍，冷盘读 + Defender 扫描的成本就提前发生在「应用启动」而不是
    #   「用户第一次点击」。预热进程跑完即退出，不留常驻占用。
    #
    # 失败静默：预热只是体验优化，失败（如后端异常）不该影响功能 —— 真实请求
    #   仍会自己冷启动，只是慢，与修复前行为一致。
    # -------------------------------------------------------------------------
    try({
      t0 <- Sys.time()
      rdesk_async(
        task = function() {
          suppressPackageStartupMessages(library(tcmnetpharma))
          TRUE
        },
        on_done = function(res) {
          .log_info("worker_warmup", ok = isTRUE(res),
                    secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
        },
        on_error = function(e) {
          .log_warn("worker_warmup_fail", error = conditionMessage(e))
        }
      )
      .log_info("worker_warmup_begin")
    }, silent = TRUE)
  })


  # -------------------------------------------------------------------------
  # 查询：payload = { fn, args }
  # -------------------------------------------------------------------------
  # 2026-12-18：改用 .async_handler（P0 样板）—— on_error 也回传 <type>_result，
  # 避免 worker bootstrap 失败时前端干等 60s、且错误消息只进 toast 不进日志。
  # 保留字面量 app$on_message("run_query") 供 IPC 契约自测静态扫描。
  app$on_message("run_query", .async_handler(app, "run_query", function(payload) {
    .with_req_id(run_query_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u67e5\u8be2\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 交集靶点：payload = { herb[], disease, type, diseaseType, ob, dl, minScore }
  # -------------------------------------------------------------------------
  # -------------------------------------------------------------------------
  # 交集：**必须 async**（2026-10-22 根治，纠正 10-21 的误诊）
  #
  # 根因（反查 RDesk 1.0.7 源码坐实）：RDesk 的**同步 handler 返回值不回传前端**。
  #   - rdesk_make_router()$dispatch() = tryCatch(fn(payload), ...) —— 丢弃返回值；
  #   - 唯一回传 `<type>_result` 的是 async() 包装器的 on_done 回调里的
  #     `app$send(paste0(type, "_result"), result)`。
  # 故 10-21 把交集改成同步后，成功路径（6.47s/1115 行）后端算完但前端收不到
  #   run_intersect_result → 60s 看门狗超时（日志：intersect_sync_return 有、
  #   ui_intersect_result 无、ui_intersect_timeout 有）。
  #
  # 10-21 那次「async 竞态」是**误诊**：当时 0.87s 失败路径收不到 result，实为
  #   更早的「empty 分支 return(fail()) 跳过 req_id」导致的 state.pending 残留
  #   （已用 .with_req_id 兜底修好），与 async 无关。交叉验证：10-20/10-21 async
  #   版 ui_intersect_result 出现 3 次、超时 0 次 —— async 版本身是好的。
  #
  # 铁律：凡是要前端等待结果的 handler，必须 async() 包装（或手动 app$send）。
  #   同步 handler 仅用于副作用型（export_csv 弹窗写文件、log_event 上报）。
  # -------------------------------------------------------------------------
  app$on_message("run_intersect", .async_handler(app, "run_intersect", function(payload) {
    .with_req_id(run_intersect_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u53d6\u4ea4\u96c6\u9776\u70b9\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # PPI 子网：payload = { targets[], minScore }
  # -------------------------------------------------------------------------
  app$on_message("run_ppi", .async_handler(app, "run_ppi", function(payload) {
    .with_req_id(run_ppi_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u68c0\u7d22 PPI \u8fb9\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 功能富集：payload = { genes, species, ont, pvalueCutoff, ... }
  # -------------------------------------------------------------------------
  app$on_message("run_enrich", .async_handler(app, "run_enrich", function(payload) {
    .with_req_id(run_enrich_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u8fd0\u884c\u5bcc\u96c6\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 富集可视化：payload = { plot_fn, result, args }
  # -------------------------------------------------------------------------
  app$on_message("run_enrich_plot", .async_handler(app, "run_enrich_plot", function(payload) {
    .with_req_id(run_enrich_plot_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u7ed8\u5236\u5bcc\u96c6\u56fe\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 拓扑模块识别：payload = { network, source, algorithm, rem.dis.inter, top_n }
  # -------------------------------------------------------------------------
  app$on_message("run_topology", .async_handler(app, "run_topology", function(payload) {
    .with_req_id(run_topology_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u8fd0\u884c\u62d3\u6251\u5206\u6790\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 拓扑可视化：payload = { plot_fn, result, network, source, args }
  # -------------------------------------------------------------------------
  app$on_message("run_topology_plot", .async_handler(app, "run_topology_plot", function(payload) {
    .with_req_id(run_topology_plot_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u7ed8\u5236\u62d3\u6251\u56fe\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 绘图：payload = { fn, args, source: "sample"|"query", cols }
  # -------------------------------------------------------------------------
  app$on_message("run_plot", .async_handler(app, "run_plot", function(payload) {
    .with_req_id(run_plot_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u7ed8\u56fe\u2026", cancellable = TRUE))


  # -------------------------------------------------------------------------
  # 网络图画前预检：payload = { fn, args, source, cols }
  # -------------------------------------------------------------------------
  app$on_message("run_network_precheck", .async_handler(app, "run_network_precheck", function(payload) {
    .with_req_id(run_network_precheck_impl(payload), payload$req_id)
  }, loading_message = "\u6b63\u5728\u9884\u68c0\u7f51\u7edc\u2026", cancellable = FALSE))


  # -------------------------------------------------------------------------
  # 自动补全候选：payload = { field, prefix }
  # -------------------------------------------------------------------------
  app$on_message("get_suggest", async(function(payload) {
    field <- payload$field
    prefix <- payload$prefix
    if (is.null(prefix)) prefix <- ""
    n <- if (is.null(payload$n)) 30 else payload$n

    vals <- tryCatch({
      switch(field,
        herb = tcmnetpharma:::.tcm_distinct("Herb_cn_name"),
        molecule = tcmnetpharma:::.tcm_distinct("Molecule_name"),
        target = tcmnetpharma:::.tcm_distinct("Target"),
        gene = tcmnetpharma:::.tcm_distinct("Target"),
        character(0)
      )
    }, error = function(e) {
      .log_warn("suggest_fail", field = field, error = conditionMessage(e))
      character(0)
    })

    if (nzchar(prefix)) {
      vals <- vals[startsWith(tolower(vals), tolower(prefix))]
    }
    vals <- utils::head(as.character(vals), n)
    list(ok = TRUE, field = field, suggestions = vals)
  }, app = app, loading_message = NULL))


  # -------------------------------------------------------------------------
  # 示例数据：前端可预览「内置示例」内容（绘图数据源选 sample 时）
  # -------------------------------------------------------------------------
  app$on_message("get_sample_data", function(payload) {
    fn <- payload$plot_fn
    ds <- TCMNP_SAMPLE_MAP[[fn]]
    if (is.null(ds) || (.tcmnp_sample_is_live(fn))) {
      msg <- if (.tcmnp_sample_is_live(fn)) .tcmnp_sample_note(fn) else
        paste("no sample for", fn)
      return(list(ok = FALSE, fn = fn, error = msg))
    }
    tryCatch({
      df <- getExportedValue("tcmnetpharma", ds)
      list(ok = TRUE, fn = fn, table = rdesk_df_to_list(df))
    }, error = function(e) {
      .log_error("sample_fail", fn = fn, error = conditionMessage(e))
      list(ok = FALSE, fn = fn, error = conditionMessage(e))
    })
  })


  # -------------------------------------------------------------------------
  # 前端日志上报：payload = { level, event, detail }
  # -------------------------------------------------------------------------
  app$on_message("log_event", function(payload) {
    lvl <- toupper(as.character(payload$level))
    if (!lvl %in% c("INFO", "WARN", "ERROR")) lvl <- "INFO"
    ev <- as.character(payload$event)
    if (!nzchar(ev)) ev <- "event"
    .tcmnp_log(lvl, paste0("ui_", ev), detail = payload$detail)
    list(ok = TRUE)
  })


  # -------------------------------------------------------------------------
  # 导出 CSV：payload = { cols, rows, default_name }
  # -------------------------------------------------------------------------
  # -------------------------------------------------------------------------
  # 导出交互式 HTML（Cytoscape.js 内嵌，离线可开）
  #
  # 为什么单开一条通道而不是复用 export_png：PNG 必须先裁到可读子集（150 节点），
  # 而交互页可以**放全部节点**让用户自己缩放/点邻居/搜基因 —— 两者互补：
  # PNG 投稿，HTML 探索。
  # 库（271 KB）由后端读文件内嵌，不经过消息通道，前端只传 100 KB 级的数据。
  # -------------------------------------------------------------------------
  app$on_message("export_html", function(payload) {
    res <- tryCatch({
      edges_tab <- if (!is.null(payload$edges_ref) && length(payload$edges_ref) == 1L && nzchar(as.character(payload$edges_ref))) {
        tb <- .tcmnp_cache_get(as.character(payload$edges_ref))
        if (is.null(tb)) stop("结果缓存已过期，请重新运行查询或分析。", call. = FALSE)
        tb
      } else payload$edges
      df <- list_to_df(edges_tab)
      n_e <- if (is.data.frame(df)) nrow(df) else 0L
      if (!n_e) stop("\u6ca1\u6709\u53ef\u5bfc\u51fa\u7684\u8fb9\u3002", call. = FALSE)

      path <- app$dialog_save(
        title = "\u4fdd\u5b58\u4ea4\u4e92\u5f0f\u7f51\u7edc\u9875\uff08HTML\uff09",
        default = payload$default_name %||% "tcmnp_ppi.html",
        filters = list("HTML files (*.html)" = "*.html")
      )
      if (is.null(path) || !nzchar(path)) {
        .log_info("export_html", status = "cancelled", edges_in = n_e)
        return(list(ok = FALSE, kind = "html", error = "cancelled"))
      }
      if (!grepl("\\.html?$", path, ignore.case = TRUE)) path <- paste0(path, ".html")

      lib <- file.path(app$get_dir(), "www", "vendor", "cytoscape.min.js")
      meta <- payload$meta
      meta <- as.character(unlist(meta, use.names = FALSE))
      meta <- meta[!is.na(meta) & nzchar(meta)]
      html <- .ppi_html_doc(
        df, lib,
        title = payload$title %||% "PPI network",
        meta = meta
      )
      writeLines(html, path, useBytes = TRUE)
      sz <- file.size(path)
      .log_info("export_html", status = "ok", path = path, edges = n_e,
                kb = round(sz / 1024))
      list(ok = TRUE, kind = "html", path = path, edges = n_e,
           kb = round(sz / 1024))
    }, error = function(e) {
      .log_error("export_html_fail", error = conditionMessage(e))
      list(ok = FALSE, kind = "html", error = conditionMessage(e))
    })
    res
  })


  app$on_message("export_csv", function(payload) {
    res <- tryCatch({
      if (!is.null(payload$ref) && length(payload$ref) == 1L && nzchar(as.character(payload$ref))) {
        tab <- .tcmnp_cache_get(as.character(payload$ref))
        if (is.null(tab)) stop("结果缓存已过期，请重新运行查询或分析。", call. = FALSE)
        cols_out <- tab$cols
        rows_out <- tab$rows
      } else {
        cols_out <- payload$cols
        rows_out <- payload$rows
      }
      rows <- rows_out
      n <- if (is.data.frame(rows)) nrow(rows)
           else if (is.list(rows)) length(rows) else 0L
      path <- app$dialog_save(
        title = "Save CSV",
        default = payload$default_name %||% "tcmnp_query.csv",
        filters = list("CSV files (*.csv)" = "*.csv")
      )
      if (is.null(path) || !nzchar(path)) {
        .log_info("export_csv", status = "cancelled", rows_in = n)
        list(ok = FALSE, kind = "csv", error = "cancelled")
      } else {
        meta <- write_rows_csv(path, cols_out, rows)
        .log_info("export_csv", status = "ok", path = path,
                  rows_out = meta$nrow, cols_out = meta$ncol, rows_in = n)
        list(ok = TRUE, kind = "csv", path = path,
             nrow = meta$nrow, ncol = meta$ncol)
      }
    }, error = function(e) {
      .log_error("export_csv_fail", error = conditionMessage(e))
      list(ok = FALSE, kind = "csv", error = conditionMessage(e))
    })
    res
  })


  # -------------------------------------------------------------------------
  # 导出 PNG：payload = { image, default_name }
  # -------------------------------------------------------------------------
  app$on_message("export_png", function(payload) {
    res <- tryCatch({
      path <- app$dialog_save(
        title = "Save PNG",
        default = payload$default_name %||% "tcmnp_plot.png",
        filters = list("PNG files (*.png)" = "*.png")
      )
      if (is.null(path) || !nzchar(path)) {
        .log_info("export_png", status = "cancelled")
        list(ok = FALSE, kind = "png", error = "cancelled")
      } else {
        # payload$image 形如 "data:image/png;base64,...."
        b64 <- sub("^data:image/png;base64,", "", payload$image)
        raw <- base64enc::base64decode(b64)
        writeBin(raw, path)
        .log_info("export_png", status = "ok", path = path, bytes = length(raw))
        list(ok = TRUE, kind = "png", path = path)
      }
    }, error = function(e) {
      .log_error("export_png_fail", error = conditionMessage(e))
      list(ok = FALSE, kind = "png", error = conditionMessage(e))
    })
    res
  })

  invisible(app)
}
