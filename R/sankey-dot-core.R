# ===========================================================================
# 内部核心：Sankey/Alluvial + Dot 组合图
#
# ★ 2026-12-31 P2 结构收敛（boss go）。原 5 个函数（dot_sankey / dot_sankey2 /
#   tcm_sankey_dot / alluvial_dot / tcm_alluvial_dot）互相复制粘贴，同一缺陷
#   复制 4-5 份（descreasing 拼写 ×10、随机配色 ×6、molecule 分支 NULL ×3、
#   ID 分支错映射 ×2……见 logs/ 2026-12-31 审查记录与当日修复注释）。
#   收敛为单一实现 + 5 个薄适配器：适配器只做「输入校验 + 数据整理 + 层序/
#   标签列翻译」，绘图、配色、主题、排版全部只在这一份实现里（铁律 54 单一源，
#   与当年 net-style-layer 的收敛同一打法）。
#
# 语义对齐说明（各适配器原来不一致、此处统一取多数派/无副作用者）：
#   - theme_sankey 统一 base_size = 20, base_family = "sans"（sans 本就是
#     缺省字族，视觉等价）；
#   - dot 图 x 轴文字统一 vjust = 1（原 dot_sankey 系为 angle=0/hjust=.5/
#     vjust=.5，仅微调字形贴靠，不改变任何数据与颜色映射）。
# ===========================================================================

# .ylab 是核心内部为 dot 图预处理出的 y 轴 factor 列（reorder 预处理，
# 单一 y 标度）；aes() 的 NSE 会让 R CMD check 报 no visible binding，声明之。
utils::globalVariables(".ylab")

.sankey_dot_core <- function(flow_df,
                             dot_df,
                             label.col,
                             level.order,
                             flow.geom = c("sankey", "alluvial"),
                             flow.text.size = 3,
                             x.axis.text.position = 1,
                             x.axis.text.size = 12,
                             dot.color = "RdBu",
                             dot.position = 8,
                             dot.text.size = 12,
                             dot.scale = 0.9,
                             dot.x = 0.45,
                             dot.y = 0.17,
                             dot.width = 0.5,
                             dot.height = 0.63,
                             ...) {
  flow.geom <- match.arg(flow.geom)
  if (!label.col %in% colnames(dot_df)) {
    stop(".sankey_dot_core: label column '", label.col,
         "' not in dot data columns: ", paste(colnames(dot_df), collapse = ", "),
         call. = FALSE)
  }

  # ---- 长表与节点因子 ----
  # level.order 由适配器按各函数原语义传入（层出现顺序 = 颜色分配顺序）；
  # 跨层同名节点保首次出现，防 factor duplicated levels 崩溃（P0#2 同源）。
  level.order <- unique(as.character(level.order))
  if (length(level.order) < 2L) {
    stop(".sankey_dot_core: fewer than 2 distinct nodes to draw.", call. = FALSE)
  }
  df <- ggsankey::make_long(as.data.frame(flow_df), colnames(flow_df))
  df$node <- factor(df$node, levels = level.order)

  # ---- 确定性配色 ----
  # 同 tcm_sankey.R 2026-10-22 的修复：按节点出现顺序分配，同数据两次出图
  # 颜色一致，投稿可复现（不用全局 RNG）。
  n_node <- nlevels(df$node)
  mycol2 <- cols4all::c4a("rainbow_wh_rd", n_node)

  # ---- dot 图（单一 y 标度：reorder 预处理为列，不在 aes 内调）----
  dot_df$.ylab <- stats::reorder(factor(dot_df[[label.col]]), dot_df$richFactor)
  p1 <- ggplot(dot_df, aes(x = richFactor, y = .ylab)) +
    ggplot2::geom_point(aes(size = Count, color = -log10(p.adjust))) +
    ggplot2::scale_size_continuous(range = c(2, 6)) +
    ggplot2::scale_colour_distiller(palette = dot.color, direction = -1) +
    ggplot2::labs(x = "richFactor", y = "") +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        size = dot.text.size, colour = "black", vjust = 1
      ),
      axis.title = ggplot2::element_text(size = 12),
      axis.text = ggplot2::element_text(size = 11),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(size = 10),
      legend.text = ggplot2::element_text(size = 8)
    )

  # ---- 流程图（sankey / alluvial 同参调用）----
  flow_fn <- if (flow.geom == "sankey") {
    ggsankey::geom_sankey
  } else {
    ggsankey::geom_alluvial
  }
  flow_text_fn <- if (flow.geom == "sankey") {
    ggsankey::geom_sankey_text
  } else {
    ggsankey::geom_alluvial_text
  }
  p2 <- ggplot(df, aes(
    x = x,
    next_x = next_x,
    node = node,
    next_node = next_node,
    fill = node,
    label = node
  )) +
    flow_fn(
      flow.alpha = 0.5,
      node.color = NA,
      show.legend = FALSE
    ) +
    flow_text_fn(
      size = flow.text.size,
      color = "black",
      hjust = 1,
      position = ggplot2::position_nudge(x = -0.05)
    ) +
    ggsankey::theme_sankey(base_size = 20, base_family = "sans") +
    ggplot2::scale_fill_manual(values = mycol2) +
    ggplot2::theme(axis.title = ggplot2::element_blank()) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(
      size = x.axis.text.size,
      hjust = x.axis.text.position,
      vjust = 10, colour = "black"
    ))
  p3 <- p2 + ggplot2::theme(plot.margin = grid::unit(c(0, dot.position, 0, 0),
    units = "cm"))
  p4 <- cowplot::ggdraw() +
    cowplot::draw_plot(p3) +
    cowplot::draw_plot(p1,
      scale = dot.scale,
      x = dot.x, y = dot.y,
      width = dot.width,
      height = dot.height
    )
  return(p4)
}
