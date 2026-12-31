#' Alluvial diagram
#'
#' @param data data.frame
#' @param text.size text size
#' @param text.position text position 0, 0.5, 1
#' @param axis.text.x.size Location of x-axis labels in sankey plot
#' @param ... additional parameters
#'
#' @return figure
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 scale_fill_manual
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 position_nudge
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 element_blank
#' @importFrom dplyr lead
#' @importFrom dplyr mutate
#' @importFrom ggsankey make_long
#' @importFrom ggsankey geom_alluvial
#' @importFrom ggsankey geom_alluvial_text
#' @importFrom ggsankey theme_sankey
#' @importFrom cols4all c4a
#'
#' @examples
#' data("xfbdf", package = "tcmnetpharma")
#' data <- xfbdf %>% dplyr::slice_sample(n = 30)
#' tcm_alluvial(data, text.position = 1)
tcm_alluvial <- function(data,
                         text.size = 3,
                         text.position = 0,
                         axis.text.x.size = 12,
                         ...) {
  # ★ 2026-12-31 修：所有列都被当层——输入多带一列数值列（如 score）就会
  #   多出一层幽灵节点。层节点本质是分类标签，限定为非数值列；实际绘图
  #   数据与配色计数用同一份列集，保证层与颜色一一对应。
  if (!is.data.frame(data)) {
    stop("tcm_alluvial: `data` must be a data.frame.", call. = FALSE)
  }
  layer.cols <- names(data)[!vapply(data, is.numeric, logical(1))]
  if (length(layer.cols) < 2L) {
    stop("tcm_alluvial: need at least 2 non-numeric layer columns, got: ",
         paste(layer.cols, collapse = ", "), call. = FALSE)
  }
  data <- data[, layer.cols, drop = FALSE]
  # color settings
  df <- data %>% as.data.frame()%>% make_long(colnames(data))
  mycol <- cols4all::c4a("rainbow_wh_rd", length(unique(df$node)))
  # ★ 2026-12-31 修：原 `sample(mycol, ...)` 随机打乱配色，不可复现。
  #   改为确定性分配（同 tcm_sankey.R 2026-10-22 的修复）。
  mycol2 <- mycol
  # alluvial diagram
  p <- do.call(rbind, apply(data, 1, function(x) {
    data.frame(
      x = names(x), node = x,
      next_x = dplyr::lead(names(x)),
      next_node = dplyr::lead(x), row.names = NULL
    )
  })) %>%
    dplyr::mutate(
      x = factor(x, layer.cols),
      next_x = factor(next_x, layer.cols)
    ) %>%
    ggplot(aes(
      x = x,
      next_x = next_x,
      node = node,
      next_node = next_node,
      fill = node,
      label = node
    )) +
    ggsankey::geom_alluvial(
      flow.alpha = 0.5,
      node.color = NA,
      show.legend = FALSE
    ) +
    ggsankey::geom_alluvial_text(
      size = text.size, color = "black",
      hjust = text.position,
      position = position_nudge(x = -0.05)
    ) +
    ggsankey::theme_sankey(base_size = 20) +
    scale_fill_manual(values = mycol2) +
    theme(axis.title = element_blank()) +
    theme(axis.text.x = element_text(
      size = axis.text.x.size,
      hjust = 0.5, vjust = 10,
      colour = "black"
    ))
  return(p)
}
