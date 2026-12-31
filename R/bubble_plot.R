#' Bubble chart display of KEGG/GO results
#'
#' @param data R clusterprofiler package for KEGG or GO results
#' @param padjust such as padjust = 0.01, mean that p.adjust <= 0.01
#' @param top According to the order of P adjust value from small to large
#' the number of categories to show
#' @param text.size text size
#' @param color color see "RColorBrewer::display.brewer.all()"
#' @param ... additional parameters
#'
#' @return bubble plot
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 scale_color_manual
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 theme_test
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 xlab
#' @importFrom ggplot2 ylab
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 xlim
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 element_blank
#' @importFrom ggplot2 guides
#' @importFrom dplyr arrange
#' @importFrom dplyr desc
#' @importFrom tidyr drop_na
#' @importFrom stats reorder
#' @importFrom ggrepel geom_label_repel
#' @importFrom grDevices colorRampPalette
#' @importFrom RColorBrewer brewer.pal
#'
#' @examples
#' \dontrun{
#' data(xfbdf)
#' # 富集结果：全部离线，无需 OrgDb 包
#' res <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human")
#' KK <- res$wikipathways  # 通路维度（KEGG 的离线替代）
#' # 可选：KEGG 需联网，且 KEGG 数据不随包分发（见 inst/extdata/DATA-README.md）
#' # KK <- clusterProfiler::enrichKEGG(entrez, organism = "hsa")
#' bubble_plot(KK)
#' }
bubble_plot <- function(data,
                        padjust = 0.05,
                        top = 20,
                        text.size = 4,
                        color = "RdBu", ...) {
  # data processing
  if (isS4(data)) {
    data <- data@result
  } else if (is.data.frame(data)) {
    data <- data
  } else {
    stop("The data format must be S4 object or data frame.", call. = FALSE)
  }
  # ★ 2026-12-31 修：缺列时间接崩在深处，报错不定位。显式校验必需列。
  need <- c("Description", "p.adjust", "Count")
  miss <- setdiff(need, colnames(data))
  if (length(miss) > 0L) {
    stop("bubble_plot: data is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }

  kk.se <- subset(data, p.adjust <= padjust)
  # ★ 2026-12-31 修：p.adjust=0 时 -log10 → Inf，xlim/geom 静默丢点。
  #   下限钳到 double.xmin（同 enrich-barplot 的方案）。
  kk.se$logP <- -log10(pmax(kk.se$p.adjust, .Machine$double.xmin))
  kk.se <- kk.se %>% dplyr::arrange(desc(logP))
  # ★ 2026-12-31 修：top 无守卫——top > nrow 时 `[1:top, ]` 用 NA 行补齐
  #   （此处 drop_na 会兜底删行，但语义应为「有多少给多少」）。
  top <- min(as.integer(top), nrow(kk.se))
  if (top < 1L) {
    stop("`top` must be >= 1 (no rows left after p.adjust filtering).",
         call. = FALSE)
  }
  kk.se <- kk.se[seq_len(top), ] %>% drop_na(dplyr::any_of(need))
  col_bar2 <- colorRampPalette(brewer.pal(8, color))(length(kk.se$Description))
  names(col_bar2) <- kk.se$Description

  # ggplot2 plotting
  p <- ggplot(kk.se) +
    geom_point(aes(
      x = logP,
      y = Description,
      size = Count,
      color = Description
    )) +
    scale_color_manual(values = col_bar2) +
    theme_test() +
    guides(colour = "none") +
    ggrepel::geom_label_repel(
      aes(
        x = logP,
        y = Description,
        label = Description
      ),
      size = text.size,
      nudge_y = 0.1
    ) +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank()
    ) +
    xlim(c(min(kk.se$logP) - 2, max(kk.se$logP) + 2)) +
    xlab(bquote(-Log[10] ~ italic("Padjust"))) +
    ylab(bquote("Pathway"))
  return(p)
}
