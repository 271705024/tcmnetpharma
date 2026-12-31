#' Lollipop chart display of KEGG/GO results
#'
#' @param data R clusterprofiler package for KEGG and GO results
#' @param top According to the order of p adjust value from small to large
#' the number of categories to show
#' @param color color color see "RColorBrewer::display.brewer.all()"
#' @param title title
#' @param text.size text size
#' @param text.width text width
#' @param ... additional parameters
#'
#' @return lollipop plot
#' @export
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 geom_segment
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 theme_bw
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 scale_color_gradientn
#' @importFrom ggplot2 ggtitle
#' @importFrom ggplot2 xlab
#' @importFrom ggplot2 ylab
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 element_rect
#' @importFrom ggplot2 scale_y_discrete
#' @importFrom ggplot2 expansion
#' @importFrom ggplot2 margin
#' @importFrom dplyr mutate
#' @importFrom RColorBrewer brewer.pal
#' @importFrom stringr str_wrap
#' @importFrom stats reorder
#'
#' @examples
#' \dontrun{
#' data(xfbdf)
#' # 富集结果：全部离线，无需 OrgDb 包
#' res <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human",
#'                   pvalueCutoff = 0.05, qvalueCutoff = 1)
#' go <- res$go
#' MF <- go@result[go@result$ONTOLOGY == "MF", ]  # 只取分子功能
#' KK <- res$wikipathways                         # 通路维度（KEGG 的离线替代）
#' # 可选：KEGG 需联网，数据不随包分发（见 inst/extdata/DATA-README.md）
#' # KK <- clusterProfiler::enrichKEGG(entrez, organism = "hsa")
#' lollipop_plot(MF, title = "Molecular Function", color = "Spectral")
#' lollipop_plot(KK)
#' }
lollipop_plot <- function(data,
                          top = 15,
                          color = "RdBu",
                          title = NULL,
                          text.size = 10,
                          text.width = 35, ...) {
  # data processing
  if (isS4(data)) {
    data <- data@result
  } else if (is.data.frame(data)) {
    data <- as.data.frame(data)
  } else {
    stop("The data format must be S4 object or data frame.", call. = FALSE)
  }
  # ★ 2026-12-31 修：缺列时间接崩在深处的 `Count not found`，报错不定位。
  #   显式校验必需列，缺哪列报哪列。
  need <- c("Description", "p.adjust", "Count", "BgRatio")
  miss <- setdiff(need, colnames(data))
  if (length(miss) > 0L) {
    stop("lollipop_plot: data is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  # ★ 2026-12-31 修：drop_na() 无列限定——任意辅助列为 NA 都会把整条通路
  #   静默删掉。限定为绘图必需列。
  data <- tidyr::drop_na(data, dplyr::any_of(need))
  # ★ 2026-12-31 修：top 截断前先按 p.adjust 升序（并列时 Count 大者优先），
  #   "top" 语义不随输入行序漂移。p.adjust=0 时钳到 double.xmin，防 log10
  #   色标 -Inf 静默丢点。
  data <- data[order(data$p.adjust, -data$Count), , drop = FALSE]
  data$p.adjust <- pmax(data$p.adjust, .Machine$double.xmin)
  data2 <- dplyr::mutate(data,
    richFactor = Count / as.numeric(sub(
      "/\\d+", "",
      BgRatio
    ))
  ) %>% dplyr::slice(1:top)
  data2$richFactor <- data2$richFactor %>% round(digits = 2)
  # ★ 2026-12-31 修：Description 撞名时 factor levels 重复会崩（同 bar_plot
  #   2026-12-31 修复），先按 Description 去重（data 已排序，保最显著一条）。
  data2 <- data2[!duplicated(data2$Description), , drop = FALSE]
  # ★ 2026-12-31 修：`reorder()` 写在 `aes()` 内 + 末尾 `scale_y_discrete()`
  #   —— 双 y 标度，后者可能被静默覆盖（同 bar_plot E4 注释记载的坑）。
  #   改为预处理 factor，保持单一标度。
  data2$Description <- factor(
    data2$Description,
    levels = rev(data2$Description[order(data2$richFactor)])
  )
  # ggplot2 plotting
  p <- ggplot(data2, aes(richFactor, Description)) +
    geom_segment(aes(xend = 0, yend = Description)) +
    geom_point(aes(color = p.adjust, size = Count)) +
    scale_color_gradientn(
      colours = RColorBrewer::brewer.pal(8, color),
      trans = "log10",
      guide = guide_colorbar(reverse = TRUE, order = 1)
    ) +
    scale_size_continuous(range = c(2, 10)) +
    theme_bw() +
    theme(
      axis.text.x = element_text(
        size = text.size,
        colour = "black",
        vjust = 1
      ),
      axis.text.y = element_text(
        size = text.size,
        colour = "black",
        hjust = 1
      )
    ) +
    theme(axis.title = element_text(
      margin = margin(10, 5, 0, 0),
      color = "black",
      size = text.size
    )) +
    xlab("Rich Factor") +
    ylab(NULL) +
    ggtitle(title) +
    scale_y_discrete(labels = function(x) str_wrap(x, width = text.width))
  return(p)
}
