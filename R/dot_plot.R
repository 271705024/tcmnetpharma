#'  Bubble graphs showed the results of GO and KEGG analysis
#'
#' @param data R clusterprofiler package for KEGG or GO results
#' @param color color see "RColorBrewer::display.brewer.all()"
#' @param top number of categories to show
#' @param text.size text size
#' @param text.width y-axis label length
#' @param title  title
#' @param ... additional parameters
#'
#' @return dotplot
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 scale_color_gradientn
#' @importFrom ggplot2 scale_size_continuous
#' @importFrom ggplot2 scale_y_discrete
#' @importFrom ggplot2 theme_bw
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 xlab
#' @importFrom ggplot2 ylab
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 ggtitle
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 guide_colorbar
#' @importFrom dplyr mutate
#' @importFrom stats reorder
#' @importFrom RColorBrewer brewer.pal
#' @importFrom stringr str_wrap
#' @examples
#' \dontrun{
#' data(xfbdf, package = "tcmnetpharma")
#' # 富集结果：全部离线，无需 OrgDb 包
#' res <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human",
#'                   pvalueCutoff = 0.05, qvalueCutoff = 1)
#' BP <- res$go            # 等价 enrichGO(ont = "ALL")
#' KK <- res$wikipathways  # 通路维度（KEGG 的离线替代）
#' # 可选：KEGG 需联网，数据不随包分发（见 inst/extdata/DATA-README.md）
#' # KK <- clusterProfiler::enrichKEGG(entrez, organism = "hsa")
#' dot_plot(KK, title = "WikiPathways")
#' dot_plot(BP, title = "biological process")
#' }
dot_plot <- function(data,
                     color = "RdBu",
                     top = 15,
                     text.size = 10,
                     text.width = 35,
                     title = NULL, ...) {
  # Slice to the requested number of categories.
  #
  # ## ★ E2 修复（2026-09-21）：`top` 参数被静默忽略 → 图表退化
  # 根因 —— `top` 曾以 `ggplot(data2, showCategory = top, ...)` 形式转发，
  #   但 `showCategory` 并非 ggplot2 的合法参数。ggplot2 对未知参数**静默忽略**，
  #   因此切片从未发生、全部行次照画（实测：2,214 条 GO term 把 y 轴糊成黑块）。
  # 方案 —— 显式取前 `top` 行；与 `bubble_plot()` 既有的 `[1:top, ]` 行为对齐。
  # 回归锚点 —— `logs/errors-xuanfuhua-e2e-2026-09-21.md` §E2；
  #   验证见 `tests/xuanfuhua-2026-09-21/output`（4 张 top 驱动图均 rows=15）。
  if (isS4(data)) data <- data@result
  data <- as.data.frame(data)
  # ★ 2026-12-31 修：缺列时间接崩在深处的 `Count not found`，报错不定位。
  #   显式校验必需列，缺哪列报哪列。
  need <- c("Description", "p.adjust", "Count", "BgRatio")
  miss <- setdiff(need, colnames(data))
  if (length(miss) > 0L) {
    stop("data is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  # ★ 2026-12-31 修：top 截断前不排序——data.frame 输入按原始行序截前 N，
  #   "top 15" 语义随输入行序漂移（S4 输入侥幸正确）。先按 p.adjust 升序
  #   （并列时 Count 大者优先）再截断，与 bar_plot 的排序口径一致。
  data <- data[order(data$p.adjust, -data$Count), , drop = FALSE]
  if (!is.null(top) && is.finite(top) && top > 0 && nrow(data) > top) {
    data <- data[seq_len(top), , drop = FALSE]
  }
  # ★ 2026-12-31 修：p.adjust=0 时 log10 色标出 -Inf，点被静默丢。下限钳到
  #   double.xmin（同 enrich-barplot 的方案）。
  data$p.adjust <- pmax(data$p.adjust, .Machine$double.xmin)
  # Rich Factor
  data2 <- dplyr::mutate(data,
                         richFactor = Count / as.numeric(sub(
                           "/\\d+", "",
                           BgRatio
                         ))
  )
  # ★ 2026-12-31 修：Description 撞名时 factor levels 重复会崩（同 bar_plot
  #   2026-12-31 修复），先按 Description 去重（data 已排序，保最显著一条）。
  data2 <- data2[!duplicated(data2$Description), , drop = FALSE]
  # ★ 2026-12-31 修：`reorder()` 写在 `aes()` 内 + 末尾 `scale_y_discrete()`
  #   —— 双 y 标度，后者可能被静默覆盖（同 bar_plot E4 注释记载的坑）。
  #   改为预处理 factor，保持单一标度，顺序无歧义。
  data2$Description <- factor(
    data2$Description,
    levels = rev(data2$Description[order(data2$richFactor)])
  )
  # ggplot2 plotting
  p <- ggplot(data2, aes(richFactor, Description)) +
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
    ggtitle(title) +
    xlab("Rich Factor") +
    ylab(NULL) +
    scale_y_discrete(labels = function(x) str_wrap(x, width = text.width))
  return(p)
}
