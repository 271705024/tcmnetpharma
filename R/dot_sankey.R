#' sankey and dot graphs showed the results of GO and KEGG analysis
#'
#' @param data the results after KEGG/GO analysis
#' @param top according to the order of p adjust value from small to large
#' the number of categories to show
#' @param sankey.text.size Sankey diagram text size
#' @param sankey.x.axis.text.position Location of x-axis labels in sankey plot
#' @param sankey.x.axis.text.size Sankey diagram x-axis text size
#' @param dot.color dotplot color: see "RColorBrewer::display.brewer.all()"
#' @param dot.position dotplot position
#' @param dot.lable "ID" or "Description"
#' @param dot.text.size dotplot text size
#' @param dot.scale dotplot scale
#' @param dot.x dotplot horizontal position
#' @param dot.y dotplot up and down position
#' @param dot.width dotplot width
#' @param dot.height dotplot height
#' @param ... additional parameters
#'
#' @return figure
#' @export
#'
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 scale_colour_distiller
#' @importFrom ggplot2 scale_size_continuous
#' @importFrom ggplot2 scale_y_discrete
#' @importFrom ggplot2 theme_bw
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 labs
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 ggtitle
#' @importFrom ggplot2 element_text
#' @importFrom dplyr slice
#' @importFrom dplyr distinct
#' @importFrom dplyr select
#' @importFrom dplyr mutate
#' @importFrom dplyr arrange
#' @importFrom ggsankey make_long
#' @importFrom ggsankey geom_sankey
#' @importFrom ggsankey geom_sankey_text
#' @importFrom ggsankey theme_sankey
#' @importFrom cols4all c4a
#' @importFrom cowplot ggdraw
#' @importFrom cowplot draw_plot
#' @importFrom stats reorder
#' @examples
#' \dontrun{
#' data(xfbdf, package = "tcmnetpharma")
#' library(tidyverse)
#' # 富集结果：全部离线，无需 OrgDb 包
#' res <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human",
#'                   pvalueCutoff = 0.05, qvalueCutoff = 1)
#' KK <- res$wikipathways  # 通路维度（KEGG 的离线替代）
#' # 可选：KEGG 需联网，数据不随包分发（见 inst/extdata/DATA-README.md）
#' # KK <- clusterProfiler::enrichKEGG(entrez, organism = "hsa")
#' dot_sankey(KK)
#' }
dot_sankey <- function(data,
                       top = 8,
                       sankey.text.size = 3,
                       sankey.x.axis.text.position = 1,
                       sankey.x.axis.text.size = 12,
                       dot.color = "RdBu",
                       dot.position = 8,
                       dot.lable = "Description",
                       dot.text.size = 12,
                       dot.scale = 0.9,
                       dot.x = 0.45,
                       dot.y = 0.17,
                       dot.width = 0.5,
                       dot.height = 0.63,
                       ...) {
  # ★ 2026-12-31 P2 结构收敛（boss go）：绘图/配色/主题/排版收敛到内部核心
  #   .sankey_dot_core（见 sankey-dot-core.R），本函数只做输入翻译——
  #   输入校验 + top 截断 + geneID 拆行 + 层序/标签列。
  dot.lable <- match.arg(dot.lable, c("ID", "Description"))

  # 输入校验与清洗（P1#14/#18 修复语义随收敛保留）
  need <- c("ID", "Description", "geneID", "p.adjust", "Count", "BgRatio")
  if (isS4(data)) {
    data <- data@result
  } else if (is.data.frame(data)) {
    data <- as.data.frame(data)
  } else {
    stop("The data format must be S4 object or data frame.", call. = FALSE)
  }
  miss <- setdiff(need, colnames(data))
  if (length(miss) > 0L) {
    stop("dot_sankey: data is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  data <- tidyr::drop_na(data, dplyr::any_of(need))

  # dot 图数据：top 截断后按 richFactor 降序
  data_dot <- data %>%
    dplyr::slice(1:top) %>%
    tidyr::drop_na(dplyr::any_of(need)) %>%
    dplyr::mutate(richFactor = Count / as.numeric(sub("/\\d+", "", BgRatio))) %>%
    dplyr::arrange(dplyr::desc(richFactor)) %>%
    dplyr::select("ID", "Description", "p.adjust", "Count", "richFactor")
  data_dot$richFactor <- data_dot$richFactor %>% round(digits = 2)

  # 流程层数据（make_long 层顺序 = 列顺序：geneID → 通路标签）
  data_sankey <- data %>%
    dplyr::slice(1:top) %>%
    dplyr::mutate(richFactor = Count / as.numeric(sub("/\\d+", "", BgRatio))) %>%
    dplyr::arrange(dplyr::desc(richFactor)) %>%
    dplyr::select(geneID, dot.lable) %>%
    tidyr::separate_rows(geneID, sep = "/") %>%
    as.data.frame() %>%
    dplyr::distinct()

  # 节点层序 = 颜色分配顺序（与修复前 levels 顺序一致：标签层在前，基因层在后）
  id.col <- dot.lable
  level.order <- c(
    unique(data_sankey[[id.col]]),
    unique(data_sankey$geneID)
  )

  .sankey_dot_core(
    flow_df = data_sankey,
    dot_df = data_dot,
    label.col = id.col,
    level.order = level.order,
    flow.geom = "sankey",
    flow.text.size = sankey.text.size,
    x.axis.text.position = sankey.x.axis.text.position,
    x.axis.text.size = sankey.x.axis.text.size,
    dot.color = dot.color,
    dot.position = dot.position,
    dot.text.size = dot.text.size,
    dot.scale = dot.scale,
    dot.x = dot.x,
    dot.y = dot.y,
    dot.width = dot.width,
    dot.height = dot.height
  )
}
