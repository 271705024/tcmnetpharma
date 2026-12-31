#' Sankey and dot graphs showed the results
#' after KEGG/GO screening of pathways and genes
#'
#' @param data data.frame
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
#' @import dplyr
#' @import ggplot2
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
#' res <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human",
#'                   pvalueCutoff = 0.05, qvalueCutoff = 1)
#' dot_sankey2(res$wikipathways@result)
#' # KEGG：接口内置、数据不随包分发（运行时联网抓取，缓存 30 天）
#' # res2 <- tcm_enrich(unique(xfbdf$target), keytype = "SYMBOL", species = "human", ont = "KEGG")
#' # dot_sankey2(res2$kegg@result)
#' }
dot_sankey2 <- function(data,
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
  #   data.frame 输入的校验 + geneID 拆行 + 层序/标签列。
  dot.lable <- match.arg(dot.lable, c("ID", "Description"))

  # 输入校验（P1#14 修复语义随收敛保留；本函数无 S4 分支，原样为 data.frame）
  if (!is.data.frame(data)) {
    stop("dot_sankey2: `data` must be a data.frame.", call. = FALSE)
  }
  data <- as.data.frame(data)
  need <- c("ID", "Description", "geneID", "p.adjust", "Count", "BgRatio")
  miss <- setdiff(need, colnames(data))
  if (length(miss) > 0L) {
    stop("dot_sankey2: data is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  data <- tidyr::drop_na(data, dplyr::any_of(need))

  # dot 图数据：按 richFactor 降序
  data_dot <- data %>%
    mutate(., richFactor = Count / as.numeric(sub("/\\d+", "", BgRatio))) %>%
    dplyr::arrange(dplyr::desc(richFactor)) %>%
    dplyr::select("ID", "Description", "p.adjust", "Count", "richFactor")
  data_dot$richFactor <- data_dot$richFactor %>% round(., 2)

  # 流程层数据（make_long 层顺序 = 列顺序：geneID → 通路标签）
  data_sankey <- data %>%
    mutate(richFactor = Count / as.numeric(sub("/\\d+", "", BgRatio))) %>%
    dplyr::arrange(dplyr::desc(richFactor)) %>%
    dplyr::select(geneID, dot.lable) %>%
    tidyr::separate_rows(geneID, sep = "/") %>%
    as.data.frame() %>%
    distinct()

  # 节点层序 = 颜色分配顺序（标签层在前，基因层在后）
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
