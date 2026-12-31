#' Herb-ingredient-target-function enrichment analysis
#'
#' @param data data.frame
#' @param sankey.text.size Sankey diagram text size
#' @param sankey.x.axis.text.position Location of x-axis labels in sankey plot
#' @param sankey.x.axis.text.size Sankey diagram x-axis text size
#' @param molecule.lable "molecule" or ""molecule_id"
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
#' @importFrom ggplot2 scale_color_gradientn
#' @importFrom ggplot2 scale_size_continuous
#' @importFrom ggplot2 scale_y_discrete
#' @importFrom ggplot2 theme_bw
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 labs
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 ggtitle
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 scale_colour_distiller
#' @importFrom dplyr filter
#' @importFrom dplyr distinct
#' @importFrom dplyr select
#' @importFrom dplyr mutate
#' @importFrom dplyr arrange
#' @importFrom tidyr drop_na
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
#' # 可选：KEGG 需联网，数据不随包分发（见 inst/extdata/DATA-README.md）
#' # KK <- clusterProfiler::enrichKEGG(entrez, organism = "hsa")
#' KK <- res$wikipathways %>%
#'   dplyr::mutate(richFactor = Count / as.numeric(sub("/\\d+", "", BgRatio)))
#' path <- separate_rows(KK@result, geneID, sep = "/")
#' data_sankey <- left_join(xfbdf, path,
#'   by = c("target" = "geneID"),
#'   relationship = "many-to-many"
#' ) %>%
#'   dplyr::distinct() %>%
#'   tidyr::drop_na() %>%
#'   dplyr::slice_sample(n = 30) %>%
#'   as.data.frame()
#' tcm_sankey_dot(data_sankey)
#' }
tcm_sankey_dot <- function(data,
                           sankey.text.size = 3,
                           sankey.x.axis.text.position = 1,
                           sankey.x.axis.text.size = 12,
                           molecule.lable = "molecule",
                           dot.color = "RdBu",
                           dot.position = 6,
                           dot.lable = "Description",
                           dot.text.size = 12,
                           dot.scale = 0.72,
                           dot.x = 0.59,
                           dot.y = -0.173,
                           dot.width = 0.48,
                           dot.height = 1.33,
                           ...) {
  # ★ 2026-12-31 P2 结构收敛（boss go）：绘图/配色/主题/排版收敛到内部核心
  #   .sankey_dot_core（见 sankey-dot-core.R），本函数只做输入翻译——
  #   枚举守卫 + 数据整理 + 层序/标签列。历史缺陷（descreasing 拼写、
  #   随机配色、molecule 分支 NULL）随收敛只保留一份实现。
  dot.lable <- match.arg(dot.lable, c("ID", "Description"))
  molecule.lable <- match.arg(molecule.lable, c("molecule", "molecule_id"))

  # dot 图数据：p 越小越靠前（原 descreasing 拼写的意图修复随收敛内联）
  data3 <- data %>%
    dplyr::select("ID", "Description", "p.adjust", "Count", "richFactor") %>%
    dplyr::distinct() %>%
    dplyr::arrange(p.adjust)
  data3$richFactor <- data3$richFactor %>% round(digits = 2)

  # molecule 列存在且被选中才用之，否则回退 molecule_id（P0#9 修复语义）。
  # ★ 2026-12-31 锚点测试发现：此前 mol.col 判的是 select **之后**的
  #   data_sankey——molecule 列早被 select 丢弃，检查恒 FALSE，分支
  #   永远回退 molecule_id，molecule.lable="molecule" 形同虚设。
  #   改为先在原始 data 上判列，再按判得列 select。
  mol.col <- if (molecule.lable == "molecule" &&
                 "molecule" %in% colnames(data)) {
    "molecule"
  } else {
    "molecule_id"
  }
  data_sankey <- data %>%
    dplyr::arrange(richFactor) %>%
    dplyr::select(herb, dplyr::all_of(mol.col), target, dot.lable) %>%
    as.data.frame() %>%
    dplyr::distinct()

  id.col <- if (dot.lable == "ID") "ID" else "Description"
  # 节点层序 = 颜色分配顺序（与修复前各分支的 levels 顺序一致）
  level.order <- c(
    unique(data_sankey[[id.col]]),
    unique(data_sankey$target),
    unique(data_sankey[[mol.col]]),
    unique(data_sankey$herb)
  )

  .sankey_dot_core(
    flow_df = data_sankey,
    dot_df = data3,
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
