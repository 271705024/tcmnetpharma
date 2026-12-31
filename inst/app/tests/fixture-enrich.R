# ============================================================================
# fixture-enrich.R — GUI 测试共享的合成富集表夹具
#
# 为什么需要（2026-12-18 修复 test-adapter 报错）：
#   GUI 测试原先 `getExportedValue("tcmnetpharma", "kegg.filter")` 取富集数据，
#   但 `kegg.filter` / `KK` 等 KEGG 富集结果对象已于 2026-10-27 随 KEGG 数据
#   一并移除（KEGG 版权不可再分发，见 TCMNP-main/R/data.R:41-47）。
#   GUI 测试运行在 gui-app/tests/ 下，不经过 testthat，无法直接复用
#   TCMNP-main/tests/testthat/helper-enrich-fixture.R，故在此自建一份等价夹具。
#
#   富集图型测试只需「同形的富集表」，不需要真实通路内容 —— 用合成夹具。
#   本文件与 TCMNP-main/tests/testthat/helper-enrich-fixture.R 的
#   make_enrich_fixture() 逻辑一致（含 ONTOLOGY / richFactor 语义列），
#   若上游列集调整，需同步两份。
#
# 用法：source("fixture-enrich.R") 后调用 make_enrich_fixture()。
# ============================================================================

# 33 行的合成富集结果（GO 形制），列集覆盖：
#   ID, Description, GeneRatio, BgRatio, pvalue, p.adjust, qvalue,
#   geneID（"/" 分隔）, Count, ONTOLOGY（BP/CC/MF 三值）, richFactor
# 覆盖函数：bar_plot / bubble_plot（需 Count + p.adjust + BgRatio + Description）、
#           dock_plot（需 ID + pvalue 数值列）、pathway_cirplot。
make_enrich_fixture <- function() {
  set.seed(42)
  n_per <- 11L                                  # 11 × 3 = 33 行
  onto <- rep(c("BP", "CC", "MF"), each = n_per)
  n <- length(onto)
  genes <- sprintf("GENE%03d", seq_len(30))
  gene_id <- vapply(seq_len(n), function(i) {
    gr <- genes[((i * 2 - 1) %% 29) + c(0, 1, 2)]
    paste(gr, collapse = "/")
  }, character(1))
  data.frame(
    ONTOLOGY    = onto,
    ID          = sprintf("GO:%07d", 1:n),
    Description = sprintf("synthetic enrichment term number %02d", 1:n),
    GeneRatio   = paste0(3, "/", 20 + (1:n %% 15)),
    BgRatio     = paste0(50 + (1:n %% 30), "/", 2000 + (1:n %% 100)),
    pvalue      = round(stats::runif(n, 1e-6, 0.05), 6),
    p.adjust    = round(stats::runif(n, 1e-5, 0.2), 6),
    qvalue      = round(stats::runif(n, 1e-5, 0.25), 6),
    geneID      = gene_id,
    Count       = rep(c(3L, 4L, 5L, 6L), length.out = n),
    stringsAsFactors = FALSE
  )
}
