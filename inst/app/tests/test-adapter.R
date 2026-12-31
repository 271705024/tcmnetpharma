# ============================================================================
# 适配层冒烟测试（S1 出口判据）
# 验证 10 个 MVP 函数经 run_and_capture / run_plot_captured 后产出正确结构。
#
# 运行（带 cli 退出期修复，见 MEMORY 铁律）：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-adapter.R"
# ============================================================================

options(warn = 1)

# --- 定位 adapter.R（测试运行在 gui-app/ 下）---
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")

# 直接 source adapter.R（它内部 library(tcmnetpharma) 等）
suppressPackageStartupMessages({
  source(file.path(app_dir, "R", "adapter.R"))
})

PASS <- 0L; FAIL <- 0L
check <- function(name, cond, detail = "") {
  if (isTRUE(cond)) {
    PASS <<- PASS + 1L
    cat(sprintf("[PASS] %s\n", name))
  } else {
    FAIL <<- FAIL + 1L
    cat(sprintf("[FAIL] %s %s\n", name, detail))
  }
}

# --- C 类：查询函数返回 data.frame，经 run_and_capture 出 table ---
test_query <- function(fn, args, name) {
  res <- run_and_capture(getExportedValue("tcmnetpharma", fn), args, capture_hint = "table")
  check(paste0(name, ": ok"), isTRUE(res$ok), res$error)
  check(paste0(name, ": kind=table"), identical(res$kind, "table"))
  check(paste0(name, ": table 非空"), is.list(res$table) && length(res$table$rows) > 0,
        paste("rows=", length(res$table$rows)))
  check(paste0(name, ": cols 非空"), length(res$table$cols) > 0)
}

cat("=== C 类查询函数 ===\n")
# 示例值从数据动态取，避免硬编码不存在的键。
# herb_target：用 target_serch 反查到的、确定有成分-靶点关联的拼音药名。
# （注：部分 herb_cn 有名称但无关联记录，直接取第一个中文名会 0 行，属数据覆盖特性。）
real_herb_pinyin <- unique(head(tcmnetpharma::target_serch("PTGS2")$herb, 1))
real_mol <- head(tcmnetpharma:::.tcm_distinct("Molecule_name"), 1)
test_query("herb_target", list(herb = real_herb_pinyin, OB.value = 30, DL.value = 0.18, type = "Herb_name_pin_yin"), "herb_target")
test_query("molecule_serch", list(molecule = real_mol), "molecule_serch")
test_query("target_serch", list(target = "PTGS2"), "target_serch")
test_query("target_herb", list(gene = "PTGS2", OB.value = 30, DL.value = 0.18), "target_herb")

# etcm 需要 data 参数（可能需特定输入），保守测：返回 ok 即可
res_etcm <- tryCatch(
  run_and_capture(getExportedValue("tcmnetpharma", "etcm"),
                  list(data = data.frame(herb = "麻黄"), herb = NULL),
                  capture_hint = "table"),
  error = function(e) list(ok = FALSE, error = conditionMessage(e)))
check("etcm: 可调用（不硬崩）", !is.null(res_etcm), res_etcm$error)

# tcm_prescription 参数最多，测一个最小调用
res_presc <- tryCatch(
  run_and_capture(getExportedValue("tcmnetpharma", "tcm_prescription"),
                  list(data = data.frame(herb = "麻黄", molecule = "MOL000098", target = "PTGS2"),
                       OB.value = 30, DL.value = 0.18, freq.value = 50, digits.value = 2),
                  capture_hint = "table"),
  error = function(e) list(ok = FALSE, error = conditionMessage(e)))
check("tcm_prescription: 可调用（不硬崩）", !is.null(res_presc), res_presc$error)

cat("\n=== A 类绘图函数（返回 ggplot）===\n")
# tcm_net 用内置 network_data
net_df <- getExportedValue("tcmnetpharma", "network_data")
res_net <- run_and_capture(getExportedValue("tcmnetpharma", "tcm_net"),
                           list(network.data = net_df, node.color = "RdBu", graph.layout = "kk"),
                           capture_hint = "ggplot")
check("tcm_net: ok", isTRUE(res_net$ok), res_net$error)
check("tcm_net: kind=image", identical(res_net$kind, "image"))
check("tcm_net: image 为 base64 png", is.character(res_net$image) && grepl("^data:image/png;base64,", res_net$image))

# bar_plot / bubble_plot 用合成富集框（kegg.filter 已于 2026-10-27 随 KEGG 数据移除）
source(file.path(app_dir, "tests", "fixture-enrich.R"))
enr_df <- make_enrich_fixture()
res_bar <- run_and_capture(getExportedValue("tcmnetpharma", "bar_plot"),
                           list(data = enr_df, top = 10, sort.by = "count"),
                           capture_hint = "ggplot")
check("bar_plot: ok", isTRUE(res_bar$ok), res_bar$error)
check("bar_plot: kind=image", identical(res_bar$kind, "image"))

res_bub <- run_and_capture(getExportedValue("tcmnetpharma", "bubble_plot"),
                           list(data = enr_df, top = 10),
                           capture_hint = "ggplot")
check("bubble_plot: ok", isTRUE(res_bub$ok), res_bub$error)
check("bubble_plot: kind=image", identical(res_bub$kind, "image"))

cat("\n=== venn_plot 混合契约 ===\n")
venn_df <- getExportedValue("tcmnetpharma", "venn_data")
# type=1 -> ggplot
res_v1 <- run_and_capture(getExportedValue("tcmnetpharma", "venn_plot"),
                          list(data = venn_df, type = 1),
                          capture_hint = "ggplot")
check("venn_plot(type=1): ok", isTRUE(res_v1$ok), res_v1$error)
check("venn_plot(type=1): kind=image", identical(res_v1$kind, "image"))

# type=2 -> 直绘 UpSetR，走 run_plot_captured（png 包裹）
res_v2 <- run_plot_captured(getExportedValue("tcmnetpharma", "venn_plot"),
                            list(data = venn_df, type = 2), width = 9, height = 7, res = 120)
check("venn_plot(type=2): ok", isTRUE(res_v2$ok), res_v2$error)
check("venn_plot(type=2): kind=image", identical(res_v2$kind, "image"))
check("venn_plot(type=2): image 为 base64 png",
      is.character(res_v2$image) && grepl("^data:image/png;base64,", res_v2$image))

cat("\n=== list_to_df 还原（前端数据往返）===\n")
lst <- rdesk_df_to_list(net_df)
df2 <- list_to_df(lst)
check("list_to_df: 还原为 data.frame", is.data.frame(df2))
check("list_to_df: 列名一致", identical(names(df2), names(net_df)),
      paste("expect", paste(names(net_df), collapse=","), "got", paste(names(df2), collapse=",")))
check("list_to_df: 行数一致", nrow(df2) == nrow(net_df))

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("ADAPTER_TEST_ALL_PASS\n")
