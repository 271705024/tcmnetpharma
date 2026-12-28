# ===========================================================================
# bug 1228 回归测试（2026-12-28，新环境测试员反馈 11 项缺陷）
# 逐批追加：P0 → BUG-01/同源 mol_indication、BUG-02 拼音归一化
# ===========================================================================

.tdb_sql_contains    <- get(".tcm_sql_contains",    envir = asNamespace("tcmnetpharma"))
.tdb_norm_herb_input <- get(".tcm_norm_herb_input", envir = asNamespace("tcmnetpharma"))

test_that("BUG-01: 多值 contains 逐值生成 OR，不把逗号列表塞进单个函数", {
  sql <- .tdb_sql_contains("lower(disease_name)", c("thalassemia", "asthma"))
  expect_identical(sql,
    "(contains(lower(disease_name), 'thalassemia') OR contains(lower(disease_name), 'asthma'))")
  expect_identical(.tdb_sql_contains("lower(disease_name)", character()), "FALSE")
})

test_that("BUG-01: 三个疾病导出函数多值 contains 均不报 Binder Error", {
  one <- disease_serch("thalassemia", type = "disease_name", match = "contains")
  two <- disease_serch("asthma", type = "disease_name", match = "contains")
  both <- disease_serch(c("thalassemia", "asthma"), type = "disease_name", match = "contains")
  expect_gt(nrow(both), 0L)
  expect_true(all(unique(c(one$disease_id, two$disease_id)) %in% both$disease_id))

  dt <- disease_target(c("thalassemia", "asthma"), type = "disease_name", match = "contains")
  expect_gt(nrow(dt), 0L)
  expect_true(all(c("disease_id", "target_symbol") %in% names(dt)))

  hit <- suppressWarnings(
    tcm_intersect_target("麻黄", c("thalassemia", "asthma"), match = "contains")
  )
  expect_true(is.data.frame(hit))
})

test_that("BUG-01b: mol_indication 多值 contains 不再生成非法 SQL", {
  a <- mol_indication("aspirin", match = "contains")
  b <- mol_indication("ibuprofen", match = "contains")
  both <- mol_indication(c("aspirin", "ibuprofen"), match = "contains")
  expect_gt(nrow(both), 0L)
  expect_true(all(unique(c(a$mol_chembl_id, b$mol_chembl_id)) %in% both$mol_chembl_id))
})

test_that("BUG-02: 拼音输入去空格归一化，带空格与连写等价", {
  expect_identical(.tdb_norm_herb_input("ma huang", "Herb_name_pin_yin"), "mahuang")
  expect_identical(.tdb_norm_herb_input("ma huang", "Herb_cn_name"), "ma huang")

  joined <- suppressWarnings(herb_target(c("mahuang", "kuxingren"),
                                         type = "Herb_name_pin_yin"))
  spaced <- suppressWarnings(herb_target(c("ma huang", "ku xing ren"),
                                         type = "Herb_name_pin_yin"))
  expect_gt(nrow(joined), 0L)
  expect_identical(nrow(spaced), nrow(joined))
  expect_identical(spaced, joined)

  r_spaced <- suppressWarnings(herb_target("ma huang", type = "Herb_name_pin_yin",
                                           resolve_herb = TRUE))
  r_joined <- suppressWarnings(herb_target("mahuang", type = "Herb_name_pin_yin",
                                           resolve_herb = TRUE))
  expect_gt(nrow(r_spaced), 0L)
  expect_identical(r_spaced, r_joined)
})

test_that("BUG-03: herb_target(type=) 非法值明确报错而非静默降级", {
  expect_error(herb_target("麻黄", type = "herb_id"), "'arg' should be one of")
  expect_error(herb_target("麻黄", type = "unknown"), "'arg' should be one of")
})

test_that("BUG-05 / NEW-03: 四个查询函数零结果列契约与有结果一致", {
  base4 <- c("herb", "molecule_id", "molecule", "target")
  trust <- c("qc_level", "qc_level_reason", "cas_verified",
             "latin_name_std", "latin_match_status")

  e1 <- suppressWarnings(herb_target("__NO_SUCH_HERB__", resolve_herb = TRUE,
                                     with_trust = TRUE))
  expect_equal(nrow(e1), 0L)
  expect_named(e1, c(base4, "adme", "herb_id", trust))
  n1 <- suppressWarnings(herb_target("厚朴", resolve_herb = TRUE, with_trust = TRUE))
  expect_named(e1, names(n1))

  e2 <- suppressWarnings(target_herb("__NO_SUCH_GENE__", resolve_herb = TRUE,
                                     with_trust = TRUE))
  expect_equal(nrow(e2), 0L)
  expect_named(e2, c(base4, "adme", "herb_id", trust))

  e3 <- suppressWarnings(molecule_serch("__NO_SUCH_MOL__", resolve_herb = TRUE,
                                        with_trust = TRUE))
  expect_equal(nrow(e3), 0L)
  expect_named(e3, c(base4, "herb_id", trust))

  e4 <- suppressWarnings(target_serch("__NO_SUCH_GENE__", resolve_herb = TRUE,
                                      with_trust = TRUE))
  expect_equal(nrow(e4), 0L)
  expect_named(e4, c(base4, "herb_id", trust))
})

test_that("NEW-01: include_missing=FALSE 不再被 ... 静默吞掉", {
  loose <- suppressWarnings(herb_target("麻黄"))
  strict <- suppressWarnings(herb_target("麻黄", include_missing = FALSE))
  expect_gt(nrow(loose), nrow(strict))
  expect_equal(sum(strict$adme == "no_adme"), 0L)
  expect_gt(sum(loose$adme == "no_adme"), 0L)
})

test_that("BUG-04: tcm_net 的 style 仅 4 种，与 QUICKSTART 12 组合口径一致", {
  expect_identical(eval(formals(tcm_net)$style),
                   c("default", "journal", "cytoscape", "presentation"))
})

test_that("BUG-10: DuckDB 临时目录提示不再刷屏", {
  msg <- capture.output(
    suppressMessages(invisible(herb_target("麻黄"))),
    type = "message"
  )
  expect_false(any(grepl("keeps downloaded extensions", msg)))
})

test_that("BUG-11: tcm_net 空数据框返回空图且无警告/格式错误", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- expect_no_warning(
    tcm_net(data.frame(herb = character(), molecule = character(),
                       target = character()))
  )
  expect_s3_class(p, "ggplot")
  expect_equal(attr(p, "cap_report")$shown_nodes, 0L)
})

test_that("OBS-01: 非法 ID 以 warning 抛出，可被编程捕获", {
  expect_warning(disease_serch("C1234' OR 1=1", type = "umls_id"),
                 "not valid IDs")
})
