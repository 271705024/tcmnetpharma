# ============================================================================
# 成分名别名层测试（P0，2026-09-28）
#
# 被测对象：gui-app/R/adapter.R 的
#   .tcmnp_alias_path() / .tcmnp_load_alias() / .tcmnp_apply_alias()
#
# 设计原则（铁律 28/32）：
#   * 不但要证明「能替换」，还要证明「不该替换时不替换」——
#     故每个断言配反例（T7 全 keep 表、T4 无命中等），避免"空表也全绿"。
#   * 不依赖网络与真实别名表内容：主干用临时 fixture；真表部分做成"存在才测"，
#     并对 GUI 实测确认会遇到的名字（Gbgb / Fa / Lax）做正例对照。
#
# 运行：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#   "D:/R/R-4.6.1/bin/Rscript.exe" "D:/update new R/gui-app/tests/test-alias.R"
# ============================================================================

options(warn = 1)

app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")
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
    cat(sprintf("[FAIL] %s  %s\n", name, detail))
  }
}

# --- 写一个带 UTF-8 BOM 的 CSV（复刻 Python 侧 utf-8-sig 的产物）-----------
mk_csv <- function(path, df, bom = TRUE) {
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  raw <- readBin(tmp, "raw", file.size(tmp))
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  if (bom) writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(raw, con)
  unlink(tmp)
  path
}

td <- file.path(tempdir(), "tcmnp_alias_test")
dir.create(td, showWarnings = FALSE, recursive = TRUE)

FIX_COLS <- c("raw_name", "kind", "n_rows", "key_type", "key", "pubchem_cid",
              "pubchem_title", "title_len", "n_components", "status", "action",
              "source", "note")

mk_fix <- function(path, action_last = "keep") {
  df <- data.frame(
    raw_name      = c("GBGB", "ZINC00394284", "Fa", "KEEPME"),
    kind          = c("A_abbr_le4", "C_extdb_id", "A_abbr_le4", "A_abbr_le4"),
    n_rows        = c(10L, 20L, 30L, 40L),
    key_type      = c("cid", "xref", "cid", ""),
    key           = c("111", "ZINC00394284", "222", ""),
    pubchem_cid   = c("111", "222", "222", ""),
    pubchem_title = c("Ginkgolide B", "Quercetin", "Formic acid", "Nope"),
    title_len     = c(12L, 9L, 11L, 4L),
    n_components  = c(1L, 1L, 1L, 1L),
    status        = c("ok", "ok", "ok", "no_key"),
    action        = c("replace", "replace", "replace", action_last),
    source        = c("local_backfill", "pubchem_pug_rest", "pubchem_pug_rest", "-"),
    note          = c("", "", "", "mol_dict no unique CID"),
    stringsAsFactors = FALSE
  )
  stopifnot(identical(names(df), FIX_COLS))
  mk_csv(path, df)
}

cat("\n=== 1. fixture：加载与 action 过滤 ===\n")
p1 <- mk_fix(file.path(td, "fix_normal.csv"))
Sys.setenv(TCMNP_ALIAS_CSV = p1)
# 必须清缓存：process 内缓存会让断言读到上一个 fixture
invisible(.tcmnp_load_alias(reload = TRUE))
a1 <- .tcmnp_load_alias()
check("fixture 加载为 named character", is.character(a1) && !is.null(names(a1)))
check("只收 action=replace 的行（keep 行被排除）",
      length(a1) == 3L && !("KEEPME" %in% names(a1)),
      sprintf("len=%d names=%s", length(a1), paste(names(a1), collapse = ",")))
check("映射值取 pubchem_title",
      identical(unname(a1[["GBGB"]]), "Ginkgolide B"),
      paste("got", unname(a1[["GBGB"]])))

cat("\n=== 2. fixture：替换行为 ===\n")
df <- data.frame(herb = c("mahuang", "mahuang", "zisu", "renshen"),
                 molecule_id = c("MOL009038", "MOL000001", "MOL000433", "MOL009039"),
                 molecule = c("GBGB", "Unrelatedname", "Fa", "ZINC00394284"),
                 target = c("T1", "T2", "T3", "T4"),
                 stringsAsFactors = FALSE)
ap <- .tcmnp_apply_alias(df)
check("替换命中数 = 3", ap$n == 3L, sprintf("n=%d", ap$n))
check("参与比对行数 = 4", ap$total == 4L, sprintf("total=%d", ap$total))
check("GBGB -> Ginkgolide B",
      identical(ap$df$molecule[1], "Ginkgolide B"), ap$df$molecule[1])
check("未命中的名字不被改动",
      identical(ap$df$molecule[2], "Unrelatedname"), ap$df$molecule[2])
check("ZINC00394284 -> Quercetin",
      identical(ap$df$molecule[4], "Quercetin"), ap$df$molecule[4])
check("其它列不受影响",
      identical(ap$df$molecule_id, df$molecule_id) && identical(ap$df$target, df$target))
check("行数不变", nrow(ap$df) == nrow(df))

cat("\n=== 2b. 反向映射（规范名 -> 源库写法，供输入侧使用）===\n")
Sys.setenv(TCMNP_ALIAS_CSV = p1)
invisible(.tcmnp_load_alias(reload = TRUE))
rev <- .tcmnp_alias_reverse(reload = TRUE)
check("rev 是 named character 且非空", is.character(rev) && length(rev) > 0L)
check("Ginkgolide B -> GBGB",
      identical(unname(rev[["Ginkgolide B"]]), "GBGB"),
      paste("got", unname(rev[["Ginkgolide B"]])))
check("keep 行的名字不进入 rev 值", !("KEEPME" %in% unname(rev)))
check("rev 长度 == 正向映射长度（一一对应）",
      length(rev) == length(.tcmnp_load_alias()),
      sprintf("rev=%d fwd=%d", length(rev), length(.tcmnp_load_alias())))

# 输入侧映射函数（server.R 用它把用户输入的规范名翻回源库写法）
mi1 <- .tcmnp_alias_map_input(c("Ginkgolide B", "Gbgb", "Aspirin"))
check("输入侧：规范名被翻回源库写法（fixture 的 raw_name 为 GBGB）",
      identical(mi1[1], "GBGB"), mi1[1])
check("输入侧：已是源库写法的原样返回（不双重映射）",
      identical(mi1[2], "Gbgb"), mi1[2])
check("输入侧：库里没有的名字原样返回",
      identical(mi1[3], "Aspirin"), mi1[3])
check("输入侧：长度不变", length(mi1) == 3L)
check("输入侧：空输入不报错",
      identical(.tcmnp_alias_map_input(character(0)), character(0)))

cat("\n=== 3. 边界：不该崩的输入 ===\n")
e1 <- .tcmnp_apply_alias(data.frame(molecule = character(0)))
check("0 行 df -> n=0 不报错", identical(e1$n, 0L) && nrow(e1$df) == 0L)
e2 <- .tcmnp_apply_alias(data.frame(x = 1:3))
check("缺 molecule_id 列 -> n=0 不报错", identical(e2$n, 0L))
e3 <- .tcmnp_apply_alias(NULL)
check("NULL -> n=0 不报错", identical(e3$n, 0L) && is.null(e3$df))
e4 <- .tcmnp_apply_alias(data.frame(molecule = c(NA, "GBGB"), stringsAsFactors = FALSE))
check("含 NA 行不崩且只替换命中行", e4$n == 1L, sprintf("n=%d", e4$n))

cat("\n=== 4. 反例（鉴别力）：全 keep 的表必须不产生任何替换 ===\n")
p2 <- mk_fix(file.path(td, "fix_allkeep.csv"), action_last = "keep")
df2 <- read.csv(p2, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM",
                check.names = FALSE)
df2$action <- "keep"
p2b <- mk_csv(file.path(td, "fix_allkeep2.csv"), df2)
Sys.setenv(TCMNP_ALIAS_CSV = p2b)
invisible(.tcmnp_load_alias(reload = TRUE))
a2 <- .tcmnp_load_alias()
check("全 keep 表 -> 映射为空（证明 T1 的过滤断言有鉴别力）",
      length(a2) == 0L, sprintf("len=%d", length(a2)))
ap2 <- .tcmnp_apply_alias(df)
check("全 keep 表 -> 一行都不替换", ap2$n == 0L && identical(ap2$df$molecule, df$molecule))

cat("\n=== 5. 反例：无 BOM 的 CSV 也要能读（否则偶发失败会被误判为数据问题）===\n")
p3 <- mk_csv(file.path(td, "fix_nobom.csv"), read.csv(p1, stringsAsFactors = FALSE,
                                                      fileEncoding = "UTF-8-BOM",
                                                      check.names = FALSE), bom = FALSE)
Sys.setenv(TCMNP_ALIAS_CSV = p3)
invisible(.tcmnp_load_alias(reload = TRUE))
a3 <- .tcmnp_load_alias()
check("无 BOM 时仍能解析出 3 条映射", length(a3) == 3L, sprintf("len=%d", length(a3)))

cat("\n=== 6. 真实别名表（存在才测）===\n")
Sys.unsetenv("TCMNP_ALIAS_CSV")
invisible(.tcmnp_load_alias(reload = TRUE))
real_path <- .tcmnp_alias_path()
if (is.na(real_path)) {
  cat("[SKIP] 真表不在候选路径内（尚未生成或未随构建拷入）\n")
} else {
  cat(sprintf("       真表路径: %s\n", real_path))
  real <- .tcmnp_load_alias()
  # ⚠️ 必须断言**数量级**而不是"非空"：2026-09-28 踩过 `fileEncoding="UTF-8-BOM"`
  #    经 iconv 转码失败 → R 只发 warning 便静默截断，1,168 行只读出 **3** 行；
  #    "非空"照样是绿的，但替换无声失效。弱断言 = 假通过（铁律 28）。
  check("真表映射数 > 900（防静默截断，弱断言抓不住）",
        length(real) > 900L, sprintf("len=%d", length(real)))
  check("真表键无重复、无空名",
        !any(duplicated(names(real))) && all(nzchar(names(real))))
  check("真表值无空串", all(nzchar(unname(real))))
  # 正例对照：GUI 实测确认会被用户看到的名字。
  # ⚠️ 口径：查的是**别名表里存在该行**（不论 action），不是"在 replace 映射里"——
  #    `Fa` 的 PubChem Title 是 "CID 6037" 占位符 → 被守卫降级为 keep，
  #    但它在表里仍有一行（且产物校验器 H 段也是按"行存在"判定的）。
  csvt <- .tcmnp_read_alias_csv(real_path)
  for (nm in c("Gbgb", "Fa", "Lax")) {
    row <- csvt[!is.na(csvt$raw_name) & csvt$raw_name == nm, , drop = FALSE]
    check(sprintf("真表含 %s 行（GUI 实测会碰到）", nm), nrow(row) == 1L,
          sprintf("nrow=%d", nrow(row)))
    if (nrow(row) == 1L) {
      cat(sprintf("       %s | action=%-7s | %s\n", nm, row$action[1],
                  substr(ifelse(nzchar(row$pubchem_title[1]), row$pubchem_title[1], "(空)"), 1, 52)))
    }
  }
  # `Gbgb` 必须是 replace（它的 Title 是真实化合物名）—— 防守卫过度收紧
  g_row <- csvt[!is.na(csvt$raw_name) & csvt$raw_name == "Gbgb", , drop = FALSE]
  check("Gbgb 的 action 必须是 replace（守卫未过度收紧）",
        nrow(g_row) == 1L && identical(g_row$action[1], "replace"))
}

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) {
  cat("ALIAS_TEST_FAIL\n")
  cat("RC_INTENT=1\n")
  quit(status = 1)
}
cat("ALIAS_TEST_ALL_PASS\n")
cat("RC_INTENT=0\n")
