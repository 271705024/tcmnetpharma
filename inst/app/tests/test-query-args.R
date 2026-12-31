# ============================================================================
# 查询入参归一化自测 (gui-app/tests/test-query-args.R)
#
# 背景（2026-09-28）：用户报「查询无返回」。实测根因之一是**键格式不匹配**：
#   数据里 Herb_name_pin_yin 无空格且小写（mahuang），而文档示例写 "ma huang"；
#   Molecule_name 首字母大写（Quercetin），用户输入小写 quercetin。
#   DuckDB 的 IN 是精确比较 → 全 miss。
# 本测试同时覆盖：纯函数（.norm_pinyin）、需数据的解析（.resolve_ci）、
# 以及**端到端**（归一化后真实查询必须真的有结果）。
#
# 用法（必须带 cli-exit-fix，否则退出期 exit 139 —— 铁律 5）：
#   R_PROFILE_USER="D:/update new R/tools/cli-exit-fix.R" \
#     Rscript gui-app/tests/test-query-args.R
# ============================================================================

PROJ <- "D:/update new R"
source(file.path(PROJ, "gui-app", "R", "log.R"))
source(file.path(PROJ, "gui-app", "R", "query-args.R"))
suppressPackageStartupMessages(library(tcmnetpharma))

PASS <- 0L
FAIL <- 0L
ok <- function(cond, name) {
  if (isTRUE(cond)) { PASS <<- PASS + 1L; cat(sprintf("  PASS %s\n", name)) }
  else              { FAIL <<- FAIL + 1L; cat(sprintf("  FAIL %s\n", name)) }
}
eq <- function(a, b, name) {
  ok(identical(a, b), sprintf("%s  [实得 %s | 期望 %s]",
                              name, paste(a, collapse = ","), paste(b, collapse = ",")))
}

CAT <- paste0  # 便于阅读

cat("=== 查询入参归一化自测 ===\n\n")

# ---------------- 1) .norm_pinyin（纯函数） -------------------------------
cat("--- 1) 拼音归一化 ---\n")
eq(.norm_pinyin("ma huang"), "mahuang", "T1 去空格")
eq(.norm_pinyin(c("Ma Huang", "ku xing ren")), c("mahuang", "kuxingren"), "T2 多词 + 转小写")
eq(.norm_pinyin(c("", "   ", "\u9ebb\u9ec4")), "\u9ebb\u9ec4", "T3 drop blank items, keep CJK intact")
eq(.norm_pinyin("  mahUang "), "mahuang", "T4 首尾空白")

# ---------------- 2) .resolve_ci（需真实数据） ----------------------------
cat("\n--- 2) 大小写不敏感解析（真实数据）---\n")
eq(.resolve_ci("Molecule_name", "quercetin"), "Quercetin", "T5 分子名 → 规范值 Quercetin")
eq(.resolve_ci("Target", "ptgs2"), "PTGS2", "T6 靶点 → 规范值 PTGS2")
eq(.resolve_ci("Herb_name_pin_yin", "mahuang"), "mahuang", "T7 精确命中原值不变")
ok(length(.resolve_ci("Molecule_name", "\u4e0d\u5b58\u5728zZz")) == 0L,
   "T8 不存在的值 → 返回空（不得伪造命中）")

# ---------------- 3) .suggest_like ----------------------------------------
cat("\n--- 3) 模糊候选 ---\n")
s <- .suggest_like("Herb_name_pin_yin", "mahuang")
ok("mahuang" %in% s, "T9 候选含 mahuang")
ok(length(s) <= 8L, "T10 候选数 ≤ 8")

# ---------------- 4) normalize_query_args ---------------------------------
cat("\n--- 4) 入参归一化 ---\n")
r1 <- normalize_query_args("herb_target",
                           list(herb = "ma huang", type = "Herb_name_pin_yin",
                                OB.value = "30", DL.value = "0.18"))
eq(r1$args$herb, "mahuang", "T11 herb_target 拼音归一化")
ok(is.numeric(r1$args$OB.value) && r1$args$OB.value == 30, "T12 OB 字符 → 数值")
eq(r1$args$type, "Herb_name_pin_yin", "T13 type 保留")
ok(length(r1$warn) >= 1L, "T14 归一化时给出提示（不静默）")

r2 <- normalize_query_args("herb_target",
                           list(herb = " \u9ebb\u9ec4 ", type = "Herb_cn_name"))
eq(r2$args$herb, "\u9ebb\u9ec4", "T15 CJK name only trimmed, not rewritten")
eq(r2$args$OB.value, 30, "T16 OB 缺省 → 30")
eq(r2$args$DL.value, 0.18, "T17 DL 缺省 → 0.18")

r3 <- normalize_query_args("molecule_serch", list(molecule = "quercetin"))
eq(r3$args$molecule, "Quercetin", "T18 molecule_serch 解析为规范值")

r4 <- normalize_query_args("target_serch", list(target = c("ptgs2", "JUN")))
ok(all(c("PTGS2", "JUN") %in% r4$args$target), "T19 target_serch 解析（含已规范值）")

# ---------------- 5) 端到端：归一化后真实查询必须真有结果 -------------------
cat("\n--- 5) 端到端（用户原样输入 → 归一化 → 真实查询）---\n")
n1 <- tryCatch(nrow(herb_target(r1$args$herb, type = r1$args$type,
                               OB.value = r1$args$OB.value, DL.value = r1$args$DL.value)),
               error = function(e) -1L)
ok(n1 > 0, sprintf("T20 herb_target('ma huang') 归一化后有结果（%d 行）", n1))

n2 <- tryCatch(nrow(molecule_serch(r3$args$molecule)), error = function(e) -1L)
ok(n2 > 0, sprintf("T21 molecule_serch('quercetin') 解析后有结果（%d 行）", n2))

n3 <- tryCatch(nrow(target_serch(r4$args$target)), error = function(e) -1L)
ok(n3 > 0, sprintf("T22 target_serch(c('ptgs2','JUN')) 有结果（%d 行）", n3))

# ---------------- 6) 候选排序必须确定（flaky 回归）-------------------------
# 背景：2026-09-28 本文件连跑 3 次出现 1 次 T9 FAIL。根因是 .tcm_distinct()
#   是 `SELECT DISTINCT ... WHERE ...`（原无 ORDER BY）→ DuckDB 并行扫描行序
#   不确定 → .suggest_like() 的 head(hit, n) 每次挑到不同子集，**精确匹配可能
#   被挤出前 8**（用户最需要的那个候选反而看不到）。
# 证伪手法：把「同一集合」按不同随机顺序喂进去，结果必须逐字节一致。
#   —— 旧实现（直接 head）在此必然 FAIL；新实现（分层 + radix 排序）必 PASS。
cat("\n--- 6) 候选排序确定性（对抗 flaky）---\n")

suggest_with <- function(vals) {
  orig <- .tcm_col_values
  assign(".tcm_col_values", local({ v <- vals; function(col) v }), envir = globalenv())
  on.exit(assign(".tcm_col_values", orig, envir = globalenv()), add = TRUE)
  .suggest_like("Herb_name_pin_yin", "mahuang")
}

# 缓存里已有的完整集合（去重后打乱，模拟不同行序）
base_set <- unique(.tcm_col_values("Herb_name_pin_yin"))
set.seed(20260928)
runs <- lapply(1:5, function(i) suggest_with(sample(base_set)))
same <- all(vapply(runs, function(r) identical(r, runs[[1]]), logical(1)))
ok(same, "T23 打乱输入 5 次 → 候选完全一致（原 head() 实现必 FAIL）")
ok(length(runs[[1]]) > 0L && identical(runs[[1]][1], "mahuang"),
   sprintf("T24 精确命中排在第 1 位（实得 [%s]）", paste(runs[[1]], collapse = ",")))
ok(length(suggest_with(base_set)) <= 8L, "T25 候选数 ≤ 8（打乱后同样成立）")

cat(sprintf("\n=== 归一化自测：PASS %d / FAIL %d ===\n", PASS, FAIL))
cat(sprintf("RC_INTENT=%d\n", if (FAIL == 0L) 0L else 1L))
