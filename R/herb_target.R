#' Screen targets based on ingredients from Chinese herbal medicine
#'
#' @param herb The name of the compound Chinese herbal medicine
#' @param OB.value oral bioavailability
#' @param DL.value drug-likeness
#' @param type Writing format of herb name:
#' "Herb_name_pin_yin" (pinyin key, no spaces; spaced input is normalized) or
#' "Herb_cn_name". Invalid values are rejected via `match.arg`.
#' @param include_missing Logical (default `TRUE`). Keep rows with no OB/DL source
#' values (labelled `'no_adme'`); `FALSE` restores the stricter pre-2026-09-28 rule.
#' @param resolve_herb Logical (default `FALSE`). When `TRUE`, each input name is
#'   expanded to **all retrieval keys of the same herb entity** (via the herb
#'   entity layer `herb_key_map.parquet`), so that source-side spelling variants
#'   (`houpo` / `houpu`, `shenjincao` / `shenjingcao`) are not silently missed;
#'   the result also gains a `herb_id` column, uses the entity's canonical `herb`
#'   key and has duplicate rows of the same entity collapsed.
#'   Default `FALSE` keeps the exact-match semantics unchanged (backward compatible).
#' @param with_trust Logical (default `FALSE`). When `TRUE`, attaches the trust /
#'   provenance columns of the standard table per row: `qc_level`,
#'   `qc_level_reason`, `cas_verified`, `latin_name_std`, `latin_match_status`.
#'   When one delivered row maps to several source rows the **worst** level is
#'   reported (conservative). Rationale: trust information that users cannot
#'   reach is effectively not delivered.
#' @param ... additional parameters
#'
#' @return data.frame. Columns: `herb`, `molecule_id` (MOL ID), `molecule` (molecule name), `target`,
#'   and `adme` -- the ADME label introduced by the 2026-09-28 "keep as much as
#'   possible" rule (`'ok'` = passes OB/DL thresholds; `'no_adme'` = the source
#'   has no OB/DL for this pair and it is now retained instead of dropped).
#' @export
#' @importFrom dplyr filter
#' @importFrom dplyr distinct
#' @importFrom dplyr select
#' @importFrom tidyr drop_na
#' @importFrom dplyr mutate
#' @importFrom tidyr replace_na
#' @examples
#' herbs <- c("mahuang", "kuxingren")
#' fufang <- herb_target(herbs, type = "Herb_name_pin_yin")
#' head(fufang)
herb_target <- function(herb,
                        OB.value = 30,
                        DL.value = 0.18,
                        type = c("Herb_cn_name", "Herb_name_pin_yin"),
                        resolve_herb = FALSE,
                        with_trust = FALSE,
                        include_missing = TRUE,
                        ...) {
  # 严格校验 type（bug 1228 / BUG-03）：非法值（如 "herb_id"）此前静默降级为拼音查询
  type <- match.arg(type)
  # 惰性查询（P3.2）：DuckDB 直读 compat parquet
  check_col <- if (type == "Herb_cn_name") "Herb_cn_name" else "Herb_name_pin_yin"
  # 拼音键去空格归一化（bug 1228 / BUG-02）：兼容历史文档 "ma huang" 写法与当前连写键
  herb <- .tcm_norm_herb_input(herb, type)
  # herb 实体归一（P0-B，2026-10-12）：显式开启才展开，默认口径不变。
  # 解决「同名异键漏检」——源侧同一味药有多种拼法，精确匹配只命中其中一个。
  if (isTRUE(resolve_herb)) {
    herb <- unique(.tcm_herb_resolve(herb, type = type))
    if (!length(herb)) {
      return(.tcm_query_empty(resolve_herb = resolve_herb, with_trust = with_trust))
    }
  }
  # 列名映射与 WHERE 构造均由 .tcm_distinct_where() 内部完成（契约统一，
  # 调用方不可能漏映射）。背景见 docs/data-management-spec-2026-08-24.md（3. 命名规则）。
  # 大小写不敏感（2026-10-16）：.tcm_distinct_where 已 lower() 两侧，hit 含规范值；
  # .tcm_ci_match 把用户输入归一到规范大小写再喂给 .tcm_filter。
  hit <- .tcm_distinct_where(check_col, herb)
  ci <- .tcm_ci_match(herb, hit)
  if (length(ci$unmatched)) {
    message(paste0(ci$unmatched, " is/are not in the datasets."))
  }
  herb <- ci$canonical
  if (!length(herb)) {
    return(.tcm_query_empty(resolve_herb = resolve_herb, with_trust = with_trust))
  }
  # 口径「尽量全」（2026-09-28）：缺失 OB/DL 的行保留并以 adme 列标注；
  # include_missing = FALSE 回退严格口径（bug 1228 / NEW-01：此前被 ... 静默吞掉）。
  extra <- .tcm_adme_where(OB.value, DL.value, include_missing = include_missing)
  out <- .tcm_filter_ex(
    check_col, herb,
    c(herb = "Herb_name_pin_yin", molecule_id = "MOL_ID",
      molecule = "Molecule_name", target = "Target"),
    extra_where = extra,
    extra_select = c(adme = .tcm_adme_flag_sql())) %>%
    dplyr::distinct(.keep_all = TRUE) %>%
    tidyr::drop_na()
  # 统一缺失 MOL ID 表示（2026-10-16）：多值字段中的 "NA"/"NA|" 残留收敛为纯 MOL 编号串
  # （见 .tcm_clean_mol_id：只保留真实编号、以 ';' 重连，空值归为 ""）。
  out <- dplyr::mutate(out, molecule_id = .tcm_clean_mol_id(.data$molecule_id))
  # 实体层 / 信任列（均**显式开启**；关闭时返回列契约与旧版完全一致）
  if (isTRUE(resolve_herb)) out <- .tcm_attach_entity(out)
  if (isTRUE(with_trust)) out <- .tcm_attach_trust(out)
  return(out)
}
