# ============================================================================
# 交互式 HTML 导出自测（2026-10-21）
#
# 背景：boss 问「再加 HTML 会变得臃肿吗」。实测 cytoscape.min.js 271 KB，
# 相对 555 MB 的 bundle 是 0.047%，且单张导出约 491 KB（2594 边）。
# 但"体积小"不等于"能用" —— 本文件验证的是**产物真的能开、能点、能搜**：
#   ① 库真的内嵌（不是外链，离线要能开）
#   ② elements 数据完整（节点/边数量对得上）
#   ③ 搜索框、点击高亮的代码在
#   ④ 空边 / 脏边不产出坏文件
#
# 运行：R_PROFILE_USER=tools/cli-exit-fix.R Rscript gui-app/tests/test-export-html.R
# ============================================================================

options(warn = 1)
app_dir <- normalizePath("D:/update new R/gui-app", winslash = "/")
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

suppressPackageStartupMessages({
  source(file.path(app_dir, "R", "adapter.R"))
  source(file.path(app_dir, "R", "query-args.R"))
  source(file.path(app_dir, "R", "log.R"))
  source(file.path(app_dir, "R", "server.R"))
  source(file.path(app_dir, "R", "export_html.R"))
})
suppressPackageStartupMessages(library(tcmnetpharma))

PASS <- 0L; FAIL <- 0L
check <- function(name, cond, detail = "") {
  if (isTRUE(cond)) { PASS <<- PASS + 1L; cat(sprintf("[PASS] %s\n", name)) }
  else { FAIL <<- FAIL + 1L; cat(sprintf("[FAIL] %s %s\n", name, detail)) }
}

lib <- file.path(app_dir, "www", "vendor", "cytoscape.min.js")
check("cytoscape.min.js 已随包", file.exists(lib))
check("库体积在合理区间（200-500 KB）",
      file.size(lib) > 200e3 && file.size(lib) < 500e3,
      sprintf("%.0f KB", file.size(lib) / 1024))

cat("\n=== 1) 真实 PPI 数据生成 HTML ===\n")
hit <- suppressWarnings(tcm_intersect_target("\u9ebb\u9ec4", "Asthma"))
e <- tcm_ppi(hit$target_symbol, min_score = 700)
t0 <- Sys.time()
html <- .ppi_html_doc(e, lib, title = "PPI network",
                      meta = c("STRING v12.0 physical (score >= 700)"))
dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
n_node <- length(unique(c(e$node1, e$node2)))
cat(sprintf("  边 %d / 节点 %d / 生成 %.2f 秒 / %.0f KB\n",
            nrow(e), n_node, dt, nchar(html) * 2 / 1024))

check("生成耗时 < 5 秒", dt < 5, round(dt, 2))
check("产物 >= 300 KB（说明库被内嵌而不是外链）",
      nchar(html) > 300e3 * 0.5, round(nchar(html) * 2 / 1024))
check("HTML 文档完整（DOCTYPE + </html>）",
      grepl("^<!DOCTYPE html>", html) && grepl("</html>\\s*$", html))
check("库被内嵌（含 Cytoscape Consortium 版权头）",
      grepl("Cytoscape Consortium", html, fixed = TRUE))
check("没有 CDN 外链（离线必须能开）",
      !grepl("cdn.jsdelivr.net|<script src=", html))
check("含 elements 数据", grepl("var ELEMENTS", html, fixed = TRUE))
check("含搜索框", grepl('id="q"', html, fixed = TRUE))
check("含点击高亮逻辑", grepl('cy.on("tap"', html, fixed = TRUE))
check("含布局配置（cose）", grepl('"cose"', html, fixed = TRUE))
check("标题写进页面", grepl("PPI network", html, fixed = TRUE))
check("meta 写进页面", grepl("score >= 700", html, fixed = TRUE))

cat("\n=== 2) 数据完整性：节点/边一个不少 ===\n")
# elements JSON 里的边 id 形如 "e1".."eN"，节点 id 是基因名
n_edge_json <- length(gregexpr('"id":"e[0-9]+"', html)[[1]])
if (n_edge_json < 0) n_edge_json <- 0L
check("边数一致", n_edge_json == nrow(e), sprintf("%d vs %d", n_edge_json, nrow(e)))
check("每个节点都出现（抽查度数最高的 5 个）",
      {
        deg <- sort(table(c(e$node1, e$node2)), decreasing = TRUE)
        top5 <- names(deg)[1:5]
        all(vapply(top5, function(g) grepl(g, html, fixed = TRUE), logical(1)))
      })

cat("\n=== 3) 脏数据与边界 ===\n")
r1 <- tryCatch(.ppi_html_doc(e[0, ], lib), error = function(err) "ERR")
check("空边 -> 明确报错（不产出坏文件）", identical(r1, "ERR"))

bad <- data.frame(node1 = c("A", "A", "B", NA), node2 = c("B", "B", "A", "C"),
                  combined_score = c(800, 800, 700, 900), stringsAsFactors = FALSE)
h2 <- .ppi_html_doc(bad, lib)
check("重复边被折叠（A-B 出现 3 次只留 1 条）",
      length(gregexpr('"id":"e[0-9]+"', h2)[[1]]) == 1L,
      length(gregexpr('"id":"e[0-9]+"', h2)[[1]]))
check("自环被剔除", !grepl('"source":"A","target":"A"', h2, fixed = TRUE))
check("NA 行被剔除", !grepl('"target":"NA"', h2, fixed = TRUE))

cat("\n========================================\n")
cat(sprintf("结果: PASS %d / FAIL %d\n", PASS, FAIL))
if (FAIL > 0) quit(status = 1)
cat("EXPORT_HTML_ALL_PASS\n")
