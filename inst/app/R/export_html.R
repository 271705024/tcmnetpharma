#' Build a self-contained interactive HTML viewer for a PPI network
#'
#' @description
#' \strong{Internal helper for the GUI's "export interactive HTML" button.}
#' Produces a single \code{.html} file with Cytoscape.js inlined, so the file
#' opens offline in any browser (no CDN, no network).
#'
#' Why a separate export instead of only PNG: a static figure must be trimmed to
#' a readable subset (see \code{ppi_plot(style=)}'s 150-node cap), whereas an
#' interactive viewer can show the **whole** network and let the user zoom,
#' pan, click a node to see neighbours, and search a gene by name. The two are
#' complementary: PNG for manuscripts, HTML for exploration / supplementary
#' material.
#'
#' Size: the bundled Cytoscape.js is ~271 KB, and a 2,500-edge network adds
#' ~100 KB of JSON — roughly 400 KB per file, i.e. 0.05\% of the ~555 MB
#' distribution. This is why it does not bloat the package.
#'
#' @param edges data.frame with \code{node1}, \code{node2}, \code{combined_score}
#'   (the output of \code{\link{tcm_ppi}}). Duplicates are collapsed.
#' @param lib_js character path to \code{cytoscape.min.js}.
#' @param title character; window title and HUD heading.
#' @param meta character vector of extra lines shown in the HUD (e.g. data
#'   source, score cutoff).
#' @return a single character string containing the full HTML document.
#' @noRd
.ppi_html_doc <- function(edges, lib_js, title = "PPI network",
                          meta = character(0)) {
  stopifnot(is.data.frame(edges), all(c("node1", "node2") %in% names(edges)))
  if (!file.exists(lib_js))
    stop("Bundled cytoscape.min.js not found: ", lib_js, call. = FALSE)

  e <- edges
  # ⚠️ 必须先把无向边规范化成 (min, max) 再去重：外部传入的表里
  # A-B 与 B-A 可能同时存在（STRING 原始文件就是这种写法，见 build_string_parquet.py），
  # 直接按字符串去重会把同一对边算成两条（2026-10-21 测试抓到）。
  a <- as.character(e$node1)
  b <- as.character(e$node2)
  keep <- !is.na(a) & !is.na(b) & a != b
  e <- e[keep, , drop = FALSE]
  a <- a[keep]; b <- b[keep]
  lo <- ifelse(a < b, a, b)
  hi <- ifelse(a < b, b, a)
  dup <- duplicated(paste(lo, hi))
  e <- e[!dup, , drop = FALSE]
  e$node1 <- lo[!dup]
  e$node2 <- hi[!dup]
  if (!nrow(e)) stop("No edges to export.", call. = FALSE)

  w <- if ("combined_score" %in% names(e)) as.numeric(e$combined_score) else rep(700, nrow(e))
  w[is.na(w)] <- 700

  all_nodes <- unique(c(as.character(e$node1), as.character(e$node2)))
  deg <- table(c(as.character(e$node1), as.character(e$node2)))
  nodes_df <- data.frame(
    id = all_nodes,
    label = all_nodes,
    degree = as.integer(deg[all_nodes]),
    stringsAsFactors = FALSE
  )
  # 单个 JSON 数组同时装 nodes/edges 会让前端要多一步拆包，
  # 这里直接拼成 cytoscape 的 elements 格式（nodes 在前，edges 在后）
  elements <- c(
    lapply(seq_len(nrow(nodes_df)), function(i) {
      list(data = list(id = nodes_df$id[[i]], label = nodes_df$label[[i]],
                       degree = nodes_df$degree[[i]]))
    }),
    lapply(seq_len(nrow(e)), function(i) {
      list(data = list(
        id = paste0("e", i),
        source = as.character(e$node1[[i]]),
        target = as.character(e$node2[[i]]),
        weight = w[[i]]
      ))
    })
  )

  json <- jsonlite::toJSON(elements, auto_unbox = TRUE, null = "null",
                           digits = NA)
  lib <- paste(readLines(lib_js, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  meta_html <- paste(sprintf("<div class=\"k\">%s</div>", meta), collapse = "\n  ")

  sprintf('<!DOCTYPE html>
<html lang="zh-CN">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>%s</title>
<style>
  html,body{margin:0;height:100%%;font-family:-apple-system,"Segoe UI","Microsoft YaHei",sans-serif;background:#fafafa}
  #cy{width:100%%;height:100%%}
  #hud{position:fixed;left:12px;top:12px;background:rgba(255,255,255,.95);border:1px solid #e5e5e5;
       border-radius:8px;padding:10px 12px;font-size:13px;line-height:1.55;max-width:320px;
       box-shadow:0 1px 6px rgba(0,0,0,.06)}
  #hud b{font-weight:600}
  .k{color:#8a8a8a;font-size:12px}
  #q{width:100%%;margin-top:8px;padding:5px 8px;border:1px solid #d9d9d9;border-radius:6px;font-size:13px}
  #tip{margin-top:6px}
</style>
</head>
<body>
<div id="cy"></div>
<div id="hud">
  <b>%s</b>
  <div id="tip"><span class="k">滚轮缩放 · 拖拽平移 · 点击节点看邻居</span></div>
  <div id="tip2"><span class="k">节点 %d · 边 %d</span></div>
  %s
  <input id="q" placeholder="搜索基因名，回车定位">
</div>
<script>
%s
</script>
<script>
var ELEMENTS = %s;
var cy = cytoscape({
  container: document.getElementById("cy"),
  elements: ELEMENTS,
  wheelSensitivity: 0.2,
  style: [
    {selector: "node", style: {
      "background-color": "#5b8ff9",
      "width": "mapData(degree,1,30,7,30)",
      "height": "mapData(degree,1,30,7,30)",
      "border-width": 1, "border-color": "#ffffff",
      "label": "data(label)", "font-size": "9px", "color": "#333333",
      "text-valign": "center", "text-halign": "center", "text-opacity": 0
    }},
    {selector: "node[degree >= 6]", style: {
      "label": "data(label)", "text-opacity": 1,
      "text-valign": "bottom", "text-margin-y": 4,
      "font-size": "11px", "font-weight": "bold",
      "text-background-color": "#ffffff", "text-background-opacity": 0.9,
      "text-background-padding": "2px"
    }},
    {selector: "node:selected", style: {
      "border-width": 3, "border-color": "#f5222d", "background-color": "#f5222d"
    }},
    {selector: "edge", style: {
      "width": "mapData(weight,700,999,0.5,2.2)",
      "line-color": "#c9c9c9", "curve-style": "haystack", "opacity": 0.65
    }},
    {selector: ".dim", style: {opacity: 0.08}}
  ],
  layout: {name: "cose", animate: false, idealEdgeLength: 90,
           nodeRepulsion: 12000, numIter: 1200, randomize: true}
});
cy.fit(undefined, 30);

document.getElementById("q").addEventListener("keydown", function (ev) {
  if (ev.key !== "Enter") return;
  var q = ev.target.value.trim().toUpperCase();
  cy.elements().removeClass("dim").unselect();
  if (!q) { cy.fit(undefined, 30); return; }
  var hit = cy.nodes().filter(function (n) {
    return n.id().toUpperCase().indexOf(q) >= 0;
  });
  if (!hit.length) { document.getElementById("tip").innerHTML =
    "<span class=\\"k\\">没找到：</span>" + q; return; }
  cy.elements().addClass("dim");
  hit.removeClass("dim").select();
  hit.connectedEdges().removeClass("dim");
  hit.connectedEdges().connectedNodes().removeClass("dim");
  cy.animate({fit: {eles: hit, padding: 100}}, {duration: 350});
});

// 点击节点：高亮其一阶邻居（Cytoscape 里最常用的探索动作）
cy.on("tap", "node", function (evt) {
  var n = evt.target;
  cy.elements().addClass("dim");
  n.removeClass("dim").select();
  n.connectedEdges().removeClass("dim");
  n.connectedEdges().connectedNodes().removeClass("dim");
});
cy.on("tap", function (evt) {
  if (evt.target === cy) { cy.elements().removeClass("dim").unselect(); }
});
</script>
</body>
</html>
', title, title, nrow(nodes_df), nrow(e), meta_html, lib, json)
}
