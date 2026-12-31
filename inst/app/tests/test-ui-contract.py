#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""
UI 契约自测（gui-app/tests/test-ui-contract.py）

背景（2026-12-18，B 路线「精密仪器」落地）：
    真实前端从旧样式切换到 B 方向：全站 0 圆角（含原生 range/checkbox 自绘）、
    fixed 左 rail、表格粘性表头/首列、状态条五态、图注四项、结果页去死按钮、
    富集页去死舞台。本脚本把设计交付的硬口径固化成**静态可证伪检查**，
    跑在 run-gui-tests.sh 的 IPC 契约之后（不依赖浏览器/R）。

检查项：
    U1  style.css：无非 0 border-radius、无外链(url/http/@import)、关键规则存在、
        死遮罩(.loading-overlay/.spinner)已删
    U2  index.html：导航 7 项顺序/副标/aria-label、7 个页面 id、关键 id 齐全、
        富集死舞台 5 个 id 已删、#plot-caption 在预览区且无内联 display:none、
        label 关联（除分组标签外全部 for）、7 条状态条 role=status、8 个 table-wrap tabindex
    U3  app.js：aria-current、列类型/粘性列/截断注、图注四项、状态条前缀、
        autoClear 已删、死按钮/本地 toast 兜底已删
    U4  证伪用例：故意注入回退（圆角/外链/删 id/恢复 autoClear…）必须 FAIL

用法：
    python gui-app/tests/test-ui-contract.py          # 对真实文件跑
    python gui-app/tests/test-ui-contract.py -v       # 打印每个用例
退出码：0=全绿 / 1=有 FAIL
"""
from __future__ import annotations

import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
GUI_APP = HERE.parent
WWW = GUI_APP / "www"
STYLE_CSS = WWW / "css" / "style.css"
INDEX_HTML = WWW / "index.html"
APP_JS = WWW / "js" / "app.js"

NAV_ORDER = ["query", "intersect", "enrich", "topo", "plot", "result", "about"]
PAGE_IDS = ["page-" + p for p in NAV_ORDER]
CRITICAL_IDS = [
    "nav", "query-table", "query-status", "query-count", "btn-query", "btn-query-export",
    "plot-type", "plot-style", "plot-palette", "plot-dpi", "plot-source", "plot-status",
    "plot-img", "plot-empty", "plot-caption", "plot-error", "btn-plot", "btn-plot-export",
    "plot-hint", "plot-field-netparams", "plot-field-sankeyparams", "plot-field-ccplot",
    "intersect-table", "intersect-status", "intersect-empty", "btn-intersect",
    "enrich-genes", "enrich-pvalue", "enrich-table", "enrich-status", "enrich-count",
    "enrich-plot-source", "enrich-plot-style", "enrich-plot-palette", "enrich-plot-buttons",
    "enrich-plot-summary", "btn-enrich", "btn-enrich-export",
    "topo-source", "topo-algorithm", "topo-top-n", "topo-status",
    "topo-centrality-table", "topo-modules-table", "topo-nodes-table",
    "topo_plot-status", "topo-plot-img", "topo-plot-empty",
    "result-list", "result-empty", "about-info",
]
DEAD_IDS = ["enrich-plot-img", "enrich-plot-empty", "enrich-plot-status",
            "enrich-plot-error", "btn-enrich-plot-export"]
GROUP_LABELS = {"富集来源", "桑基三层", "通路条数", "预处理"}


def strip_css_comments(s: str) -> str:
    return re.sub(r"/\*.*?\*/", "", s, flags=re.S)


def strip_js_comments(s: str) -> str:
    s = re.sub(r"/\*.*?\*/", "", s, flags=re.S)
    return re.sub(r"(?m)//[^\n]*$", "", s)


def check_css(css_raw: str) -> list[str]:
    issues: list[str] = []
    css = strip_css_comments(css_raw)
    # U1.1 0 圆角：所有 border-radius 声明值必须是 0（含 0px）
    for m in re.finditer(r"border-radius\s*:\s*([^;}]+)", css):
        val = m.group(1).strip()
        if not re.fullmatch(r"0(?:px)?(?:\s+0(?:px)?){0,3}", val):
            issues.append(f"[U1] 非 0 圆角声明 border-radius:{val[:40]}")
    # U1.2 零外链
    if "url(" in css:
        issues.append("[U1] style.css 出现 url(（禁止外链/图片/字体）")
    if re.search(r"@import\b", css):
        issues.append("[U1] style.css 出现 @import")
    if re.search(r"https?://", css):
        issues.append("[U1] style.css 出现 http(s):// 链接")
    # U1.3 关键规则存在（B 路线回归锚点）
    anchors = {
        "--accent:#204366": "普鲁士蓝主色",
        "scrollbar-gutter:stable": "滚动条预留",
        "prefers-reduced-motion": "动效兜底",
        ":focus-visible": "键盘焦点环",
        "input[type=\"range\"]::-webkit-slider-thumb": "range 自绘",
        "input[type=\"checkbox\"]:checked": "checkbox 自绘",
        ".sticky-col": "首列冻结",
        ".table-note": "表外截断注",
        ".topbar{position:fixed": "fixed rail 布局",
        "#field-ob,#field-dl{grid-column:auto": "查询 OB/DL 窄屏回归纵向（P2）",
        ".btn.tiny{min-height:26px": "结果页小按钮 26px（P2）",
        ".data-table thead th{position:sticky;top:0;z-index:2;height:34px;padding:0 10px;background:var(--surface-2);\n  color:var(--ink);font:400 12px/1": "表头 12px（P2）",
    }
    for k, why in anchors.items():
        if k not in css:
            issues.append(f"[U1] style.css 缺少规则 {k}（{why}）")
    if re.search(r"opacity\s*:\s*\.?45\b", css):
        issues.append("[U1] style.css 仍存在 opacity:.45 禁用态旧写法")
    for dead in (".loading-overlay", ".spinner"):
        if dead in css:
            issues.append(f"[U1] style.css 仍有死遮罩规则 {dead}")
    return issues


def check_html(html: str) -> list[str]:
    issues: list[str] = []
    # U2.1 导航：顺序、type、副标、aria-label
    navs = re.findall(r'<button class="nav-btn[^"]*"[^>]*data-page="([^"]+)"[^>]*>(.*?)</button>', html, flags=re.S)
    if [n[0] for n in navs] != NAV_ORDER:
        issues.append(f"[U2] 导航 data-page 顺序不符：{[n[0] for n in navs]}")
    for pid, inner in navs:
        if "nav-sub" not in inner:
            issues.append(f"[U2] 导航 {pid} 缺少 .nav-sub 副标")
    btn_tags = re.findall(r'<button class="nav-btn[^"]*"[^>]*>', html)
    if any('type="button"' not in t for t in btn_tags):
        issues.append("[U2] 导航按钮未全部声明 type=button")
    if 'id="nav" aria-label="主导航"' not in html:
        issues.append("[U2] <nav id=nav> 缺少 aria-label=主导航")
    # U2.2 页面 id
    for pid in PAGE_IDS:
        if f'id="{pid}"' not in html:
            issues.append(f"[U2] 缺页面 {pid}")
    # U2.3 关键 id 齐全
    for cid in CRITICAL_IDS:
        if f'id="{cid}"' not in html:
            issues.append(f"[U2] 缺关键 id={cid}")
    # U2.4 富集死舞台已删
    for did in DEAD_IDS:
        if f'id="{did}"' in html:
            issues.append(f"[U2] 富集死元素未删：id={did}")
    # U2.5 plot-caption 在预览面板（plot-stage 之后）、无内联 display:none
    i_stage = html.find('id="plot-img"')
    i_cap = html.find('id="plot-caption"')
    if i_cap < 0:
        issues.append("[U2] 缺 #plot-caption")
    else:
        tag_start = html.rfind("<p", 0, i_cap)
        tag_end = html.find(">", i_cap)
        cap_tag = html[tag_start:tag_end + 1]
        if 'class="plot-caption hidden"' not in cap_tag:
            issues.append(f"[U2] #plot-caption 应为 class=\"plot-caption hidden\"：{cap_tag[:90]}")
        if "display:none" in cap_tag or "display: none" in cap_tag:
            issues.append("[U2] #plot-caption 仍有内联 display:none（会挡住显示）")
        if i_stage < 0 or i_cap < i_stage:
            issues.append("[U2] #plot-caption 未位于图版之后")
    # U2.6 label 关联：除分组标签/包裹 checkbox 的 label 外必须带 for
    label_blocks = re.findall(r"<label\b([^>]*)>(.*?)</label>", html, flags=re.S)
    for attrs, inner in label_blocks:
        if "for=" in attrs:
            continue
        if "<input" in inner:
            continue   # 隐式关联（label 包裹 checkbox）
        text = re.sub(r"<[^>]+>", "", inner).strip()
        if any(text.startswith(g) for g in GROUP_LABELS):
            continue
        issues.append(f"[U2] <label> 缺 for 关联：{text[:24]}")
    # U2.7 7 条状态条 role=status + aria-live
    st_tags = re.findall(r'<p id="[a-z_-]+-status" class="status-line[^"]*"[^>]*>', html)
    if len(st_tags) != 6:
        issues.append(f"[U2] status-line 数量应为 6（富集死舞台的 enrich-plot-status 已删），实际 {len(st_tags)}")
    for t in st_tags:
        if 'role="status"' not in t or 'aria-live="polite"' not in t:
            issues.append(f"[U2] 状态条缺 role=status/aria-live：{t[:80]}")
    # U2.8 8 个 table-wrap 键盘可滚
    tw = re.findall(r'<div class="table-wrap"[^>]*>', html)
    if len(tw) != 8:
        issues.append(f"[U2] .table-wrap 数量应为 8，实际 {len(tw)}")
    for t in tw:
        if 'tabindex="0"' not in t or 'role="region"' not in t:
            issues.append(f"[U2] .table-wrap 缺 tabindex/role=region：{t[:80]}")
    # U2.9 零外链资源（DOI 文字链除外）
    for m in re.finditer(r'(?:src|href)="([^"]+)"', html):
        v = m.group(1)
        if v.startswith("https://doi.org/"):
            continue   # 关于页 DOI 文字链允许（非资源加载）
        if v.startswith("http://") or v.startswith("https://") or v.startswith("//"):
            issues.append(f"[U2] 外链资源：{v[:60]}")
        elif v.startswith("//") or v.endswith(".js") and v not in ("js/app.js", "/rdesk.js"):
            issues.append(f"[U2] 未知脚本：{v[:60]}")
    # U2.10 首屏 active 页 aria-current 静态兜底
    if not re.search(r'<button class="nav-btn active"[^>]*aria-current="page"', html):
        issues.append("[U2] 首个 active 导航按钮缺静态 aria-current=page")
    return issues


def check_js(js_raw: str) -> list[str]:
    issues: list[str] = []
    js = strip_js_comments(js_raw)
    anchors = {
        "aria-current": "J4 导航 aria-current",
        "colClassOf": "J2 列类型",
        "sticky-col": "J2 宽表首列冻结",
        "table-note": "J2 表外截断注",
        "withStatusPrefix": "J1 状态前缀",
        "figNo": "J3 图注图号",
        "来源：": "J3 图注来源",
        "enableBtn": "J6 启用清禁用原因",
        "setBtnDisabled": "J6 禁用写原因",
        "result-empty": "J7 结果空态",
        "tableTotal": "A 大表预览 total_rows",
        "data_ref": "A 数据集引用（不再传全量 rows）",
        "edges_ref": "A 导出 HTML 走 ref",
    }
    for k, why in anchors.items():
        if k not in js:
            issues.append(f"[U3] app.js 缺少 {k}（{why}）")
    if re.search(r"autoClear\s*:", js) or "opts.autoClear" in js:
        issues.append("[U3] app.js 仍存在 autoClear（成功条应常驻）")
    if not re.search(r"OK_CLEAR\s*=\s*\{\s*\}", js):
        issues.append("[U3] OK_CLEAR 应为空对象（常驻占位）")
    if "用此结果绘图" in js:
        issues.append("[U3] app.js 仍有死按钮「用此结果绘图」")
    if "background:#333" in js or "border-radius:6px" in js:
        issues.append("[U3] app.js 仍有本地 toast 兜底黑条（含 6px 圆角）")
    if "plot-caption" not in js:
        issues.append("[U3] app.js 未引用 plot-caption")
    return issues


def check(css: str, html: str, js: str) -> list[str]:
    return check_css(css) + check_html(html) + check_js(js)


def main() -> int:
    verbose = "-v" in sys.argv
    css = STYLE_CSS.read_text(encoding="utf-8")
    html = INDEX_HTML.read_text(encoding="utf-8")
    js = APP_JS.read_text(encoding="utf-8")

    real_issues = check(css, html, js)
    if real_issues:
        print("=== UI 契约 (B 路线) 真实文件 FAIL ===")
        for i in real_issues[:40]:
            print("  -", i)
        return 1

    cases = [
        ("真实文件（应 PASS）", css, html, js, True),
        ("T1 CSS 加回 border-radius:6px（应 FAIL）",
         css.replace("border-radius:0;", "border-radius:6px;", 1),
         html, js, False),
        ("T2 CSS 加回圆角 spinner 50%（应 FAIL）",
         css + "\n.spinner{border-radius:50%}\n", html, js, False),
        ("T3 CSS 引入外链 url(（应 FAIL）",
         css + "\n.x{background:url(https://example.com/a.png)}\n", html, js, False),
        ("T4 HTML 删 query-table（应 FAIL）",
         css, html.replace('id="query-table"', 'id="query-table-x"'), js, False),
        ("T5 HTML 恢复富集死元素 enrich-plot-img（应 FAIL）",
         css, html.replace("</main>", '<img id="enrich-plot-img" alt=""></main>'), js, False),
        ("T6 HTML 去掉状态条 role=status（应 FAIL）",
         css, html.replace(' role="status" aria-live="polite"', "", 1), js, False),
        ("T7 HTML 去掉一个 label 的 for（应 FAIL）",
         css, html.replace(' for="query-mode"', "", 1), js, False),
        ("T8 HTML 给 plot-caption 加回 display:none（应 FAIL）",
         css, html.replace('class="plot-caption hidden" id="plot-caption"',
                           'class="plot-caption hidden" id="plot-caption" style="display:none"', 1), js, False),
        ("T9 JS 恢复 autoClear: 2500（应 FAIL）",
         css, html, js + "\nconst X = { autoClear: 2500 };\n", False),
        ("T10 JS 恢复死按钮文案（应 FAIL）",
         css, html, js + "\nconst Y = '用此结果绘图';\n", False),
        ("T11 HTML 调乱导航顺序（应 FAIL）",
         css, html.replace('data-page="intersect"', 'data-page="enrich"', 1), js, False),
    ]
    passed = failed = 0
    for name, c, h, j, expect_pass in cases:
        issues = check(c, h, j)
        got_pass = not issues
        if got_pass == expect_pass:
            passed += 1
            if verbose:
                print(f"  PASS  {name}")
        else:
            failed += 1
            print(f"  FAIL  {name}  (期望 {'PASS' if expect_pass else 'FAIL'}，实际 {'PASS' if got_pass else 'FAIL'})")
            for i in issues[:3]:
                print("        -", i)
    print(f"\n=== UI 契约 (B 路线) 自测：PASS {passed} / FAIL {failed} （共 {len(cases)}）===")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
