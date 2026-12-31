#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""
前后端 IPC 契约一致性自测（gui-app/tests/test-ipc-contract.py）

背景（2026-09-28）：
    TCMNP GUI 的查询功能「点了完全没反应」。根因是前端写了
        rdesk.send('run_query', spec).then(...)
    而 rdesk.send() **不返回 Promise**（RDesk 1.0.7 四份 rdesk.js 实现均无 return），
    于是 `undefined.then` 抛 TypeError，且后端回传的 run_query_result 无人接收。
    RDesk 官方契约是 rdesk.on('<type>_result', handler)。

本脚本把该契约固化成**可在 CI/提交前跑的静态检查**，并保证自身可被证伪：
    - 用真实文件跑必须全绿
    - 把历史缺陷（.then / 非法键 / 死 id）注回去必须报 FAIL

检查项：
    C0  JS 对象键不得是带点的裸标识符（整脚本级语法错）
    C1  不得出现 send(...).then/.catch
    C2  前端 send 的类型，后端必须有 app$on_message
    C3  请求-响应型 send 必须有 rdesk.on('<type>_result')
    C4  前端 on('<X>_result') 的 X 必须真实存在于后端
    C5  后端 handler 要么被调用，要么显式登记豁免
    C6  后端 app$send 的推送型消息，前端应有监听
    C7  前端 $('id')/getElementById 引用的 id，必须在 index.html 里真实存在

用法：
    python gui-app/tests/test-ipc-contract.py          # 对真实文件跑
    python gui-app/tests/test-ipc-contract.py -v       # 打印每个用例
退出码：0=全绿 / 1=有 FAIL
"""
from __future__ import annotations

import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
GUI_APP = HERE.parent                      # gui-app/
APP_JS = GUI_APP / "www" / "js" / "app.js"
SERVER_R = GUI_APP / "R" / "server.R"
INDEX_HTML = GUI_APP / "www" / "index.html"

# 前端发送但**不需要** _result 回执的类型：
#   __toast__     RDesk 内置
#   log_event     日志上报是 fire-and-forget（后端仍会回，但界面不关心）
#   __cancel_job__ RDesk 内置（走 `__` 前缀，在 C2/C3 里也会被跳过）
FIRE_AND_FORGET = {"__toast__", "log_event", "__cancel_job__"}

# 后端有 handler、但前端当前不调用的（显式登记，避免「死代码」被漏检）
HANDLER_ALLOW_UNUSED = {
    "get_suggest": "MVP 尚未接自动补全 UI（后端已就绪，见 README 待办）",
    "get_sample_data": "示例数据由 run_plot 的 source='sample' 直接从包内取用；"
                       "此 handler 供后续「预览示例内容」UI 使用",
    # 2026-10-23 按 boss 决策把富集出图并入绘图页（「绘图」单一入口）：
    # 富集页现在只发 run_enrich，然后 pushDataset + 切页，由绘图页发 run_plot。
    # run_enrich_plot 这条**旧链路**因此失去前端调用方，但**不是**纯死码：
    #   ① run_enrich_plot_impl 仍被 gui-app/tests/test-enrich.R 直接驱动
    #      （3 张富集图的抓图与契约校验都靠它回归）；
    #   ② 它有 run_plot_impl 没有的 pathway_ccplot 字号自适应（按节点数把
    #      text.size 降到 c(1.2,1.8)~c(3,4)）；旧链路里另一独有逻辑（按
    #      spec$sources 过滤来源）因富集结果已按来源拆成独立数据集而失效。
    # 故保留一轮发布周期：先显式豁免，待确认单入口无回归后再连同 impl +
    # .TCMNP_ENRICH_PLOT 一起删除（届时本条目与 test-enrich.R 的用例同步下线）。
    # 遗留项（已知、非阻塞）：绘图页画 pathway_ccplot 时没有这段字号自适应，
    # 基因数上千时外圈标签会偏挤 —— 要么把该分支搬进 run_plot_impl，要么随
    # 旧链路一并清理，二选一，别让它悬着。
    "run_enrich_plot": "2026-10-23 单入口重构后的旧链路：前端已改走 run_plot；"
                       "impl 仍被 test-enrich.R 回归驱动，保留一轮后删除",
}

# 前端 rdesk.on 的系统消息（非请求-响应型）
SYSTEM_EVENTS = {"__loading__", "__toast__", "app_info", "__theme__",
                 "__dialog_open_web__", "__cancel_job__"}

RE_SEND_JS = re.compile(r"""(?:sendMsg|rdesk\.send)\(\s*['"]([^'"]+)['"]""")
RE_ON_JS = re.compile(r"""rdesk\.on\(\s*['"]([^'"]+)['"]""")
RE_ON_MESSAGE_R = re.compile(r"""app\$on_message\(\s*["']([^"']+)["']""")
RE_SEND_R = re.compile(r"""app\$send\(\s*["']([^"']+)["']""")

# 历史缺陷的直接特征：send(...) 后面接 .then( / .catch(
RE_BAD_THEN = re.compile(r"""(?:sendMsg|rdesk\.send)\([^;]*?\)\s*\.\s*(?:then|catch)\s*\(""")

# 历史缺陷 #2：对象字面量用带点的裸标识符当键（`OB.value:`）—— JS 语法错误，
# 会让**整个脚本**无法解析执行（不是局部失效）。带点的键必须加引号。
RE_BAD_KEY = re.compile(r"(?m)^[ \t]*([A-Za-z_$][\w$]*\.[A-Za-z_$][\w$]*)[ \t]*:")

# C7 用：前端「静态 id 字面量」引用。
#   只匹配引号后**紧跟右括号**的形式，因此 `$('page-' + name)`、`$(page + '-status')`
#   这类拼接写法天然不匹配（它们不是静态 id）。
RE_JS_ID_REF = re.compile(r"""(?:\$|getElementById)\(\s*['"]([A-Za-z][\w-]*)['"]\s*\)""")
RE_JS_ID_REF_Q = re.compile(r"""querySelector\(\s*['"]#([A-Za-z][\w-]*)['"]\s*\)""")

# C7 用：HTML 里真实定义的 id
RE_HTML_ID = re.compile(r"""\bid\s*=\s*["']([^"']+)["']""")
# C7 用：JavaScript 里以字符串拼接构造的 id 片段（如 'page-' + name），
# 需要从「静态引用」里排除，避免把 page-query 之类误判为死 id。
RE_JS_ID_CONCAT = re.compile(r"""['"]([A-Za-z][\w-]*)['"]\s*\+""")


def _strip_js_comments(text: str) -> str:
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.S)
    text = re.sub(r"(?m)//.*$", "", text)
    return text


def _strip_r_comments(text: str) -> str:
    # 行首 # 注释（R 的字符串里不含 # 的行内注释情况在此文件可忽略）
    return re.sub(r"(?m)^\s*#.*$", "", text)


def _strip_html_comments(text: str) -> str:
    return re.sub(r"<!--.*?-->", "", text, flags=re.S)


def check(app_js: str, server_r: str, index_html: str) -> list[str]:
    """返回问题列表；空列表 = 通过。"""
    issues: list[str] = []
    js = _strip_js_comments(app_js)
    sr = _strip_r_comments(server_r)

    # --- C0. JS 对象键不得是带点的裸标识符（整脚本级语法错） -----------------
    for m in RE_BAD_KEY.finditer(js):
        line = js[: m.start()].count("\n") + 1
        key = m.group(1)
        issues.append(
            f"[C0] app.js:{line} 非法对象键 '{key}' —— 带点的键必须加引号 "
            f"('{key}':)。这是 JS **语法错误**，会导致整个脚本不执行"
        )

    # --- C1. 不得出现 send(...).then/.catch（契约硬伤） -----------------------
    for b in RE_BAD_THEN.finditer(js):
        line = js[: b.start()].count("\n") + 1
        issues.append(
            f"[C1] app.js:{line} 使用了 send(...).then/.catch —— "
            f"rdesk.send() 不返回 Promise，会抛 TypeError 且结果无人接收。"
            f"应改用 rdesk.on('<type>_result', handler)"
        )

    sends = set(RE_SEND_JS.findall(js))
    ons = set(RE_ON_JS.findall(js))
    handlers = set(RE_ON_MESSAGE_R.findall(sr))
    back_sends = set(RE_SEND_R.findall(sr))

    result_handlers = {e[:-7] for e in ons if e.endswith("_result")}

    # --- C2. 前端 send 的每个类型，后端必须有 on_message ----------------------
    for t in sorted(sends):
        if t in SYSTEM_EVENTS or t.startswith("__"):
            continue
        if t not in handlers:
            issues.append(
                f"[C2] 前端发送 '{t}'，但 server.R 无 app$on_message(\"{t}\") —— 消息无人处理"
            )

    # --- C3. 请求-响应型 send 必须有对应的 on('<type>_result') ---------------
    for t in sorted(sends):
        if t in FIRE_AND_FORGET or t in SYSTEM_EVENTS or t.startswith("__"):
            continue
        if t not in result_handlers:
            issues.append(
                f"[C3] 前端发送 '{t}' 但未注册 rdesk.on('{t}_result', ...) —— "
                f"后端结果将被丢弃（正是「点了没反应」的形态）"
            )

    # --- C4. 前端 on('X_result') 的 X 必须真实存在于后端 ---------------------
    for x in sorted(result_handlers):
        if x not in handlers:
            issues.append(
                f"[C4] 前端监听 '{x}_result'，但 server.R 无 app$on_message(\"{x}\") —— 拼写错误或后端已改名"
            )

    # --- C5. 后端每个 handler 要么被前端调用，要么显式登记豁免 ---------------
    for h in sorted(handlers):
        if h in sends:
            continue
        if h in HANDLER_ALLOW_UNUSED:
            continue
        issues.append(
            f"[C5] server.R 的 handler '{h}' 前端从未调用，且未登记在 HANDLER_ALLOW_UNUSED —— "
            f"疑似死代码（请接线或显式登记原因）"
        )

    # --- C6. 后端 app$send 的推送型消息，前端应有监听（informational） --------
    for b in sorted(back_sends):
        if b.startswith("__"):
            continue
        if b not in ons:
            issues.append(
                f"[C6] server.R 推送 '{b}'，但 app.js 无 rdesk.on('{b}') —— 推送无人接收"
            )

    # --- C7. 前端引用的 id 必须在 index.html 里真实存在 ----------------------
    # 死 id 的后果有两种，本检查**只判存在性、判不了是哪一种**：
    #   ① 无守卫 —— 后续 .value/.addEventListener 抛 TypeError，初始化中断；
    #   ② 有 `if (!el) return X` 守卫 —— 不崩，但永久退回兜底值（静默降级）。
    # 2026-10-27 实测：`plot-sankey-maxlevel` 属②（sankeyMaxPerLevel 有守卫，
    # 恒返 10，恰好等于包默认值）→ 原文案断言「会抛 TypeError」是**静态过度推断**。
    # 故文案改为并列两种后果，严重度交人工复核，不再一口咬定崩溃（铁律 108）。
    html_ids = set(RE_HTML_ID.findall(_strip_html_comments(index_html)))
    # 以拼接方式使用的 id 前缀（如 'page-' + name）不算静态引用
    concat_frags = set(RE_JS_ID_CONCAT.findall(js))
    refs: dict[str, int] = {}
    for m in list(RE_JS_ID_REF.finditer(js)) + list(RE_JS_ID_REF_Q.finditer(js)):
        ident = m.group(1)
        if ident in concat_frags:
            continue
        refs.setdefault(ident, js[: m.start()].count("\n") + 1)

    for ident in sorted(refs):
        if ident not in html_ids:
            issues.append(
                f"[C7] app.js:{refs[ident]} 引用了 '{ident}'，但 index.html 无 id=\"{ident}\" —— "
                f"死 id：$('{ident}') 返回 null —— 无守卫则抛 TypeError 中断初始化，"
                f"有守卫则永久退回兜底值（静默降级）；两种情况都该删掉该引用"
            )

    return issues


# ---------------------------------------------------------------------------
# 自测：每个用例都必须能被证伪
# ---------------------------------------------------------------------------
def _read(p: Path) -> str:
    return p.read_text(encoding="utf-8")


def main() -> int:
    verbose = "-v" in sys.argv
    missing = [p for p in (APP_JS, SERVER_R, INDEX_HTML) if not p.exists()]
    if missing:
        print("FATAL: 找不到源文件\n  " + "\n  ".join(str(p) for p in missing), file=sys.stderr)
        return 2

    real_js = _read(APP_JS)
    real_r = _read(SERVER_R)
    real_html = _read(INDEX_HTML)

    cases: list[tuple[str, str, str, str, bool]] = []

    def add(name, js, sr, html, expect_pass):
        cases.append((name, js, sr, html, expect_pass))

    # T1 真实文件必须全绿
    add("T1 真实文件（应全绿）", real_js, real_r, real_html, True)

    # T2 注回历史缺陷 send(...).then(...) —— 必须 FAIL
    add("T2 注回 .then 缺陷（应 FAIL）",
        real_js.replace("sendMsg('run_query', spec);",
                        "rdesk.send('run_query', spec).then(r => r);"),
        real_r, real_html, False)

    # T3 删掉 run_query_result 监听 —— 必须 FAIL
    add("T3 删掉 on('run_query_result')（应 FAIL）",
        re.sub(r"rdesk\.on\('run_query_result'[\s\S]*?\}\);", "", real_js, count=1),
        real_r, real_html, False)

    # T4 后端 handler 改名而前端未同步 —— 必须 FAIL
    add("T4 后端改名 run_query → run_query_v2（应 FAIL）",
        real_js, real_r.replace('app$on_message("run_query"', 'app$on_message("run_query_v2"'),
        real_html, False)

    # T5 前端监听拼写错 —— 必须 FAIL
    add("T5 前端拼错 run_query_resultt（应 FAIL）",
        real_js.replace("rdesk.on('run_query_result'", "rdesk.on('run_query_resultt'"),
        real_r, real_html, False)

    # T6 前端发一个后端不存在的消息 —— 必须 FAIL
    add("T6 前端多发 'reboot'（应 FAIL）",
        real_js.replace("sendMsg('run_plot', spec);",
                        "sendMsg('reboot', {});sendMsg('run_plot', spec);"),
        real_r, real_html, False)

    # T7 后端凭空多个 handler —— 必须 FAIL（C5 死代码）
    add("T7 后端凭空多个 handler gopher（应 FAIL）",
        real_js, real_r.replace('app$on_message("log_event"',
                                'app$on_message("gopher", function(payload) list())\n  app$on_message("log_event"'),
        real_html, False)

    # T8 fire-and-forget（log_event / __toast__ / __cancel_job__）不应被 C3 误报 —— 应 PASS
    add("T8 log_event/__toast__/__cancel_job__ 不算缺陷（应 PASS）",
        real_js, real_r, real_html, True)

    # T9 注释里的 .then 不应被误判 —— 应 PASS
    add("T9 注释中的 .then 不误报（应 PASS）",
        "// demo: rdesk.send('x', {}).then(y => y)\n" + real_js, real_r, real_html, True)

    # T10 注回非法对象键 OB.value:（历史语法错）—— 必须 FAIL
    add("T10 注回非法对象键 'OB.value:'（应 FAIL）",
        real_js.replace("'OB.value': +$('query-ob').value",
                        "OB.value: +$('query-ob').value"),
        real_r, real_html, False)

    # --- C7 的证伪用例 -----------------------------------------------------
    # T11 前端引用一个不存在的 id —— 必须 FAIL
    add("T11 前端改引 'query-ob-x'（应 FAIL）",
        real_js.replace("$('query-ob')", "$('query-ob-x')"),
        real_r, real_html, False)

    # T12 HTML 里删掉一个被引用的 id —— 必须 FAIL
    add("T12 index.html 删掉 id=\"plot-hint\"（应 FAIL）",
        real_js, real_r, real_html.replace('id="plot-hint"', 'id="plot-hint-typo"'), False)

    # T13 拼接构造的 id 不应被误判为死 id —— 应 PASS
    add("T13 拼接 id（'page-' + name）不误报（应 PASS）",
        real_js.replace("show($('page-' + name));",
                        "show($('page-query'));show($('page-' + name));"),
        real_r, real_html, True)

    # T14 HTML 注释里的 id 不算定义 —— 必须 FAIL
    add("T14 HTML 中被注释掉的 id 不算定义（应 FAIL）",
        real_js, real_r,
        real_html.replace('id="result-list"', '<!-- id="result-list" -->'), False)

    passed = failed = 0
    for name, js, sr, html, expect_pass in cases:
        issues = check(js, sr, html)
        got_pass = not issues
        ok = (got_pass == expect_pass)
        if ok:
            passed += 1
            if verbose:
                print(f"  PASS  {name}")
        else:
            failed += 1
            print(f"  FAIL  {name}")
            print(f"        期望 {'PASS' if expect_pass else 'FAIL'}，实际 {'PASS' if got_pass else 'FAIL'}")
            for i in issues[:5]:
                print(f"        - {i}")

    print(f"\n=== IPC 契约自测：PASS {passed} / FAIL {failed} （共 {len(cases)}）===")
    if failed:
        print("真实文件的问题：")
        for i in check(real_js, real_r, real_html):
            print(f"  - {i}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
