#!/usr/bin/env bash
# =============================================================================
# gui-app 测试统一入口（gui-app/tests/run-gui-tests.sh）
#
# 背景：gui-app/tests/ 下有 4 个测试文件，但此前没有统一入口 —— 每次都得手敲
#       长命令（还要记得带 R_PROFILE_USER / R_LIBS_USER / 正确 python），
#       极易漏项。而「漏跑一个检查项」＝「假通过」（MEMORY 铁律 28）。
#
# 覆盖（包侧测试不在此处，走 tools/run-tests.sh）：
#   0) JS 语法      node --check gui-app/www/js/app.js
#   1) IPC 契约     gui-app/tests/test-ipc-contract.py         （python）
#   1b) UI 契约     gui-app/tests/test-ui-contract.py          （python；B 路线 0 圆角/结构护栏）
#   2) 运行日志     gui-app/tests/test-log.R                   （R）
#   3) 查询入参     gui-app/tests/test-query-args.R            （R）
#   4) 适配层       gui-app/tests/test-adapter.R               （R）
#   5) 别名层       gui-app/tests/test-alias.R                 （R，P0 成分名别名）
#
# 设计约束（都是踩过的坑）：
#   - **不听 R 的退出码**：cli-exit-fix 的 reg.finalizer 无条件 q(status=0)
#     （铁律 31）→ 判定一律读**输出里的结论行**（RC_INTENT= / ALL_PASS / 计数）。
#   - **看不到成功标记 = 失败**（铁律 28：没检查项 ≠ 通过）。
#   - **不改全局 IFS**（铁律 27）：文件列表用 `while IFS= read -r` 逐行读，
#     而不是 `for x in $list`（项目根含空格 `D:/update new R`）。
#
# 用法（项目根目录下）：
#   bash gui-app/tests/run-gui-tests.sh
#   bash gui-app/tests/run-gui-tests.sh -v     # 打印每个文件的完整输出
# 输出：logs/_gui_test_summary.txt
# 退出码：0=全绿；1=有 FAIL；2=驱动自身报错
# =============================================================================
set -u

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT_DIR" || exit 2

RSCRIPT="${RSCRIPT:-D:/R/R-4.6.1/bin/Rscript.exe}"
PYTHON="${PYTHON:-D:/Tools/pyvenv/Scripts/python.exe}"
NODE_BIN="${NODE_BIN:-}"
CLI_FIX="D:/update new R/tools/cli-exit-fix.R"

OUT_DIR="$ROOT_DIR/logs"
TMP_DIR="$OUT_DIR/_gui_test_tmp"
SUMMARY="$OUT_DIR/_gui_test_summary.txt"
mkdir -p "$TMP_DIR" || exit 2

VERBOSE=0
[ "${1:-}" = "-v" ] && VERBOSE=1

# --- 前置校验（缺工具就明确报，绝不静默跳过 —— 铁律 28）---------------------
missing=0
[ -x "$RSCRIPT" ]  || { echo "[gui-tests] 缺 Rscript：$RSCRIPT" >&2; missing=1; }
[ -x "$PYTHON" ]   || { echo "[gui-tests] 缺 python ：$PYTHON"  >&2; missing=1; }
if [ -z "$NODE_BIN" ]; then
  for c in "C:/Users/12439/.workbuddy/binaries/node/versions/22.22.2-3/node.exe" node; do
    if command -v "$c" >/dev/null 2>&1 || [ -x "$c" ]; then NODE_BIN="$c"; break; fi
  done
fi
[ -f "$CLI_FIX" ]  || { echo "[gui-tests] 缺 cli-exit-fix：$CLI_FIX" >&2; missing=1; }
[ "$missing" -eq 0 ] || exit 2

export R_LIBS_USER="D:/R/library"
export R_PROFILE_USER="$CLI_FIX"

PASS_N=0; FAIL_N=0
RESULT_LINES=""

record() {  # $1=名称 $2=0/1(通过/失败) $3=备注
  if [ "$2" -eq 0 ]; then
    PASS_N=$((PASS_N + 1)); RESULT_LINES="${RESULT_LINES}$(printf '%-34s PASS  %s' "$1" "$3")"$'\n'
  else
    FAIL_N=$((FAIL_N + 1)); RESULT_LINES="${RESULT_LINES}$(printf '%-34s FAIL  %s' "$1" "$3")"$'\n'
  fi
}

# 判定规则：看不到任何成功标记 → 失败（铁律 28）
#
# ⚠️ 缺陷史（2026-09-28 实测）：原判定把裸中文词 `失败` 当作失败标记，
#    结果 test-alias.R 里一句**说明性标题**「否则偶发失败会被误判为数据问题」
#    就让 26/26 全绿的用例被判 FAIL —— 本应以「显式标记」判定，而不是
#    「输出里出现过某个词」。这正是铁律 27 的另一面：**假失败与假通过同样有害**
#    （假失败会让人去"修"没坏的东西，并逐渐不信任测试）。
#    现改为只认**结构化标记**：RC_INTENT / *_TEST_FAIL / PASS n / FAIL n / R 报错行。
verdict_r() {  # $1 = 输出文件；0=通过
  if grep -qE 'RC_INTENT=1|_TEST_FAIL|FAIL[[:space:]]+[1-9]|^Error|^Failure' "$1"; then return 1; fi
  if grep -qE 'RC_INTENT=0|ADAPTER_TEST_ALL_PASS|ALIAS_TEST_ALL_PASS|ENRICH_TEST_ALL_PASS|Test passed with|PASS[[:space:]]+[0-9]+' "$1"; then return 0; fi
  return 1
}

echo "[gui-tests] 根目录 : $ROOT_DIR"
echo "[gui-tests] Rscript: $RSCRIPT"
echo "[gui-tests] python : $PYTHON"
echo "[gui-tests] node   : ${NODE_BIN:-（未找到，跳过 JS 语法检查并计为失败）}"
echo

# --- 0) JS 语法 -------------------------------------------------------------
js_out="$TMP_DIR/0_node_check.txt"
if [ -n "$NODE_BIN" ]; then
  if "$NODE_BIN" --check gui-app/www/js/app.js > "$js_out" 2>&1; then
    record "0 JS 语法 (node --check)" 0 "app.js ok"
  else
    record "0 JS 语法 (node --check)" 1 "见 $js_out"
  fi
else
  echo "node 不可用" > "$js_out"
  record "0 JS 语法 (node --check)" 1 "node 缺失（铁律 28：无法检查 ≠ 通过）"
fi

# --- 1) IPC 契约 ------------------------------------------------------------
ipc_out="$TMP_DIR/1_ipc.txt"
"$PYTHON" gui-app/tests/test-ipc-contract.py -v > "$ipc_out" 2>&1
ipc_rc=$?
if [ "$ipc_rc" -eq 0 ] && grep -q "FAIL 0" "$ipc_out"; then
  record "1 IPC 契约 (test-ipc-contract)" 0 "$(grep -o '共 [0-9]*' "$ipc_out" | tail -1)"
else
  record "1 IPC 契约 (test-ipc-contract)" 1 "rc=$ipc_rc，见 $ipc_out"
fi

# --- 1b) UI 契约（2026-12-18 B 路线：0 圆角 / 结构 / A11y 静态护栏）----------
ui_out="$TMP_DIR/1b_ui.txt"
"$PYTHON" gui-app/tests/test-ui-contract.py -v > "$ui_out" 2>&1
ui_rc=$?
if [ "$ui_rc" -eq 0 ] && grep -q "FAIL 0" "$ui_out"; then
  record "1b UI 契约 (test-ui-contract)" 0 "$(grep -o '共 [0-9]*' "$ui_out" | tail -1)"
else
  record "1b UI 契约 (test-ui-contract)" 1 "rc=$ui_rc，见 $ui_out"
fi

# --- 2~4) R 测试（逐行读文件列表，不改 IFS —— 铁律 27）----------------------
r_files="gui-app/tests/test-log.R
gui-app/tests/test-query-args.R
gui-app/tests/test-adapter.R
gui-app/tests/test-alias.R
gui-app/tests/test-enrich.R"

r_idx=2
while IFS= read -r f; do
  [ -z "$f" ] && continue
  name="$(basename "$f" .R)"
  out="$TMP_DIR/${r_idx}_${name}.txt"
  ( cd "$ROOT_DIR" && "$RSCRIPT" --vanilla "$f" ) > "$out" 2>&1
  if verdict_r "$out"; then
    note="$(grep -E 'RC_INTENT=|ADAPTER_TEST_ALL_PASS|Test passed with|PASS [0-9]+ / FAIL [0-9]+' "$out" | tail -1)"
    record "$r_idx $name" 0 "${note:0:52}"
  else
    record "$r_idx $name" 1 "见 $out"
  fi
  r_idx=$((r_idx + 1))
done <<EOF
$r_files
EOF

# --- 汇总 -------------------------------------------------------------------
{
  echo "=== gui-app 测试汇总  $(date '+%Y-%m-%d %H:%M:%S') ==="
  printf '%s' "$RESULT_LINES"
  echo
  echo "PASS $PASS_N / FAIL $FAIL_N （共 $((PASS_N + FAIL_N))）"
} | tee "$SUMMARY"

if [ "$VERBOSE" -eq 1 ]; then
  echo
  echo "---------- 各文件输出 ----------"
  for o in "$TMP_DIR"/*.txt; do
    [ -f "$o" ] || continue
    echo "===== $(basename "$o") ====="
    tail -20 "$o"
  done
fi

echo
echo "[gui-tests] 明细输出：$TMP_DIR"
echo "[gui-tests] 汇总    ：$SUMMARY"
[ "$FAIL_N" -eq 0 ] || exit 1
exit 0
