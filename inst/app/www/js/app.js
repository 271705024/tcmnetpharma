// ============================================================================
// TCMNP GUI 前端逻辑 (app.js)
//
// RDesk 契约（2026-09-28 依官方模板与 4 份 rdesk.js 实现核定）：
//   - 发消息：rdesk.send("<type>", payload)        —— **无返回值（不返回 Promise）**
//   - 收响应：rdesk.on("<type>_result", handler)   —— 后端 handler 返回的 list
//   - 加载态：rdesk.on("__loading__", s => ...)    —— RDesk 自带遮罩：
//              s.progress     -> 进度条（后端 async_progress() 上报）
//              s.cancellable  -> 显示 Cancel 按钮
//              s.job_id       -> 取消时要回传的任务号
//   - 取消：rdesk.send("__cancel_job__", { job_id })
//   - Toast：rdesk.on("__toast__", { message, type, duration_ms })
//
// ⚠️ 历史缺陷（都已在 logs/operations-2026-09-28.md 留档）：
//   1. 本文件曾写 `rdesk.send(...).then(...)` —— send 返回 undefined，
//      `undefined.then` 抛 TypeError，且从未注册任何 `*_result` 监听
//      → 点击后完全无反应（后端其实执行了）。契约自测见 tests/test-ipc-contract.py。
//   2. 曾自带一个 z-index:1000 的遮罩，而 RDesk 原生遮罩是 z-index:9999
//      → 自带的完全被盖住，纯冗余。现改为**只用 RDesk 原生遮罩**
//      （自带进度条 + Cancel），并额外自建「看门狗超时」以防后端无响应。
// ============================================================================

// ---------- 超时预算（毫秒）----------
// 依据 2026-09-28 实测：查询 0.6~1.3 s；绘图首次含冷启 ~1~3 s。
// 取 60x / 60x 余量，避免慢机器误判；超时后**不杀任务**，只提示并给出可操作选择。
const TIMEOUT_MS = { query: 60000, plot: 180000, enrich: 180000, enrich_plot: 180000,
                     topo: 300000, topo_plot: 180000, precheck: 60000 };
// 「继续等待」最多延长次数。富集放宽到 10 次：勾了 KEGG 时首次要联网拉 2-3 MB，
// 本机实测可能 10-25 分钟（1.9 KB/s），3 分钟首超只是提醒，不能就此打断。
const MAX_EXTEND = 3;
const MAX_EXTEND_BY_KIND = { enrich: 10 };

// ---------- 会话状态 ----------
const state = {
  lastQueryResult: null,   // 最近一次查询结果 { cols, rows }（兼容保留）
  // 数据集总线（2026-10-20 重构）：查询 / 交集 / 富集 每次产出都入列，
  // 绘图页与拓扑页从中**按数据形状**选 —— 解决「多次查询后拿不到前面的结果」。
  // 每条：{ id, label, shape, cols, rows, at }
  datasets: [],
  lastQueryFn: null,
  intersectVenn: null,     // 交集两侧全集 { herb[], disease[], both }（供韦恩图）
  enrichResult: null,      // 最近一次富集结果 { cols, rows }
  topoResult: null,        // 最近一次拓扑结果 { centrality, modules }（均为 { cols, rows }）
  results: [],             // 结果页汇总
  reqSeq: 0,
  pending: null,           // { id, kind, fn, timer, extended }
  jobId: null,             // 当前后端任务的 job_id（来自 __loading__）
  backend: null,           // 后端 async 后端：'callr'(可真停) | 'mirai'(仅抑制回调)
  contract: {},            // 各绘图函数的列契约（来自后端 app_info）
  enrichContract: {},      // 富集绘图契约（含 styles 白名单，来自 app_info）
  paletteCatalog: [],      // 配色目录（name/label/source/kind，来自 app_info）
  pendingPlotSpec: null,   // 画前预检后待确认的绘图 spec（网络类图二次确认用）
  figSeq: 0,               // 2026-12-18 B 路线：图注图号（本次会话自增）
  lastPlot: null           // 2026-12-18 B 路线：最近一次成功出图的图注元数据
};

// ---------- 工具 ----------
function $(id) { return document.getElementById(id); }
function show(el) { if (el) el.classList.remove('hidden'); }
function hide(el) { if (el) el.classList.add('hidden'); }

// 2026-12-18 B 路线 J6：禁用原因写进 title；启用时清掉旧原因（初始禁用按钮的 title 在 HTML 里）
function enableBtn(el) { if (!el) return; el.disabled = false; el.removeAttribute('title'); }
function setBtnDisabled(el, disabled, reason) {
  if (!el) return;
  el.disabled = !!disabled;
  if (disabled) el.title = reason || '';
  else el.removeAttribute('title');
}

// HTML 转义：必须覆盖 & < > " ' 五个字符。
// 2026-12-19 安全加固：原先只转 & < >，缺 " 与 '。而本文件多处把值放进
// **双引号 HTML 属性**（cellHtml 的 title="..."、<option value="..." title="...">），
// 值里含 " 就能逃逸属性边界注入事件处理器（XSS）。
// 数据侧已实证存在含 " 的真实值（compat.Molecule_name 21 个、
// etcm2_mol_adme.ingredient_name_norm 91 个超长值），当前恰好都 ≤60 字符
// 走文本分支故未触发，但一旦有 >60 字符含 " 的值进结果表即刻成立 → 必须转义。
function escapeHtml(s) {
  return String(s == null ? '' : s)
    .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;').replace(/'/g, '&#39;');
}

function stamp() {
  const d = new Date(), p = n => String(n).padStart(2, '0');
  return `${d.getFullYear()}${p(d.getMonth() + 1)}${p(d.getDate())}-${p(d.getHours())}${p(d.getMinutes())}${p(d.getSeconds())}`;
}

// ---------- 日志：所有异常与关键动作都上报后端落盘 ----------
// 后端 log_event handler 写入 %LOCALAPPDATA%/tcmnetpharma/logs/gui-YYYYMMDD.log
function logEvent(level, event, detail) {
  try { rdesk.send('log_event', { level: level, event: event, detail: detail || {} }); }
  catch (e) { /* 日志通道自身失败不得再抛，避免递归 */ }
}

// 统一发送出口：send 是同步调用且不返回 Promise，用 try 捕获真实异常
function sendMsg(type, payload) {
  try {
    rdesk.send(type, payload);
    return true;
  } catch (e) {
    logEvent('ERROR', 'send_fail', { type: type, err: String(e) });
    return false;
  }
}

window.addEventListener('error', function (ev) {
  logEvent('ERROR', 'js_error', {
    msg: String(ev.message),
    src: String(ev.filename) + ':' + ev.lineno + ':' + ev.colno
  });
});
window.addEventListener('unhandledrejection', function (ev) {
  logEvent('ERROR', 'js_rejection', { reason: String(ev.reason) });
});

// ---------- 加载态：只记录 job_id，不再自建遮罩 ----------
// RDesk 的 www/rdesk.js 已注册原生遮罩（进度条 + Cancel），z-index 9999。
// 进度该写到「当前在跑的那个请求」所属的页面。
// ⚠️ 2026-10-19 修：原来**固定**写 query + plot 两个页，而富集页（enrich-status）
//    与拓扑页（topo-status）各有自己的状态元素 → 那两页永远收不到进度，
//    用户只看到一句静止的"富集分析中…"。实测富集耗时约 20 秒且与基因数几乎
//    无关（固定开销），没有阶段反馈就无法区分"还在算"与"卡死"。
const STATUS_PAGE = {
  query: 'query', plot: 'plot',
  enrich: 'enrich', enrich_plot: 'enrich',
  topo: 'topo', topo_plot: 'topo',
  intersect_ppi: 'intersect'   // PPI 子网由交集页发起，状态也写回交集页
};
rdesk.on('__loading__', function (s) {
  if (s && s.active) {
    if (s.job_id) state.jobId = s.job_id;
    const kind = (state.pending && state.pending.kind) || 'query';
    const page = STATUS_PAGE[kind] || 'query';
    const msg = s.message || '处理中…';
    setStatus(page, 'running',
      (typeof s.progress === 'number')
        ? msg + '（' + Math.round(s.progress) + '%）'
        : msg);
  } else {
    state.jobId = null;
  }
});

// ---------- 应用信息（后端 on_ready 推送） ----------
rdesk.on('app_info', function (info) {
  if (!info) return;
  state.contract = info.plot_contract || {};
  state.enrichContract = info.enrich_plot_contract || {};
  state.paletteCatalog = normalizeCatalog(info.palette_catalog);
  const bi0 = info.build_info || {};
  state.backend = bi0.async_backend || null;
  state.appVersion = bi0.version || null;   // 导出文件名带版本，见 withVersion()
  const el = $('about-info');
  if (el) {
    const bi = info.build_info || {};
    let html = '<p>版本：' + escapeHtml(bi.version || '未知') + '</p>';
    html += '<p>构建标识：<code>' + escapeHtml(bi.build_id || '') + '</code></p>';
    html += '<p>数据版本：<code>' + escapeHtml(bi.data_version || '') + '</code></p>';
    if (bi.async_backend) {
      html += '<p>任务后端：<code>' + escapeHtml(bi.async_backend) + '</code></p>';
    }
    // 2026-10-28 修正：原写「TCMSP / HERB 2.0 / BATMAN 2.0 / ETCM2 / TTD / ChEMBL」——
    // TTD 是 All rights reserved、**不随包分发**，列在此处属失实；且漏掉 STRING / TRRUST /
    // Open Targets / SymMap 与三套基因集。此处只给概览，明细交给下方「数据来源与许可」面板。
    html += '<p class="muted">数据来源：9 个上游数据库 + 3 套基因集（不含 TTD / KEGG；逐源许可与用途见下方「数据来源与许可」）</p>';
    el.innerHTML = html;
  }
  refreshPlotHint();
  refreshStyleOptions();
  refreshPaletteOptions();
  logEvent('INFO', 'app_info_rendered', { version: (info.build_info || {}).version || '' });
});

// ---------- 导航 ----------
function switchPage(name) {
  document.querySelectorAll('.nav-btn').forEach(b => {
    const on = b.dataset.page === name;
    b.classList.toggle('active', on);
    if (on) b.setAttribute('aria-current', 'page'); else b.removeAttribute('aria-current');
  });
  document.querySelectorAll('.page').forEach(p => hide(p));
  show($('page-' + name));
  if (name === 'result') {
    const re = $('result-empty');
    if (re) { state.results.length ? hide(re) : show(re); }
  }
  // 切到绘图/拓扑页时重算一次「这份数据能画哪些图」——
  // 否则在别的页面改了数据源、切回来时下拉还是旧的可用状态。
  if (name === 'plot') {
    refreshPlotTypeAvailability();
    refreshPlotFields();
    refreshMakePpiBtn();
  }
  if (name === 'topo') { refreshTopoHint(); }
}
document.querySelectorAll('.nav-btn').forEach(b =>
  b.addEventListener('click', () => switchPage(b.dataset.page)));

// ---------- 状态提示条 ----------
// 2026-12-18 B 路线 J1：成功条常驻到本页下次操作（去掉 2.5s autoClear）；
// 五态必带文字前缀：进行中 / 完成 / 需注意 / 失败 / 超时（文案已含关键词则不加）。
const STATUS_PREFIX = { running: '进行中', ok: '完成', warn: '需注意', error: '失败', timeout: '超时' };
function withStatusPrefix(kind, text) {
  const s = String(text == null ? '' : text);
  const kw = STATUS_PREFIX[kind];
  if (!s || !kw || s.indexOf(kw) >= 0) return s;
  return kw + '：' + s;
}
function setStatus(page, kind, text, opts) {
  const el = $(page + '-status');
  if (!el) return;
  el.textContent = withStatusPrefix(kind, text);
  el.className = 'status-line' + (kind ? ' status-' + kind : '');
  if (text) show(el); else hide(el);
}
const OK_CLEAR = {};   // 兼容旧调用点；autoClear 已移除（2026-12-18 J1）

// ---------- 数据集总线 ----------
// 形状判定：决定「这份数据能画哪些图」（与后端契约的 shape 字段对应）
function detectShape(cols) {
  const c = cols || [];
  const has = x => c.indexOf(x) >= 0;
  if (has('node1') && has('node2')) return 'ppi';
  if (has('TF') && has('Target')) return 'tf';
  if (has('Description') && has('p.adjust')) return 'enrich';
  if (has('gene') && has('source')) return 'venn2';
  if (has('herb') && has('molecule') && has('target')) return 'network3';
  if (has('target_symbol')) return 'targets';
  return 'table';
}

// 2026-12-19 A：表的「总行数」——大表到前端只有前 500 行预览 + total_rows + ref
function tableTotal(t) {
  if (!t) return 0;
  return (t.total_rows != null) ? t.total_rows : ((t.rows || []).length);
}

// 从数据行里抽出「富集来源」集合（go / kegg / reactome / wikipathways），
// 供绘图页两级联动判断「这份富集结果能画哪些来源专属的图」（如 pathway_ccplot
// 只吃 reactome/wikipathways）。无 source 列返回空数组。
function detectSources(table) {
  if (table && Array.isArray(table.sources) && table.sources.length) return table.sources.slice();
  const cols = (table && table.cols) || [];
  const rows = (table && table.rows) || [];
  if (cols.indexOf('source') < 0) return [];
  const seen = {};
  rows.forEach(function (r) {
    const v = r && r.source;
    if (v && !seen[v]) seen[v] = true;
  });
  return Object.keys(seen);
}

// 推入数据集（最多保留 10 条；同 label 覆盖旧条目，避免重复堆叠）
function pushDataset(label, table, shapeOverride) {
  if (!table || !table.rows || !table.rows.length) return null;
  const shape = shapeOverride || detectShape(table.cols);
  const id = 'ds' + (++state.reqSeq) + '_' + Date.now().toString(36);
  const idx = state.datasets.findIndex(d => d.label === label);
  const rec = {
    id: id, label: label, shape: shape,
    cols: table.cols || [], rows: table.rows,
    total_rows: (table.total_rows != null) ? table.total_rows : table.rows.length,
    ref: table.ref || null,
    gene_col: table.gene_col || null,
    genes: table.genes || null,
    sources: detectSources(table),
    at: new Date().toLocaleTimeString('zh-CN', { hour12: false })
  };
  if (idx >= 0) state.datasets[idx] = rec; else state.datasets.unshift(rec);
  if (state.datasets.length > 10) state.datasets.length = 10;
  refreshDatasetOptions();
  return rec;
}

// 把富集结果按 source 列拆成多条数据集，每条只含一个来源的行。
// 返回 { go: dsId, kegg: dsId, ..., _all: dsId } 映射（供跳转按钮定位）。
// boss 拍板（2026-10-24）：不同来源分开出图，不再合成一张大表 —— 否则
// GO/KEGG/Reactome/WikiPathways 的富集项（各自独立多重校正、背景注释集不同）
// 会混进同一张柱状/气泡图，既不可比又视觉爆炸。
function splitEnrichBySource(table) {
  const cols = (table && table.cols) || [];
  const rows = (table && table.rows) || [];
  const srcIdx = cols.indexOf('source');
  const map = {};
  if (!rows.length) { map._all = null; return map; }
  // 按来源分组行（保持原始行序）
  const bySource = {};
  rows.forEach(function (r) {
    const v = (srcIdx >= 0 && r && r.source) ? r.source : 'other';
    if (!bySource[v]) bySource[v] = [];
    bySource[v].push(r);
  });
  // 每个来源 push 一条独立数据集
  Object.keys(bySource).forEach(function (s) {
    const label = '富集结果 · ' + (ENRICH_SOURCE_LABEL[s] || s);
    const ds = pushDataset(label, { cols: cols, rows: bySource[s] }, 'enrich');
    if (ds) map[s] = ds.id;
  });
  map._all = map[Object.keys(bySource)[0]] || null;
  return map;
}

// 把数据集填进两个「数据来源」下拉（保留内置示例项）
function refreshDatasetOptions() {
  ['plot-source', 'topo-source'].forEach(function (sid) {
    const sel = $(sid);
    if (!sel) return;
    Array.prototype.slice.call(sel.querySelectorAll('option[data-ds]'))
      .forEach(function (o) { o.remove(); });
    state.datasets.forEach(function (d) {
      const o = document.createElement('option');
      o.value = d.id;
      o.setAttribute('data-ds', '1');
      o.textContent = d.label + '（' + ((d.total_rows != null) ? d.total_rows : d.rows.length) + ' 行）';
      sel.appendChild(o);
    });
  });
}

function selectedDataset(sourceId) {
  const sel = $(sourceId || 'plot-source');
  if (!sel || sel.value === 'sample') return null;
  return state.datasets.filter(d => d.id === sel.value)[0] || null;
}

// ---------- 请求生命周期（含看门狗超时 + 迟到响应丢弃）----------
function beginReq(kind, fn, label) {
  const id = ++state.reqSeq;
  state.pending = { id: id, kind: kind, fn: fn, timer: null, extended: 0 };
  armWatchdog(id, kind);
  setStatus(kind, 'running', label || '处理中…');
  logEvent('INFO', kind + '_send', { fn: fn, req_id: id });
  return id;
}

function armWatchdog(id, kind) {
  const limit = TIMEOUT_MS[kind] || 60000;
  if (state.pending && state.pending.timer) clearTimeout(state.pending.timer);
  state.pending.timer = setTimeout(() => onTimeout(id, kind, limit), limit);
}

function endReq(reqId) {
  // 后端回传 req_id 时可用于精确丢弃过期响应；无 req_id 时按 kind 兜底
  if (!state.pending) return true;
  if (reqId != null && state.pending.id !== reqId) {
    logEvent('WARN', 'stale_result_dropped', { req_id: reqId, pending: state.pending.id });
    return false;
  }
  clearTimeout(state.pending.timer);
  state.pending = null;
  return true;
}

function onTimeout(id, kind, limit) {
  if (!state.pending || state.pending.id !== id) return;
  const secs = Math.round(limit / 1000);
  state.pending.timedOut = true;
  logEvent('ERROR', kind + '_timeout', {
    req_id: id, fn: state.pending.fn, limit_sec: secs,
    job_id: state.jobId || ''
  });
  // 不自动放弃：给「继续等待 / 取消任务」两个明确出口
  const el = $(kind + '-status');
  if (el) {
    el.className = 'status-line status-timeout';
    el.innerHTML = '超时：已超过 ' + secs + ' 秒仍未返回（任务可能仍在后台运行）。' +
      '<button class="btn tiny" data-act="wait">继续等待</button>' +
      '<button class="btn tiny danger" data-act="cancel">取消任务</button>';
    el.querySelector('[data-act="wait"]').onclick = () => {
      if (!state.pending) return;
      const maxExt = MAX_EXTEND_BY_KIND[kind] || MAX_EXTEND;
      if (state.pending.extended >= maxExt) {
        setStatus(kind, 'timeout', '已达最大延长次数，请取消任务或关闭窗口。');
        return;
      }
      state.pending.extended++;
      setStatus(kind, 'running', '继续等待中…（已延长 ' + state.pending.extended + '/' + maxExt + '）');
      armWatchdog(id, kind);
    };
    el.querySelector('[data-act="cancel"]').onclick = () => cancelCurrent(kind);
    show(el);
  }
}

function cancelCurrent(kind) {
  const jid = state.jobId;
  const realKill = (state.backend === 'callr');
  logEvent('WARN', (kind || 'task') + '_cancel_requested',
           { job_id: jid || '', backend: state.backend || '' });
  if (jid) {
    sendMsg('__cancel_job__', { job_id: jid });
    // 措辞必须与后端实际能力一致，不能骗用户（app.R 做了能力探测）
    setStatus(kind, 'timeout', realKill
      ? '已取消：后台任务进程已终止。'
      : '已取消等待：当前后端无法中断后台计算（仅停止回显），任务会在后台自行结束。');
  } else {
    setStatus(kind, 'timeout', '未拿到任务号，无法取消；请关闭窗口后重试。');
  }
  if (state.pending) { clearTimeout(state.pending.timer); state.pending = null; }
}

// ---------- 查询页：动态显隐字段 ----------
function refreshQueryFields() {
  const mode = $('query-mode').value;
  const needType = (mode === 'herb_target');
  const needAdme = (mode === 'herb_target' || mode === 'target_herb');
  const needDiseaseType = (mode === 'disease_target');
  const needMinScore = (mode === 'disease_target');
  needType ? show($('field-type')) : hide($('field-type'));
  needAdme ? show($('field-ob')) : hide($('field-ob'));
  needAdme ? show($('field-dl')) : hide($('field-dl'));
  needDiseaseType ? show($('field-disease-type')) : hide($('field-disease-type'));
  needMinScore ? show($('field-min-score')) : hide($('field-min-score'));
}
$('query-mode').addEventListener('change', refreshQueryFields);

// OB/DL 滑杆实时显示
$('query-ob').addEventListener('input', e => $('ob-val').textContent = e.target.value);
$('query-dl').addEventListener('input', e => $('dl-val').textContent = e.target.value);
$('query-min-score').addEventListener('input', e => $('min-score-val').textContent = e.target.value);

// 查询参数组装
function buildQueryArgs() {
  const mode = $('query-mode').value;
  const kw = $('query-keyword').value.trim();
  if (!kw) return null;
  const words = kw.split(/[,，、\s]+/).filter(Boolean);

  switch (mode) {
    case 'herb_target':
      return { fn: 'herb_target', args: {
        herb: words, type: $('query-type').value,
        'OB.value': +$('query-ob').value, 'DL.value': +$('query-dl').value } };
    case 'target_herb':
      return { fn: 'target_herb', args: {
        gene: words, 'OB.value': +$('query-ob').value, 'DL.value': +$('query-dl').value } };
    case 'disease_target':
      return { fn: 'disease_target', args: {
        disease: words,
        type: $('query-disease-type').value,
        match: 'exact',
        min_score: +$('query-min-score').value } };
    case 'molecule_serch':
      return { fn: 'molecule_serch', args: { molecule: words } };
    case 'target_serch':
      return { fn: 'target_serch', args: { target: words } };
    default:
      return null;
  }
}

// 查询执行（不接 then —— 结果走 on('run_query_result')）
$('btn-query').addEventListener('click', () => {
  const spec = buildQueryArgs();
  if (!spec) { toast('请输入查询关键词', 'warning'); return; }
  const id = beginReq('query', spec.fn, '查询中…');
  spec.req_id = id;
  sendMsg('run_query', spec);
});

rdesk.on('run_query_result', function (res) {
  const stale = !endReq(res && res.req_id);
  const fn = (res && res.fn) || '';
  logEvent('INFO', 'query_result', {
    fn: fn,
    ok: !!(res && res.ok),
    rows: (res && res.table) ? tableTotal(res.table) : 0,
    error: (res && res.error) || '',
    stale: stale
  });
  if (stale) return;
  handleQueryResult(res, fn);
});

function handleQueryResult(res, fn) {
  if (!res || res.ok !== true) {
    const msg = (res && res.error) || '未知错误';
    setStatus('query', 'error', '查询失败：' + msg);
    return;
  }
  const t = res.table || { cols: [], rows: [] };
  const total = tableTotal(t);
  renderTable('query-table', t);
  $('query-count').textContent = total + ' 行';
  if (total === 0) {
    const hints = res.hints || [];
    let msg = '无匹配结果。';
    if (hints.length) {
      msg += '数据集中最接近的是：' + hints.slice(0, 8).join('、');
    } else if (fn === 'herb_target') {
      msg += '拼音请用连写（如 mahuang，不要写成 ma huang），或改用中文名。';
    } else {
      msg += '请检查关键词拼写，或换个说法再试。';
    }
    setStatus('query', 'warn', msg);
    return;
  }
  let okMsg = '完成：' + total + ' 行（' + t.cols.length + ' 列）';
  // P0 成分名别名：后端把缩写/外部库编号替换成了 PubChem 规范名（如 GBGB -> 规范名）。
  // 这里如实告知用户「名字被规范化过」，避免与原库对不上时误以为数据错了。
  const nAlias = Number(res.alias_replaced || 0);
  if (nAlias > 0) {
    okMsg += '；其中 ' + nAlias + ' 行成分为缩写或外部库编号，已显示为 PubChem 规范名';
  }
  setStatus('query', 'ok', okMsg, OK_CLEAR);
  state.lastQueryResult = t;
  state.lastQueryFn = fn;
  pushDataset('查询 · ' + fn, t);   // 人总线（多次查询都保留）
  addResult({
    type: 'table', title: '查询结果 · ' + fn, table: t,
    filename: 'tcmnp_' + fn + '_' + stamp() + '.csv'
  });
  enableBtn($('btn-query-export'));
  refreshPlotFields();
}

// 单元格展示：PubChem 规范名常很长（本表 482/1023 条 >80 字符，最长 511），
// 直接渲染会把表格撑破。故 >60 字符**截断显示**，完整值放 title 属性
// （鼠标悬停可见）—— 导出 CSV 用的仍是完整值（state.lastQueryResult 未被改）。
const CELL_MAX = 60;
function cellHtml(v, cls) {
  const full = (v === null || v === undefined) ? '' : String(v);
  const attr = cls ? ' class="' + cls + '"' : '';
  if (full.length <= CELL_MAX) return '<td' + attr + '>' + escapeHtml(full) + '</td>';
  return '<td' + attr + ' title="' + escapeHtml(full) + '">' +
         escapeHtml(full.slice(0, CELL_MAX - 3)) + '…</td>';
}

// 列类型（2026-12-18 J2）：数值列右对齐 + 等宽数字；ID 列等宽左对齐；其余文本左对齐。
const NUM_RE = /^[+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?%?$/;
const ID_HEAD_RE = /(^|_)(id|ensembl|symbol|gene|molecule|node)$/;
function colClassOf(header, rows, colName) {
  const h = String(header == null ? '' : header).trim().toLowerCase();
  if (ID_HEAD_RE.test(h)) return 'id';
  const vals = [];
  for (let i = 0; i < rows.length && vals.length < 40; i++) {
    const v = rows[i] ? rows[i][colName] : null;
    if (v !== null && v !== undefined && String(v).trim() !== '') vals.push(String(v).trim());
  }
  if (!vals.length) return '';
  let numN = 0, idN = 0;
  for (let i = 0; i < vals.length; i++) {
    if (NUM_RE.test(vals[i])) numN++;
    if (/^(MOL\d+|ENSG\d+|ENSMUSG\d+|ENSP\d+|hsa\d+|ko\d+|mmu\d+)/i.test(vals[i])) idN++;
  }
  if (numN >= Math.ceil(vals.length * 0.8)) return 'num';
  if (idN >= Math.ceil(vals.length * 0.5)) return 'id';
  return '';
}

// 通用表格渲染
function renderTable(tableId, t) {
  const thead = document.querySelector('#' + tableId + ' thead');
  const tbody = document.querySelector('#' + tableId + ' tbody');
  if (!thead || !tbody) return;
  const cols = t.cols || [];
  const rows = t.rows || [];
  const cls = cols.map(function (c, i) { return colClassOf(c, rows, c); });
  thead.innerHTML = '<tr>' + cols.map(function (c, i) {
    return '<th' + (cls[i] ? ' class="' + cls[i] + '"' : '') + '>' + escapeHtml(c) + '</th>';
  }).join('') + '</tr>';
  tbody.innerHTML = rows.slice(0, 500).map(function (r) {
    return '<tr>' + cols.map(function (c, i) { return cellHtml(r[c], cls[i]); }).join('') + '</tr>';
  }).join('');

  // 宽表（≥8 列）冻结首列；与 .sticky-col 规则配套
  const table = document.getElementById(tableId);
  const wrap = table ? table.closest('.table-wrap') : null;
  if (wrap) { if (cols.length >= 8) wrap.classList.add('sticky-col'); else wrap.classList.remove('sticky-col'); }

  // 500 行截断提示放表外（不在表体最底部的假行里）；A 路线后 rows 只到预览 500 行，
  // 是否还有更多行要看 total_rows（而不是 rows.length）
  const totalRows = (t && t.total_rows != null) ? t.total_rows : rows.length;
  let note = document.querySelector('.table-note[data-table="' + tableId + '"]');
  if (totalRows > rows.length) {
    if (!note) {
      note = document.createElement('p');
      note.className = 'table-note';
      note.setAttribute('data-table', tableId);
      if (wrap && wrap.parentNode) wrap.parentNode.insertBefore(note, wrap.nextSibling);
    }
    note.textContent = '仅显示前 500 行，完整数据请导出 CSV';
  } else if (note && note.parentNode) {
    note.parentNode.removeChild(note);
  }
}

// ---------- 绘图页 ----------
function refreshPlotFields() {
  const t = $('plot-type').value;
  // bar_plot 已于 2026-10-23 从绘图页下线（与富集页 go_barplot 重复且能力更弱），
  // 故 sortby 下拉不再有服务对象；保留字段是为了不牵动下方 show/hide 结构。
  const top = ['bubble_plot', 'degree_plot', 'dot_plot', 'cir_plot',
               'go_barplot', 'go_dotplot'];
  const sortby = [];
  const layout = ['tcm_net'];
  const color = ['tcm_net', 'bubble_plot'];
  const venntype = ['venn_plot'];
  // 网络筛选参数区（2026-10-23 P2）：tcm_net / ppi_plot 共用；桑基图单独一层
  const netparams = ['tcm_net', 'ppi_plot'];
  const sankeyparams = ['tcm_sankey'];
  // 通路弦图参数区（2026-10-24）：top 预设 + 基因标签档位
  const ccplot = ['pathway_ccplot'];
  top.includes(t) ? show($('plot-field-top')) : hide($('plot-field-top'));
  sortby.includes(t) ? show($('plot-field-sortby')) : hide($('plot-field-sortby'));
  layout.includes(t) ? show($('plot-field-layout')) : hide($('plot-field-layout'));
  color.includes(t) ? show($('plot-field-color')) : hide($('plot-field-color'));
  venntype.includes(t) ? show($('plot-field-venn-type')) : hide($('plot-field-venn-type'));
  netparams.includes(t) ? show($('plot-field-netparams')) : hide($('plot-field-netparams'));
  sankeyparams.includes(t) ? show($('plot-field-sankeyparams')) : hide($('plot-field-sankeyparams'));
  // 桑基三层下拉：显示时按当前数据集的列填充（数据源换了要重填）
  if (sankeyparams.includes(t)) {
    const d = selectedDataset('plot-source');
    fillSankeyColOptions(d ? (d.cols || []) : []);
  }
  ccplot.includes(t) ? show($('plot-field-ccplot')) : hide($('plot-field-ccplot'));
  refreshPlotHint();
  refreshStyleOptions();
  refreshPaletteOptions();
}
// 按数据集形状过滤可选图型（2026-10-20）：选了「靶点列表」就只留能吃它的图，
// 避免"选了图才发现列不匹配"。内置示例不过滤（每图都有自己的示例数据）。
// 图型 → 能吃的数据形状。
// ⚠️ 为什么不直接读后端契约：2026-10-20 实测发现 **R 的 named list 传到前端后
// 按键取不到**（`state.contract[fn]` 为 undefined）→ 过滤逻辑退化成"全放行"，
// 用户能用「富集结果」去画 PPI（报缺 node1/node2）。契约里确实有这个字段
// （app_info_fail = 0，后端发成功了），但前端不能把可用性押在它上面。
// 故这里保留一份**最小兜底表**，契约有值优先用契约。
const PLOT_SHAPE = {
  tcm_net: 'network3', degree_plot: 'network3', tcm_sankey: 'network3',
  ppi_plot: 'ppi', tf_cirplot: 'tf',
  cir_plot: 'enrich', venn_plot: 'venn2'
};

function refreshPlotTypeAvailability() {
  const d = selectedDataset('plot-source');
  const shape = d ? d.shape : null;
  const srcs = d ? (d.sources || []) : [];
  const sel = $('plot-type');
  if (!sel) return;
  let firstOk = null;
  const enabled = [];
  Array.prototype.slice.call(sel.options).forEach(function (o) {
    const spec = state.contract[o.value] || {};
    const need = spec.shape || PLOT_SHAPE[o.value] || null;
    const okShape = !shape || !need || need === shape;
    // 来源限制（2026-10-23）：pathway_ccplot 只吃 reactome/wikipathways；
    // go_barplot/go_dotplot/cir_plot 吃任意富集来源。spec.sources 缺省 = 不限来源。
    let okSrc = true;
    if (okShape && shape === 'enrich' && spec.sources && spec.sources.length) {
      okSrc = spec.sources.some(s => srcs.indexOf(s) >= 0);
    }
    const ok = okShape && okSrc;
    o.disabled = !ok;
    if (ok) { enabled.push(o.value); if (!firstOk) firstOk = o; }
  });
  const cur = sel.options[sel.selectedIndex];
  if (cur && cur.disabled && firstOk) sel.value = firstOk.value;
  // 留痕：以后排查「为什么某个图能/不能选」直接看日志
  logEvent('INFO', 'plot_filter', { shape: shape || 'sample', srcs: srcs.join(','), enabled: enabled.join(',') });
}

$('plot-type').addEventListener('change', refreshPlotFields);
$('plot-source').addEventListener('change', function () {
  refreshPlotTypeAvailability();
  refreshMakePpiBtn();
  refreshPlotFields();
});

// ---------- 出图风格（2026-10-22：GO 柱状图等文献形制预设） ----------
// 与 PLOT_SHAPE 同源的理由：R named list 传到前端后按键可能取不到（2026-10-20 实测），
// 风格选项不能押在契约上 → 保留兜底表，契约有 styles 优先用契约。
// 契约与包函数 formals 的一致性由 tests/test-style-presets.R 双向断言。
const STYLE_FALLBACK = {
  tcm_net: ['cytoscape', 'journal', 'presentation', 'default'],
  ppi_plot: ['cytoscape', 'journal', 'presentation', 'hub30', 'module', 'minimal', 'default'],
  degree_plot: ['default', 'journal', 'presentation'],
  tcm_sankey: ['default', 'journal', 'presentation'],
  go_barplot: ['classic', 'grouped', 'significance', 'journal', 'presentation', 'default'],
  go_dotplot: ['genratio', 'default', 'journal', 'presentation']
};
const STYLE_LABELS = {
  default: '原始默认',
  journal: '期刊风 · 白底无网格',
  presentation: '演示风 · 大字号',
  cytoscape: '网络风 · 接近 Cytoscape',
  hub30: '核心 30 · 只留度数最高节点',
  module: '模块风 · 按社区着色',
  minimal: '极简风 · 只点与线',
  classic: '文献横条 · 基因数 + 本体配色',
  grouped: '三合一分面 · BP/CC/MF 各一色',
  significance: '显著性排序 · 横轴 −log10(p) + 本体三色',
  genratio: '文献气泡 · 横轴 GeneRatio'
};

function stylesFor(contract, fn) {
  const spec = contract && contract[fn];
  const c = spec && spec.styles;
  if (c && c.length) return Array.prototype.slice.call(c);
  return (STYLE_FALLBACK[fn] || []).slice();
}

// 按图型重填风格下拉；无可用风格时置灰并给出说明（不隐藏，避免布局跳动）
function fillStyleSelect(sel, styles, hintEl) {
  if (!sel) return;
  if (!styles.length) {
    sel.innerHTML = '<option value="">该图型无风格选项</option>';
    sel.disabled = true;
    if (hintEl) hintEl.textContent = '当前图型（如韦恩图 / 环形图）不支持风格预设。';
    return;
  }
  const cur = sel.value;
  sel.disabled = false;
  sel.innerHTML = styles.map(function (s) {
    const lab = STYLE_LABELS[s] || s;
    return '<option value="' + escapeHtml(s) + '">' + escapeHtml(lab) + '</option>';
  }).join('');
  sel.value = styles.indexOf(cur) >= 0 ? cur : styles[0];
  if (hintEl) hintEl.textContent = '';
}

function refreshStyleOptions() {
  const fn = $('plot-type') ? $('plot-type').value : '';
  fillStyleSelect($('plot-style'), stylesFor(state.contract, fn),
                  $('plot-style-hint'));
}

// ---------------------------------------------------------------------------
// 配色体系（2026-10-22）
//
// 与风格不同：style 的合法集逐图不同，palette 是**全局一张表**（所有接了
// palette 形参的图共用）。图不支持 palette 时契约里没有 palettes 字段 ->
// 下拉置灰。空值 "" = 用包内默认配色，不向后端传参数。
// 色值出处由包内 .tcm_palette_db 登记，前端只显示 label / source。
// ---------------------------------------------------------------------------
const PALETTE_FALLBACK = {
  npg: 'NPG 自然风',
  aaas: 'Science 风',
  lancet: 'Lancet 风',
  jama: 'JAMA 风',
  nejm: 'NEJM 风',
  jco: 'JCO 风',
  okabe: '色盲友好 Okabe-Ito',
  set2: '柔和分类 Set2',
  tableau: 'Tableau 10',
  viridis: 'viridis 连续（色盲友好）',
  rdbu: '红蓝发散 RdBu',
  spectral: '彩虹 Spectral',
  ylgnbu: '蓝绿渐变 YlGnBu'
};
// 分组标题与顺序（kind: qual / seq / div，来自包内色板登记）
const PALETTE_GROUPS = [
  { kind: 'qual', title: '分类色（期刊 / 机构 / 色盲友好）' },
  { kind: 'seq', title: '连续色（数值渐变，如 p 值、度数）' },
  { kind: 'div', title: '发散色（中间值居中，两端对比）' }
];

function palettesFor(contract, fn) {
  const spec = contract && contract[fn];
  const c = spec && spec.palettes;
  if (c && c.length) return Array.prototype.slice.call(c);
  return [];
}

// 配色目录归一化：后端用 rdesk_send_cmd 发，底层是 jsonlite::toJSON 的默认
// dataframe="cols"，所以**必须**在 R 侧就传 list of named list（见 adapter.R）。
// 这里仍做一层兼容：万一拿到列式对象 {name:[...],label:[...]} 也能重建出来，
// 避免「颜色能用但分组错」这种不报错的半坏状态。
function normalizeCatalog(cat) {
  if (!cat) return [];
  if (Array.isArray(cat)) return cat;
  const col = cat.name || cat.label;
  if (col && col.length !== undefined) {
    const out = [];
    for (let i = 0; i < col.length; i++) {
      out.push({
        name: (cat.name || [])[i],
        label: (cat.label || [])[i],
        kind: (cat.kind || [])[i] || 'qual',
        source: (cat.source || [])[i] || ''
      });
    }
    return out;
  }
  return [];
}

function paletteMeta(name) {
  const cat = state.paletteCatalog || [];
  for (let i = 0; i < cat.length; i++) {
    if (cat[i] && cat[i].name === name) return cat[i];
  }
  return { name: name, label: PALETTE_FALLBACK[name] || name, kind: 'qual', source: '' };
}

// 按图型重填配色下拉：第一项是「默认配色」，其余按 kind 分组
function fillPaletteSelect(sel, palettes, hintEl) {
  if (!sel) return;
  if (!palettes.length) {
    sel.innerHTML = '<option value="">该图型无可选配色</option>';
    sel.disabled = true;
    if (hintEl) hintEl.textContent = '当前图型（如韦恩图 / 环形图）不支持配色体系。';
    return;
  }
  const cur = sel.value;
  sel.disabled = false;
  let html = '<option value="">默认配色（不改颜色）</option>';
  PALETTE_GROUPS.forEach(function (g) {
    const inGroup = palettes.filter(function (p) {
      return (paletteMeta(p).kind || 'qual') === g.kind;
    });
    if (!inGroup.length) return;
    html += '<optgroup label="' + escapeHtml(g.title) + '">';
    inGroup.forEach(function (p) {
      const m = paletteMeta(p);
      html += '<option value="' + escapeHtml(p) + '" title="' +
              escapeHtml(m.source || '') + '">' + escapeHtml(m.label || p) + '</option>';
    });
    html += '</optgroup>';
  });
  sel.innerHTML = html;
  sel.value = palettes.indexOf(cur) >= 0 ? cur : '';
  if (hintEl) {
    const m = cur ? paletteMeta(cur) : null;
    hintEl.textContent = m && m.source ? ('出处：' + m.source) : '';
  }
}

function refreshPaletteOptions() {
  const fn = $('plot-type') ? $('plot-type').value : '';
  fillPaletteSelect($('plot-palette'), palettesFor(state.contract, fn),
                    $('plot-palette-hint'));
  // 富集可视化区的下拉是 go_barplot / go_dotplot **共用**一个控件（与风格下拉
  // 同构），两张图的配色白名单相同，故取 go_barplot 的即可。真正点击按钮时
  // 仍会按目标图型再校验一次（见 run_enrich_plot 的发送逻辑）。
  fillPaletteSelect($('enrich-plot-palette'),
                    palettesFor(state.enrichContract, 'go_barplot'),
                    $('enrich-plot-palette-hint'));
}

// 展示「本图需要什么列」+ 当前选择是否满足
function refreshPlotHint() {
  const el = $('plot-hint');
  if (!el) return;
  const t = $('plot-type').value;
  const src = $('plot-source') ? $('plot-source').value : 'sample';
  const spec = state.contract[t] || {};
  const need = spec.required && spec.required.length
    ? '需要列：' + spec.required.join('、')
    : (spec.hint || '');
  let extra = '';
  if (src === 'query') {
    const d = state.lastQueryResult;
    if (!d) {
      extra = ' ⚠ 还没有查询结果，请先查询或改用内置示例。';
    } else {
      const miss = (spec.required || []).filter(c => (d.cols || []).indexOf(c) < 0);
      extra = miss.length
        ? ' ⚠ 当前查询结果缺少：' + miss.join('、') + '（将无法出图）'
        : ' ✓ 当前查询结果满足本图契约';
    }
  }
  el.textContent = need + extra;
}

// ---------- 网络筛选参数读取（2026-10-23 P2）----------
// 网络类图（tcm_net / ppi_plot）共用的容量参数；拓扑页的 module_netplot 走
// 后端 own 参数区（见拓扑页），这里只管绘图页。
function netMaxNodes() {
  const el = $('plot-net-maxnodes');
  if (!el) return 150;
  const v = parseInt(el.value, 10);
  return (isNaN(v) || v < 1) ? 150 : v;
}
function netMinDegree() {
  const el = $('plot-net-mindegree');
  if (!el) return 1;
  const v = parseInt(el.value, 10);
  return (isNaN(v) || v < 0) ? 1 : v;
}
function netKeepMode() {
  const el = $('plot-net-keep');
  return (el && el.value === 'ego') ? 'ego' : 'top_degree';
}
// 注（2026-10-27）：这里曾有 sankeyMaxPerLevel() 读 $('plot-sankey-maxlevel')，
// 但 2026-10-24 桑基参数面板改版后**只保留「节点总数」一根滑条**，每层条目数
// 由包层 tcm_sankey 按 max_nodes 自动收紧（每次减半，下限 1），页面无该控件。
// 于是它永远走 `if (!el) return 10` 兜底、恰好等于包默认值 10 —— 功能上无害，
// 但属于死引用（C7），且会让后来的维护者误以为"每层条目数可调"。已删除：
// max_per_level 不再由前端传，统一交给包层默认值 + max_nodes 派生。
// 桑基节点总数（滑条，2026-10-24）：默认 60，超出由包层 max_nodes 硬闸收紧
function sankeyMaxNodes() {
  const el = $('plot-sankey-maxnodes');
  if (!el) return 60;
  const v = parseInt(el.value, 10);
  return (isNaN(v) || v < 1) ? 60 : v;
}
// 桑基语义三列（2026-10-24）：从数据集的列里按语义优先级取 3 列，避免把
// MOL 编号 / adme 等中间列误当层级（根因：旧实现 make_long 把**所有列**当层级）。
// 返回 [herb_col, molecule_col, target_col]；不足 3 列时退回全部列。
const SANKEY_COL_PRIORITY = [
  ['herb', 'herb_name', 'herb_id', 'drug', 'medicine'],
  ['molecule', 'molecule_id', 'mol', 'compound', 'ingredient', 'mol_id'],
  ['target', 'target_symbol', 'gene', 'gene_symbol', 'protein']
];
function sankeyCols(cols) {
  const picked = [];
  SANKEY_COL_PRIORITY.forEach(function (cands) {
    const hit = cands.filter(c => cols.indexOf(c) >= 0)[0];
    if (hit) picked.push(hit);
  });
  if (picked.length >= 3) return picked;
  // 不足 3 列（数据列名非常规）：退回全部列，交由包层 max_nodes 兜底
  return cols;
}

// 用当前数据集的列填充「桑基三层」三个下拉，并按语义默认选中（2026-10-24）。
// 为什么要有：只给一个写死的「自动」下拉等于**假控件**（用户点了没反应），
// 比不提供更糟。这里做成真控件：列名来自当前数据集，用户可手动改。
function fillSankeyColOptions(cols) {
  const ids = ['plot-sankey-col1', 'plot-sankey-col2', 'plot-sankey-col3'];
  const sels = ids.map(id => $(id));
  if (sels.some(s => !s)) return;
  const auto = sankeyCols(cols);
  sels.forEach(function (sel, i) {
    const prev = sel.value;
    sel.innerHTML = '';
    (cols || []).forEach(function (c) {
      const o = document.createElement('option');
      o.value = c;
      o.textContent = c;
      sel.appendChild(o);
    });
    // 保留用户已选（若仍存在），否则按语义自动选第 i 层
    const want = (prev && cols.indexOf(prev) >= 0) ? prev : (auto[i] || cols[i] || '');
    if (want) sel.value = want;
  });
  logEvent('INFO', 'sankey_cols_fill', {
    cols: (cols || []).join(','), picked: auto.join('>')
  });
}

// 读用户选的三层；不足 3 个有效列时回退语义自动选
function sankeyColsSelected(cols) {
  const v = ['plot-sankey-col1', 'plot-sankey-col2', 'plot-sankey-col3']
    .map(id => ($(id) ? $(id).value : ''))
    .filter(x => x && (cols || []).indexOf(x) >= 0);
  if (v.length >= 3) return v.slice(0, 3);
  return sankeyCols(cols);
}

// 「按语义自动选」按钮：把三层重置为语义推荐值
if ($('btn-sankey-cols-auto')) {
  $('btn-sankey-cols-auto').addEventListener('click', function () {
    const d = selectedDataset('plot-source');
    const cols = d ? (d.cols || []) : [];
    const auto = sankeyCols(cols);
    ['plot-sankey-col1', 'plot-sankey-col2', 'plot-sankey-col3']
      .forEach(function (id, i) {
        const s = $(id);
        if (s && auto[i]) s.value = auto[i];
      });
    logEvent('INFO', 'sankey_cols_auto', { picked: auto.join('>') });
    if (!d) toast('当前用的是内置示例数据，示例默认就是 herb/molecule/target。', 'info');
  });
}

// 桑基节点总数滑条实时显示 + 预设档位按钮（2026-10-24）
if ($('plot-sankey-maxnodes')) {
  $('plot-sankey-maxnodes').addEventListener('input', function (e) {
    if ($('plot-sankey-maxnodes-val')) $('plot-sankey-maxnodes-val').textContent = e.target.value;
  });
}
document.querySelectorAll('[data-sankey-level]').forEach(function (b) {
  b.addEventListener('click', function () {
    const v = parseInt(b.dataset.sankeyLevel, 10);
    const el = $('plot-sankey-maxnodes');
    if (!el) return;
    el.value = v;
    if ($('plot-sankey-maxnodes-val')) $('plot-sankey-maxnodes-val').textContent = v;
    logEvent('INFO', 'sankey_preset', { level: v });
  });
});

// 通路弦图参数读取（2026-10-24）：top 默认 10，基因标签默认 40
function ccplotTop() {
  const el = $('plot-field-ccplot');
  if (!el) return 10;
  const v = parseInt(el.getAttribute('data-top'), 10);
  return (isNaN(v) || v < 1) ? 10 : v;
}
function ccplotMaxLabels() {
  const el = $('plot-ccplot-maxlabels');
  if (!el) return 40;
  const v = parseInt(el.value, 10);
  return (isNaN(v) || v < 1) ? 40 : v;
}
// 弦图 top 预设按钮：点击设置当前通路条数（存到隐藏 state，ccplotTop 读取）
if ($('plot-field-ccplot')) {
  let ccplotTopActive = 10;
  $('plot-field-ccplot').setAttribute('data-top', ccplotTopActive);
  document.querySelectorAll('[data-ccplot-top]').forEach(function (b) {
    b.addEventListener('click', function () {
      ccplotTopActive = parseInt(b.dataset.ccplotTop, 10);
      $('plot-field-ccplot').setAttribute('data-top', ccplotTopActive);
      // 高亮当前档位
      document.querySelectorAll('[data-ccplot-top]').forEach(function (x) {
        x.classList.remove('active');
      });
      b.classList.add('active');
      logEvent('INFO', 'ccplot_top_preset', { top: ccplotTopActive });
    });
  });
}
// 弦图基因标签滑条 + 档位按钮
if ($('plot-ccplot-maxlabels')) {
  $('plot-ccplot-maxlabels').addEventListener('input', function (e) {
    if ($('plot-ccplot-maxlabels-val')) $('plot-ccplot-maxlabels-val').textContent = e.target.value;
  });
}
document.querySelectorAll('[data-ccplot-labels]').forEach(function (b) {
  b.addEventListener('click', function () {
    const v = parseInt(b.dataset.ccplotLabels, 10);
    const el = $('plot-ccplot-maxlabels');
    if (!el) return;
    el.value = v;
    if ($('plot-ccplot-maxlabels-val')) $('plot-ccplot-maxlabels-val').textContent = v;
    logEvent('INFO', 'ccplot_labels_preset', { labels: v });
  });
});

// 绘图参数组装
function buildPlotSpec() {  const t = $('plot-type').value;
  // 数据源 = 数据集总线里选中的那条（不再只认 最近一次查询）
  const d = selectedDataset('plot-source');
  const useQuery = !!d;
  const src = useQuery ? 'query' : 'sample';
  const cols = useQuery ? (d.cols || []) : [];
  const rows = useQuery ? (d.rows || []) : [];
  // 2026-12-19 A：大表只传 {data_ref}（后端从结果缓存取全表）；小表（无 ref）照旧传 {cols, rows}
  const dataPayload = useQuery ? (d.ref ? { data_ref: d.ref } : { cols: cols, rows: rows }) : null;

  switch (t) {
    case 'tcm_net':
      return { fn: 'tcm_net', source: src, cols: cols, args: {
        'network.data': useQuery ? dataPayload : null,
        'node.color': $('plot-color').value,
        'graph.layout': $('plot-layout').value,
        'max_nodes': netMaxNodes(),
        'min_degree': netMinDegree(),
        'keep': netKeepMode() } };
    case 'bubble_plot':
      return { fn: 'bubble_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    case 'venn_plot':
      return { fn: 'venn_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        type: +$('plot-venn-type').value } };

    // ── G8 / PPI / TF（2026-10-19 接线）────────────────────────────────
    // 数据参数名必须与 R 侧契约的 arg 一致：tcm_sankey 的首参是 data_sankey
    // （不是 data），传错后端会报「缺参数」，而错误信息不指向根因。
    case 'ppi_plot':
      return { fn: 'ppi_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        'max_nodes': netMaxNodes(),
        'min_degree': netMinDegree(),
        'keep': netKeepMode() } };
    case 'degree_plot':
      return { fn: 'degree_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    case 'tf_cirplot':
      return { fn: 'tf_cirplot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null } };
    case 'tcm_sankey':
      return { fn: 'tcm_sankey', source: src, cols: cols, args: {
        data_sankey: useQuery ? dataPayload : null,
        'sankey_cols': sankeyColsSelected(cols),
        'max_nodes': sankeyMaxNodes() } };
    case 'tcm_alluvial':
      return { fn: 'tcm_alluvial', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null } };
    case 'dot_plot':
      return { fn: 'dot_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    case 'cir_plot':
      return { fn: 'cir_plot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    // ── 富集专属图型（2026-10-23 并入绘图页）──────────────────────────
    // 数据参数名必须与 R 侧契约的 arg 一致：go_barplot / go_dotplot 首参是
    // go.diff（不是 data），pathway_ccplot 首参是 data。
    case 'go_barplot':
      return { fn: 'go_barplot', source: src, cols: cols, args: {
        'go.diff': useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    case 'go_dotplot':
      return { fn: 'go_dotplot', source: src, cols: cols, args: {
        'go.diff': useQuery ? dataPayload : null,
        top: +$('plot-top').value } };
    case 'pathway_ccplot':
      return { fn: 'pathway_ccplot', source: src, cols: cols, args: {
        data: useQuery ? dataPayload : null,
        top: ccplotTop(),
        'max_gene_labels': ccplotMaxLabels() } };
    default:
      return null;
  }
}

$('btn-plot').addEventListener('click', triggerPlot);

rdesk.on('run_plot_result', function (res) {
  const stale = !endReq(res && res.req_id);
  const fn = (res && res.fn) || '';
  logEvent('INFO', 'plot_result', {
    fn: fn, ok: !!(res && res.ok), kind: (res && res.kind) || '',
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (res && res.ok === true && res.kind === 'image' && res.image) {
    $('plot-img').src = res.image;
    $('plot-img').style.display = 'block';
    hide($('plot-empty'));
    hide($('plot-error'));
    enableBtn($('btn-plot-export'));
    maybeEnableHtmlExport();
    state.figSeq = (state.figSeq || 0) + 1;
    const psrc = $('plot-source');
    const popt = psrc && psrc.options ? psrc.options[psrc.selectedIndex] : null;
    state.lastPlot = {
      figNo: state.figSeq,
      fn: fn,
      sourceLabel: popt ? String(popt.textContent).replace(/（[^）]*）/g, '').trim() : '数据集',
      dpi: $('plot-dpi') ? $('plot-dpi').value : '150',
      style: $('plot-style') ? $('plot-style').value : ''
    };
    showPlotCaption(fn, res);
    setStatus('plot', 'ok', '完成', OK_CLEAR);
    addResult({
      type: 'image', title: '图 · ' + fn, image: res.image,
      filename: 'tcmnp_' + fn + '_' + stamp() + '.png'
    });
  } else {
    const msg = (res && res.error) || '未知错误';
    setStatus('plot', 'error', '绘图失败：' + msg);
    show($('plot-error'));
    $('plot-error').textContent = msg;
  }
});

// ---------- 交集靶点页（药靶 ∩ 病靶）----------
// 位置：查询 → **交集** → 富集 → 拓扑。它是网药主线第一步，
// 所以「把交集靶点送去富集」是关键出口 —— 否则用户要手工复制上千个基因。
function isectHerbs() {
  return $('isect-herb').value
    .split(/[\n,，、;；]+/).map(s => s.trim()).filter(Boolean);
}

$('btn-intersect').addEventListener('click', () => {
  const herb = isectHerbs();
  const disease = $('isect-disease').value.trim();
  if (!herb.length) { toast('请输入药材名', 'warning'); return; }
  if (!disease) { toast('请输入疾病名', 'warning'); return; }
  const id = beginReq('intersect', 'intersect', '正在取交集靶点…');
  sendMsg('run_intersect', {
    herb: herb,
    disease: disease,
    type: $('isect-herb-type').value,
    match: $('isect-match').value,
    ob: +$('isect-ob').value,
    dl: +$('isect-dl').value,
    minScore: +$('isect-minscore').value,
    req_id: id
  });
});

rdesk.on('run_intersect_result', function (res) {
  // 后端失败时会「兜底直发」一次，随后 async 再发一个 null —— 忽略后者，
  // 否则会用「未知错误」覆盖掉真正的失败原因。
  if (!res) return;
  const stale = !endReq(res && res.req_id);
  logEvent('INFO', 'intersect_result', {
    ok: !!(res && res.ok), rows: (res && res.table) ? tableTotal(res.table) : 0,
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (!res || res.ok !== true) {
    setStatus('intersect', 'error', '交集计算失败：' + ((res && res.error) || '未知错误'));
    return;
  }
  const t = res.table || { cols: [], rows: [] };
  const total = tableTotal(t);
  renderTable('intersect-table', t);
  $('intersect-count').textContent = total + ' 个靶点';
  hide($('intersect-empty'));
  state.intersectResult = t;
  state.intersectVenn = res.venn || null;   // 两侧全集，供韦恩图
  pushDataset('交集靶点（药 × 病）', t);
  addResult({
    type: 'table', title: '交集靶点（药 × 病）', table: t,
    filename: 'tcmnp_intersect_' + stamp() + '.csv'
  });
  enableBtn($('btn-intersect-export'));
  enableBtn($('btn-intersect-to-enrich'));
  setBtnDisabled($('btn-intersect-venn'), !(res.venn && res.venn.herb && res.venn.herb.length), '本次交集没有可画韦恩图的两侧数据集');
  setBtnDisabled($('btn-intersect-ppi'), !(total > 0), '交集结果为空，无法生成 PPI 子网');
  setStatus('intersect', 'ok', '完成：' + total + ' 个交集靶点', OK_CLEAR);
});

$('btn-intersect-export').addEventListener('click', () => {
  if (!state.intersectResult) return;
  sendExportCsv(state.intersectResult, 'tcmnp_intersect_' + stamp() + '.csv');
});

$('btn-intersect-to-enrich').addEventListener('click', () => {
  const t = state.intersectResult;
  if (!t || !tableTotal(t)) { toast('请先计算交集', 'warning'); return; }
  // A 路线：大表只有预览 500 行 → 用服务端给出的全量去重基因列
  const genes = (Array.isArray(t.genes) && t.genes.length)
    ? t.genes.slice()
    : t.rows.map(r => r.target_symbol).filter(Boolean);
  if (!genes.length) { toast('交集结果里没有靶点名', 'warning'); return; }
  $('enrich-genes').value = genes.join('\n');
  switchPage('enrich');
  toast('已填入 ' + genes.length + ' 个交集靶点，可直接运行富集', 'success');
});

// 交集 → PPI 子网（2026-10-20）
//
// 为什么需要这一步：PPI 要的是**配对**（node1/node2），交集结果只是节点列表
// （target_symbol）。tcm_ppi() 用包内 STRING physical subnetwork 查这两端都在
// 靶点集内的边 —— 产物 shape='ppi'，绘图页可直接选「PPI 蛋白互作网络」。
$('btn-intersect-ppi').addEventListener('click', function () {
  const t = state.intersectResult;
  if (!t || !tableTotal(t)) { toast('请先计算交集', 'warning'); return; }
  const targets = (Array.isArray(t.genes) && t.genes.length)
    ? t.genes.slice()
    : t.rows.map(function (r) { return r.target_symbol; }).filter(Boolean);
  if (!targets.length) { toast('交集结果里没有靶点名', 'warning'); return; }
  state._ppiOrigin = 'intersect';
  const id = beginReq('intersect_ppi', 'ppi', '正在检索 PPI 边…');
  sendMsg('run_ppi', { targets: targets, minScore: 700, origin: 'intersect', req_id: id });
});

rdesk.on('run_ppi_result', function (res) {
  const stale = !endReq(res && res.req_id);
  logEvent('INFO', 'ppi_result', {
    ok: !!(res && res.ok), rows: (res && res.table) ? tableTotal(res.table) : 0,
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (!res || res.ok !== true) {
    setStatus('intersect', 'error', 'PPI 生成失败：' + ((res && res.error) || '未知错误'));
    return;
  }
  const t = res.table || { cols: [], rows: [] };
  const fromPlot = state._ppiOrigin === 'plot';
  const ds = pushDataset(fromPlot ? ('PPI 子网（' + tableTotal(t) + ' 条边）')
                                  : 'PPI 子网（交集靶点）', t, 'ppi');
  if (!ds) { toast('PPI 边表为空，未加入数据集', 'warning'); return; }
  if (fromPlot) {
    // 绘图页发起时：自动选中新数据集并切到 ppi_plot，用户直接点「生成图」
    if (ds && ds.id) $('plot-source').value = ds.id;
    if ($('plot-type')) $('plot-type').value = 'ppi_plot';
    refreshPlotTypeAvailability();
    refreshMakePpiBtn();
    maybeEnableHtmlExport();   // 2026-12-19：PPI 子网已选中，导出交互式 HTML 立即可用（不必先点一次生成图）
    setStatus('plot', 'ok', (res.note || 'PPI 子网已生成') + ' —— 可直接点「生成图」', OK_CLEAR);
    toast('PPI 子网已生成并选中，点「生成图」即可', 'success');
    return;
  }
  addResult({ type: 'table', title: 'PPI 边表（STRING）', table: t,
              filename: 'tcmnp_ppi_' + stamp() + '.csv' });
  setStatus('intersect', 'ok', res.note || ('完成：' + tableTotal(t) + ' 条边'), OK_CLEAR);
  toast('PPI 边表已生成，去绘图页选「PPI 蛋白互作网络」即可出图', 'success');
});

// 交集 → 韦恩图（2026-10-20）
//
// 为什么这样构造：交集结果本身是「两集合的交」，直接拿它画韦恩没有意义。
// 真正该画的是「药物靶点 ∪ 疾病靶点」两个集合 —— 后端在 intersect 结果里
// 顺带带出两侧全集（零额外查询），这里把它们拼成 (gene, source) 两列，
// 画出来就是「药物 5,326 ∩ 疾病 2,156 = 1,115」。
$('btn-intersect-venn').addEventListener('click', function () {
  const v = state.intersectVenn;
  if (!v || !v.herb || !v.herb.length) {
    toast('请先计算交集', 'warning');
    return;
  }
  const rows = [];
  v.herb.forEach(function (g) { rows.push({ gene: g, source: v.herb_label }); });
  v.disease.forEach(function (g) { rows.push({ gene: g, source: v.disease_label }); });
  const ds = pushDataset('药物 vs 疾病靶点（韦恩）',
                         { cols: ['gene', 'source'], rows: rows }, 'venn2');
  switchPage('plot');
  const sel = $('plot-source');
  if (sel && ds) sel.value = ds.id;
  refreshPlotTypeAvailability();
  $('plot-type').value = 'venn_plot';
  refreshPlotFields();
  toast('已切到绘图页（交集 ' + v.both + ' 个靶点），点「生成图」即可', 'success');
});

// ---------- 富集页 ----------
// p 值阈值实时显示
$('enrich-pvalue').addEventListener('input', e => $('enrich-pval-val').textContent = e.target.value);

// 从最近查询结果里抽基因列（target / Target / gene / Gene 等）
function genesFromLastQuery() {
  const d = state.lastQueryResult;
  if (d && Array.isArray(d.genes) && d.genes.length) return d.genes.slice();
  if (!d || !d.cols || !d.rows || !d.rows.length) return [];
  const cand = ['target', 'Target', 'gene', 'Gene', 'GeneSymbol', 'SYMBOL'];
  const col = cand.find(c => d.cols.indexOf(c) >= 0);
  if (!col) return [];
  const set = {};
  d.rows.forEach(r => {
    const v = r[col];
    if (v != null && String(v).trim()) set[String(v).trim()] = 1;
  });
  return Object.keys(set);
}

$('btn-enrich-from-query').addEventListener('click', () => {
  const g = genesFromLastQuery();
  if (!g.length) { toast('没有可用的查询结果基因列（target/Target/gene 等）', 'warning'); return; }
  $('enrich-genes').value = g.join('\n');
  toast('已填入 ' + g.length + ' 个基因', 'success');
});

function buildEnrichArgs() {
  const genes = $('enrich-genes').value.split(/[\s,，、]+/).map(s => s.trim()).filter(Boolean);
  if (!genes.length) return null;
  const ont = [];
  if ($('enrich-ont-go').checked) ont.push('GO');
  if ($('enrich-ont-reactome').checked) ont.push('Reactome');
  if ($('enrich-ont-wikipathways').checked) ont.push('WikiPathways');
  if ($('enrich-ont-kegg') && $('enrich-ont-kegg').checked) ont.push('KEGG');
  if (!ont.length) ont.push('GO');
  return {
    genes: genes,
    species: $('enrich-species').value,
    ont: ont,
    pvalueCutoff: +$('enrich-pvalue').value
  };
}

$('btn-enrich').addEventListener('click', () => {
  const spec = buildEnrichArgs();
  if (!spec) { toast('请输入基因列表', 'warning'); return; }
  const id = beginReq('enrich', 'enrich', '富集分析中…');
  spec.req_id = id;
  sendMsg('run_enrich', spec);
});

rdesk.on('run_enrich_result', function (res) {
  const stale = !endReq(res && res.req_id);
  logEvent('INFO', 'enrich_result', {
    ok: !!(res && res.ok), rows: (res && res.table) ? tableTotal(res.table) : 0,
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (!res || res.ok !== true) {
    setStatus('enrich', 'error', '富集失败：' + ((res && res.error) || '未知错误'));
    return;
  }
  const t = res.table || { cols: [], rows: [] };
  const total = tableTotal(t);
  renderTable('enrich-table', t);
  $('enrich-count').textContent = total + ' 行';
  state.enrichResult = t;
  state.enrichSources = res.sources || {};          // { go:n, kegg:n, ... }
  state.enrichKeggSnapshot = res.kegg_snapshot || null;
  // 2026-12-19 A：服务端已按 source 拆好子表（每源 ref + 预览行）；前端不再依赖全量 rows 拆分
  state.enrichDsIds = {};
  if (Array.isArray(res.source_datasets) && res.source_datasets.length) {
    res.source_datasets.forEach(function (sd) {
      const label = '富集结果 · ' + (ENRICH_SOURCE_LABEL[sd.source] || sd.source);
      const ds = pushDataset(label, {
        cols: sd.cols || t.cols,
        rows: sd.rows || [],
        total_rows: (sd.n != null) ? sd.n : tableTotal(sd),
        ref: sd.ref || null,
        sources: [sd.source]
      }, 'enrich');
      if (ds) state.enrichDsIds[sd.source] = ds.id;
    });
    state.enrichDsIds._all = state.enrichDsIds[Object.keys(state.enrichDsIds)[0]] || null;
  } else {
    state.enrichDsIds = splitEnrichBySource(t);
  }
  state.enrichDsId = (state.enrichDsIds && state.enrichDsIds._all) || null;
  addResult({ type: 'table', title: '富集结果', table: t, filename: 'tcmnp_enrich_' + stamp() + '.csv' });
  enableBtn($('btn-enrich-export'));
  refreshEnrichPlotButtons();
  setStatus('enrich', 'ok', '完成：' + total + ' 条富集项', OK_CLEAR);
});

// 按实际产出的来源动态生成「去绘图」按钮组与来源摘要（2026-10-23）。
// 原则：只列出真正产出了数据的来源；通路弦图仅在 Reactome/WikiPathways 产出时
// 显示；KEGG 显示需联网角标 + 缓存日期（若有）。
const ENRICH_SOURCE_LABEL = {
  go: 'GO', kegg: 'KEGG', reactome: 'Reactome', wikipathways: 'WikiPathways'
};
function refreshEnrichPlotButtons() {
  const box = $('enrich-plot-buttons');
  const summary = $('enrich-plot-summary');
  const srcSel = $('enrich-plot-source');
  const srcs = state.enrichSources || {};
  const has = k => (srcs[k] || 0) > 0;
  const anyEnrich = Object.keys(srcs).some(has);
  if (!box || !summary) return;

  // 来源摘要（含 KEGG 需联网角标与缓存日期）
  const names = Object.keys(srcs).filter(has).map(k => {
    const lab = ENRICH_SOURCE_LABEL[k] || k;
    const keggTag = (k === 'kegg')
      ? (' <span class="badge-ont" title="KEGG 需联网获取">需联网</span>') : '';
    return lab + ' ' + srcs[k] + ' 条' + keggTag;
  });
  let sum = anyEnrich
    ? ('已产出：' + names.join(' · ') + '。选择一个来源，再点下方按钮跳转到「绘图」页分开出图。')
    : '运行富集后，这里会按实际产出的来源列出可跳转的图型。';
  if (state.enrichKeggSnapshot) {
    sum += '（KEGG 缓存日期：' + state.enrichKeggSnapshot + '）';
  }
  summary.innerHTML = sum;

  // 来源下拉：只列出真正产出了数据的来源，并记住当前选择
  if (srcSel) {
    const cur = srcSel.value;
    srcSel.innerHTML = '';
    const opt0 = document.createElement('option');
    opt0.value = '';
    opt0.textContent = anyEnrich ? '— 选择来源 —' : '— 运行富集后选择 —';
    srcSel.appendChild(opt0);
    Object.keys(srcs).filter(has).forEach(function (k) {
      const o = document.createElement('option');
      o.value = k;
      o.textContent = (ENRICH_SOURCE_LABEL[k] || k) + '（' + srcs[k] + ' 条）';
      srcSel.appendChild(o);
    });
    // 恢复/默认选中第一个来源
    if (cur && Object.keys(srcs).filter(has).indexOf(cur) >= 0) srcSel.value = cur;
    else if (anyEnrich) srcSel.value = Object.keys(srcs).filter(has)[0];
  }

  // 按钮组：按「所选来源 + 图型」联动 ——
  //   pathway_ccplot 只吃 reactome/wikipathways；其余富集图吃任意来源。
  const selSrc = srcSel ? srcSel.value : '';
  if (box) {
    const btns = box.querySelectorAll('[data-enrich-jump]');
    Array.prototype.slice.call(btns).forEach(function (b) {
      const fn = b.dataset.enrichJump;
      if (fn === 'pathway_ccplot') {
        setBtnDisabled(b, !(selSrc === 'reactome' || selSrc === 'wikipathways'), '当前来源不支持通路弦图（仅 Reactome / WikiPathways）');
      } else {
        setBtnDisabled(b, !selSrc, '请先在上方选择富集来源');
      }
    });
  }
  logEvent('INFO', 'enrich_plot_buttons', {
    sources: Object.keys(srcs).join(','), any: anyEnrich, sel: selSrc
  });
}

// 来源下拉切换时刷新按钮启用态
if ($('enrich-plot-source')) {
  $('enrich-plot-source').addEventListener('change', refreshEnrichPlotButtons);
}

$('btn-enrich-export').addEventListener('click', () => {
  if (!state.enrichResult) return;
  sendExportCsv(state.enrichResult, 'tcmnp_enrich_' + stamp() + '.csv');
});

// 富集可视化「去绘图」按钮（2026-10-23 重构）：不再就地出图，改为跳转到
// 「绘图」页 + 自动选中「富集结果」数据集与对应图型 + 直接出图。这样富集页
// 与绘图页只有一处绘图入口，口径统一（设计 doc §1）。
document.querySelectorAll('[data-enrich-jump]').forEach(btn => {
  btn.addEventListener('click', () => {
    const fn = btn.dataset.enrichJump;
    if (!state.enrichResult) { toast('请先运行富集', 'warning'); return; }
    const srcSel = $('enrich-plot-source');
    const selSrc = srcSel ? srcSel.value : '';
    if (!selSrc) { toast('请先选择富集来源', 'warning'); return; }
    // 按所选来源定位数据集（每条来源独立 push 成一条数据集）
    const dsId = (state.enrichDsIds && state.enrichDsIds[selSrc]) || state.enrichDsId;
    if (!dsId) { toast('富集结果数据集未就绪，请重新运行富集', 'warning'); return; }

    // 1) 切到绘图页，定位对应来源的数据集与目标图型
    switchPage('plot');
    const srcSelPlot = $('plot-source');
    if (srcSelPlot) {
      if (Array.prototype.slice.call(srcSelPlot.options).some(o => o.value === dsId)) {
        srcSelPlot.value = dsId;
      } else {
        toast('富集结果数据集已被覆盖，请先重新运行富集', 'warning');
        return;
      }
    }
    const typeSel = $('plot-type');
    if (typeSel && Array.prototype.slice.call(typeSel.options).some(o => o.value === fn)) {
      typeSel.value = fn;
    }
    // 联动刷新：数据集变化 → 重算可用图型 → 字段 → 风格/配色
    refreshPlotTypeAvailability();
    refreshPlotFields();
    refreshStyleOptions();
    refreshPaletteOptions();

    // 2) 同步富集页选的风格/配色到绘图页对应控件（口径一致）
    const wantStyle = $('enrich-plot-style') ? $('enrich-plot-style').value : '';
    const styles = stylesFor(state.contract, fn);
    if (styles.length && $('plot-style')) {
      const okStyle = styles.indexOf(wantStyle) >= 0 ? wantStyle : styles[0];
      if ($('plot-style').value !== okStyle) $('plot-style').value = okStyle;
    }
    const wantPal = $('enrich-plot-palette') ? $('enrich-plot-palette').value : '';
    if (wantPal && $('plot-palette') && palettesFor(state.contract, fn).indexOf(wantPal) >= 0) {
      $('plot-palette').value = wantPal;
      refreshPaletteOptions();
    }

    // 3) 直接出图（复用绘图页的生成流程）
    triggerPlot();
    logEvent('INFO', 'enrich_jump_plot', { fn: fn, source: selSrc, ds: dsId });
  });
});

// 触发绘图页「生成图」按钮的公共入口（供富集页「去绘图」复用）
function triggerPlot() {
  const spec = buildPlotSpec();
  if (!spec) { toast('请选择图型', 'warning'); return; }
  if (spec.source === 'query' && !selectedDataset('plot-source')) {
    toast('还没有选数据集，已改用内置示例数据。', 'warning');
    spec.source = 'sample';
  }
  if (spec.args && $('plot-style')) spec.args.style = $('plot-style').value;
  if (spec.args && $('plot-palette') && $('plot-palette').value) {
    spec.args.palette = $('plot-palette').value;
  }
  if ($('plot-dpi')) spec.dpi = +$('plot-dpi').value;

  // 网络类图：画前预检（P2.4）——先只跑筛选，把裁剪报告回给用户，
  // 超过阈值时要求二次确认，避免大数据量直接糊图。
  if (NETWORK_PLOT_FNS.indexOf(spec.fn) >= 0) {
    runNetworkPrecheck(spec);
    return;
  }

  doRunPlot(spec);
}

// 网络类图白名单（画前预检适用的图型）
const NETWORK_PLOT_FNS = ['tcm_net', 'ppi_plot', 'tcm_sankey'];

// 实际执行绘图（预检通过或用户确认后走这里）
function doRunPlot(spec) {
  const id = beginReq('plot', spec.fn, '绘图中…');
  spec.req_id = id;
  sendMsg('run_plot', spec);
}

// 画前预检：发 run_network_precheck，收到报告后决定「继续」还是「调整」
function runNetworkPrecheck(spec) {
  state.pendingPlotSpec = spec;
  hide($('plot-net-confirm'));
  const hintEl = $('plot-net-precheck');
  if (hintEl) hintEl.textContent = '正在预检网络规模…';
  const id = beginReq('precheck', spec.fn, '预检网络中…');
  sendMsg('run_network_precheck', {
    fn: spec.fn, source: spec.source, cols: spec.cols || [],
    args: spec.args || {}, req_id: id
  });
}

rdesk.on('run_network_precheck_result', function (res) {
  const stale = !endReq(res && res.req_id);
  logEvent('INFO', 'precheck_result', {
    fn: (res && res.fn) || '', ok: !!(res && res.ok),
    needs_confirm: !!(res && res.needs_confirm),
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  const spec = state.pendingPlotSpec;
  if (!res || res.ok !== true || !spec) {
    // 预检失败：回退为直接出图（让绘图环节报具体错，而非卡在预检）
    state.pendingPlotSpec = null;
    if (spec) doRunPlot(spec);
    else setStatus('plot', 'error', '预检失败：' + ((res && res.error) || '未知错误'));
    return;
  }
  const r = res.report || {};
  const nodesKept = r.n_nodes_kept != null ? r.n_nodes_kept : 0;
  const edgesKept = r.n_edges_kept != null ? r.n_edges_kept : 0;
  const nodesOrig = r.n_nodes_orig != null ? r.n_nodes_orig : 0;
  const edgesOrig = r.n_edges_orig != null ? r.n_edges_orig : 0;
  const hintEl = $('plot-net-precheck');
  const confirmEl = $('plot-net-confirm');
  const msg = '将画 ' + nodesKept + ' 节点 / ' + edgesKept +
    ' 边（原始 ' + nodesOrig + ' / ' + edgesOrig + '）。';
  if (hintEl) hintEl.textContent = msg;
  if (res.needs_confirm) {
    // 超过阈值（300 节点）：必须二次确认
    if (confirmEl) confirmEl.style.display = '';
    toast('网络规模较大（' + nodesKept + ' 节点），请确认后出图', 'warning');
    setStatus('plot', 'running', '请确认网络规模');
  } else {
    // 规模可控：直接出图
    if (confirmEl) confirmEl.style.display = 'none';
    state.pendingPlotSpec = null;
    doRunPlot(spec);
  }
});

// 「继续出图」：用户确认后按原参数直接画
$('btn-net-confirm-continue').addEventListener('click', function () {
  const spec = state.pendingPlotSpec;
  if (!spec) return;
  state.pendingPlotSpec = null;
  hide($('plot-net-confirm'));
  doRunPlot(spec);
});

// 「调整筛选」：收起确认，让用户改参数区
$('btn-net-confirm-adjust').addEventListener('click', function () {
  state.pendingPlotSpec = null;
  hide($('plot-net-confirm'));
  const hintEl = $('plot-net-precheck');
  if (hintEl) hintEl.textContent = '请调整节点上限 / 度数阈值 / 保留模式后重新生成。';
  toast('请调整筛选参数后重新生成', 'info');
});

// ---------- 拓扑页（G1：核心靶点 / 模块识别）----------
// 契约处理原则：**不在前端重复声明列契约**。网络需要 herb / molecule / target
// 三列这件事只在后端 server.R + adapter.R 的 .TCMNP_TOPOLOGY_PLOT 里校验
// （单一事实源，避免前后端两处声明不一致导致漏改），前端只负责
// 「告知当前用的是哪份数据」，真正的判定与报错一律以后端为准。
$('topo-source').addEventListener('change', refreshTopoHint);

function refreshTopoHint() {
  const el = $('topo-hint');
  if (!el) return;
  const src = $('topo-source').value;
  const d = state.lastQueryResult;
  if (src === 'query') {
    el.textContent = d
      ? '将用最近一次查询结果（' + ((d.total_rows != null) ? d.total_rows : d.rows.length) + ' 行）构建网络；网络需 herb / molecule / target 三列，不满足时后端会明确提示缺哪些列。'
      : '⚠ 还没有查询结果，请先查询或改用内置示例网络。';
  } else {
    el.textContent = '将用内置示例网络（含 herb / molecule / target，列契约必然成立）。';
  }
}

// 拓扑页的数据源判定 —— **分析与绘图必须共用这一处**。
// 2026-10-20 踩过两次同类坑：改了「分析」的判定、忘了改「绘图」，
// 结果 network 传 null、source 传数据集 id，后端 matching "sample" 失败
// ->「没有可用的拓扑数据」（而柱状图不依赖网络，照常出图，很容易误判为后端问题）。
function pickTopoSource() {
  const d = selectedDataset('topo-source');
  return { d: d, useQuery: !!d, src: d ? 'query' : 'sample' };
}

// 2026-12-19 A：把数据集作为网络参数传给后端 —— 大表传 {data_ref}，小表照旧传全量
function datasetNetworkArg(d, useQuery) {
  if (!useQuery) return null;
  return (d && d.ref) ? { data_ref: d.ref } : { cols: (d && d.cols) || [], rows: (d && d.rows) || [] };
}

function buildTopoSpec() {
  const picked = pickTopoSource();
  const d = picked.d;
  const useQuery = picked.useQuery;
  const src = picked.src;
  const n = +$('topo-top-n').value;
  return {
    source: src,
    network: datasetNetworkArg(d, useQuery),
    algorithm: $('topo-algorithm').value,
    'rem.dis.inter': $('topo-rem-dis-inter').checked,
    'class': $('topo-class').value || null,
    top_n: (n && n > 0) ? n : null
  };
}

$('btn-topo').addEventListener('click', () => {
  const spec = buildTopoSpec();
  if (spec.source === 'query' && !selectedDataset('topo-source')) {
    toast('还没有选数据集，已改用内置示例网络。', 'warning');
    spec.source = 'sample';
    spec.network = null;
  }
  const id = beginReq('topo', 'topology', '拓扑分析中…');
  spec.req_id = id;
  sendMsg('run_topology', spec);
});

rdesk.on('run_topology_result', function (res) {
  const stale = !endReq(res && res.req_id);
  logEvent('INFO', 'topology_result', {
    ok: !!(res && res.ok),
    cen: (res && res.centrality) ? tableTotal(res.centrality) : 0,
    mod: (res && res.modules) ? tableTotal(res.modules) : 0,
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (!res || res.ok !== true) {
    setStatus('topo', 'error', '拓扑分析失败：' + ((res && res.error) || '未知错误'));
    return;
  }
  const cen = res.centrality || { cols: [], rows: [] };
  const mod = res.modules || { cols: [], rows: [] };
  const nodes = res.module_nodes || { cols: [], rows: [] };
  renderTable('topo-centrality-table', cen);
  renderTable('topo-modules-table', mod);
  renderTable('topo-nodes-table', nodes);
  $('topo-centrality-count').textContent = tableTotal(cen) + ' 行';
  $('topo-modules-count').textContent = tableTotal(mod) + ' 行';
  $('topo-nodes-count').textContent = tableTotal(nodes) + ' 行';
  state.topoResult = { centrality: cen, modules: mod, nodes: nodes };
  enableBtn($('btn-topo-export-centrality'));
  enableBtn($('btn-topo-export-modules'));
  enableBtn($('btn-topo-export-nodes'));
  setStatus('topo', 'ok',
    '完成：核心节点 ' + tableTotal(cen) + ' 个，功能模块 ' + tableTotal(mod) + ' 个，节点归属 ' + tableTotal(nodes) + ' 条',
    OK_CLEAR);
  addResult({ type: 'table', title: '核心节点（中心性）', table: cen,
              filename: 'tcmnp_centrality_' + stamp() + '.csv' });
  addResult({ type: 'table', title: '功能模块（社区）', table: mod,
              filename: 'tcmnp_modules_' + stamp() + '.csv' });
  addResult({ type: 'table', title: '节点模块归属', table: nodes,
              filename: 'tcmnp_module_nodes_' + stamp() + '.csv' });
});

$('btn-topo-export-centrality').addEventListener('click', () => {
  if (!state.topoResult) return;
  sendExportCsv(state.topoResult.centrality, 'tcmnp_centrality_' + stamp() + '.csv');
});

$('btn-topo-export-modules').addEventListener('click', () => {
  if (!state.topoResult) return;
  sendExportCsv(state.topoResult.modules, 'tcmnp_modules_' + stamp() + '.csv');
});

$('btn-topo-export-nodes').addEventListener('click', () => {
  if (!state.topoResult || !state.topoResult.nodes) return;
  sendExportCsv(state.topoResult.nodes, 'tcmnp_module_nodes_' + stamp() + '.csv');
});

// 拓扑可视化：module_barplot 吃「模块汇总表」；module_netplot 吃「网络数据表」。
// 取哪一份由后端按 spec$first_arg 决定，前端一并奉上，不做二次判定。
document.querySelectorAll('[data-topo-plot]').forEach(btn => {
  btn.addEventListener('click', () => {
    const fn = btn.dataset.topoPlot;
    if (!state.topoResult) { toast('请先运行拓扑分析（模块着色网络图还需要顶部选好网络数据源）', 'warning'); return; }
    // 与 buildTopoSpec 共用 pickTopoSource()：判定只此一处，不再分叉
    const picked = pickTopoSource();
    const d = picked.d;
    const useQuery = picked.useQuery;
    const src = picked.src;
    // 模块着色网络图依赖网络数据源（herb/molecule/target）；未选时明确提示
    if (fn === 'module_netplot' && !useQuery) {
      toast('模块着色网络图需要网络数据源：请在顶部「数据来源」选择 herb/molecule/target 数据集，或使用内置示例网络。', 'warning');
    }
    const id = beginReq('topo_plot', fn, '绘图中…');
    sendMsg('run_topology_plot', {
      plot_fn: fn,
      result: (state.topoResult.modules && state.topoResult.modules.ref)
        ? { data_ref: state.topoResult.modules.ref } : state.topoResult.modules,
      network: datasetNetworkArg(d, useQuery),
      source: src,
      args: { algorithm: $('topo-algorithm').value },
      req_id: id
    });
  });
});

rdesk.on('run_topology_plot_result', function (res) {
  const stale = !endReq(res && res.req_id);
  const fn = (res && res.fn) || '';
  logEvent('INFO', 'topology_plot_result', {
    fn: fn, ok: !!(res && res.ok), kind: (res && res.kind) || '',
    error: (res && res.error) || '', stale: stale
  });
  if (stale) return;
  if (res && res.ok === true && res.kind === 'image' && res.image) {
    $('topo-plot-img').src = res.image;
    $('topo-plot-img').style.display = 'block';
    hide($('topo-plot-empty'));
    hide($('topo-plot-error'));
    enableBtn($('btn-topo-plot-export'));
    setStatus('topo_plot', 'ok', '完成', OK_CLEAR);
    addResult({ type: 'image', title: '拓扑图 · ' + fn, image: res.image,
                filename: 'tcmnp_' + fn + '_' + stamp() + '.png' });
  } else {
    const msg = (res && res.error) || '未知错误';
    setStatus('topo_plot', 'error', '绘图失败：' + msg);
    show($('topo-plot-error'));
    $('topo-plot-error').textContent = msg;
  }
});

$('btn-topo-plot-export').addEventListener('click', () => {
  const src = $('topo-plot-img').src;
  if (!src) return;
  sendExportPng(src, 'tcmnp_topo_plot_' + stamp() + '.png');
});

// ---------- 导出 ----------
// 导出文件名带版本（2026-10-28）：数据/图导出后往往进论文附录，
// 文件名里带版本与 DOI 线索，比在图角加水印更不打扰、也比 CSV 注释行安全。
// 为什么不在 CSV 里写注释行：Excel 与 pandas 会把 `# ...` 首行当单列，用户拿到表就错位。
function withVersion(name) {
  const v = state.appVersion ? ('_v' + String(state.appVersion)) : '';
  return v ? name.replace(/(\.[A-Za-z0-9]+)$/, v + '$1') : name;
}

function sendExportCsv(table, filename) {
  const total = tableTotal(table);
  if (!table || !total) {
    toast('没有可导出的数据', 'warning');
    return;
  }
  const payload = {
    cols: table.cols || [],
    default_name: withVersion(filename || ('tcmnp_' + stamp() + '.csv'))
  };
  // 2026-12-19 A：大表只传 ref，后端从缓存读全表写盘（不再 JS→R 回传整表）
  if (table.ref) payload.ref = table.ref;
  else payload.rows = table.rows || [];
  sendMsg('export_csv', payload);
}

function sendExportPng(image, filename) {
  if (!image) { toast('没有可导出的图', 'warning'); return; }
  sendMsg('export_png', {
    image: image,
    default_name: withVersion(filename || ('tcmnp_' + stamp() + '.png'))
  });
}

// 查询页「导出 CSV」
$('btn-query-export').addEventListener('click', () => {
  if (!state.lastQueryResult) return;
  sendExportCsv(state.lastQueryResult,
    'tcmnp_' + (state.lastQueryFn || 'query') + '_' + stamp() + '.csv');
});

rdesk.on('export_csv_result', function (res) {
  logEvent('INFO', 'export_csv_result', {
    ok: !!(res && res.ok), nrow: (res && res.nrow) || 0,
    ncol: (res && res.ncol) || 0, error: (res && res.error) || ''
  });
  if (res && res.ok) toast('已导出 ' + (res.nrow || 0) + ' 行 × ' + (res.ncol || 0) + ' 列：' + (res.path || ''), 'success');
  else if (res && res.error === 'cancelled') { /* 用户取消，不打扰 */ }
  else toast('导出失败：' + ((res && res.error) || '未知错误'), 'error');
});

// ---------- 通用「生成 PPI 子网」入口（2026-10-21）----------
//
// 背景：boss 问「这个网络图跟我理解的靶点网络图一致吗，它能不能作用于疾病靶点」。
// tcm_net 是**药材-成分-靶点三层网络**（要 3 列），而疾病靶点结果只有**一列靶点名**
// —— 形状不同，画不了三层。要出"靶点之间的网络"，正确路径是：
//     靶点列表 -> tcm_ppi() 查 STRING 边 -> ppi_plot
// 但原先进口只挂在交集页，疾病靶点走不通。这里补一个**通用入口**：
// 任何含基因名列的数据集都能一键生成 PPI 子网，产物自动进数据集总线并选中。
const GENE_COL_PRIORITY = ['target_symbol', 'gene', 'symbol', 'target',
                           'gene_symbol', '靶点', '基因'];

function pickGeneColumn(d) {
  if (!d || !d.cols) return -1;
  if (d.gene_col) {
    const low = String(d.gene_col).toLowerCase().trim();
    const gi0 = d.cols.findIndex(c => String(c).toLowerCase().trim() === low);
    if (gi0 >= 0) return gi0;
  }
  for (const want of GENE_COL_PRIORITY) {
    const i = d.cols.findIndex(c => String(c).toLowerCase().trim() === want);
    if (i >= 0) return i;
  }
  // 兜底：找一列「非空短文本占比 > 0.9」的列（基因名通常 < 30 字符）
  for (let i = 0; i < d.cols.length; i++) {
    const vals = d.rows.slice(0, 50).map(r => r[d.cols[i]]).filter(v => v != null && v !== '');
    if (!vals.length) continue;
    const shortText = vals.filter(v => typeof v === 'string' && v.length < 30).length;
    if (shortText / vals.length > 0.9) return i;
  }
  return -1;
}

function refreshMakePpiBtn() {
  const btn = $('btn-plot-make-ppi');
  if (!btn) return;
  const d = selectedDataset('plot-source');
  if (!d) { btn.disabled = true; btn.title = '请先在「数据来源」选择一个数据集'; return; }
  // 已经是边表（node1/node2）就不用再生成
  if (d.cols.indexOf('node1') >= 0 && d.cols.indexOf('node2') >= 0) {
    btn.disabled = true;
    btn.title = '当前数据已是 PPI 边表，直接选「PPI 蛋白互作网络」即可';
    return;
  }
  if (d.ref && !(Array.isArray(d.genes) && d.genes.length)) {
    btn.disabled = true;
    btn.title = '这份大数据集缺少可识别的基因列，暂不支持直接生成 PPI 子网';
    return;
  }
  const gi = pickGeneColumn(d);
  btn.disabled = gi < 0;
  btn.title = gi < 0
    ? '这份数据里找不到基因名/靶点名列'
    : ('把「' + d.cols[gi] + '」列的 ' + ((d.total_rows != null) ? d.total_rows : d.rows.length) + ' 个名字送去 STRING 查互作边');
}

$('btn-plot-make-ppi') && $('btn-plot-make-ppi').addEventListener('click', function () {
  const d = selectedDataset('plot-source');
  if (!d) { toast('请先选择数据集', 'warning'); return; }
  const gi = pickGeneColumn(d);
  if (gi < 0) { toast('找不到基因名/靶点名列', 'warning'); return; }
  const col = d.cols[gi];
  const uniq = (Array.isArray(d.genes) && d.genes.length)
    ? d.genes.slice()
    : Array.from(new Set(d.rows.map(function (r) {
        const v = r[col]; return (typeof v === 'string') ? v.trim() : '';
      }).filter(Boolean)));
  if (!uniq.length) { toast('这一列没有可取的名字（大数据集需含可识别的基因列）', 'warning'); return; }
  logEvent('INFO', 'make_ppi_from_dataset', { col: col, n: uniq.length, from: d.label });
  toast('正在用 ' + uniq.length + ' 个名字查 STRING 互作边…', 'info');
  state._ppiOrigin = 'plot';
  sendMsg('run_ppi', { targets: uniq, minScore: 700, origin: 'plot', req_id: -1 });
});

// ---------- 交互式 HTML 导出（2026-10-21）----------
// 为什么需要：静态 PNG 必须裁到可读子集（150 节点），而交互页可以放**全部节点**，
// 让用户自己缩放、点节点看邻居、按基因名搜索。两者互补：PNG 投稿，HTML 探索。
// 注意 HTML 不能投稿（期刊要 TIFF/EPS/PDF），界面上要写清。
function ppiEdgeDataset() {
  const d = selectedDataset('plot-source');
  if (!d || !d.cols) return null;
  if (!(d.cols.indexOf('node1') >= 0 && d.cols.indexOf('node2') >= 0)) return null;
  return d;
}

function maybeEnableHtmlExport() {
  const btn = $('btn-plot-html');
  if (!btn) return;
  const d = ppiEdgeDataset();
  btn.disabled = !d;
  btn.title = d ? ('将导出全部 ' + tableTotal(d) + ' 条边（不裁剪），可缩放/搜索')
                : '需要先选择一份含 node1 / node2 的 PPI 边表';
}

$('btn-plot-html') && $('btn-plot-html').addEventListener('click', function () {
  const d = ppiEdgeDataset();
  if (!d) { toast('请先在「数据来源」选择 PPI 边表（需含 node1 / node2 列）', 'warning'); return; }
  const htmlPayload = {
    title: 'PPI network',
    meta: ['STRING v12.0 physical subnetwork (combined score >= 700)',
           '全部节点，可缩放 / 点击看邻居 / 搜索基因名'],
    default_name: 'tcmnp_ppi_' + stamp() + '.html'
  };
  if (d.ref) htmlPayload.edges_ref = d.ref;
  else htmlPayload.edges = { cols: d.cols, rows: d.rows };
  sendMsg('export_html', htmlPayload);
  toast('正在生成交互式页面…', 'info');
});

rdesk.on('export_html_result', function (res) {
  logEvent('INFO', 'export_html_result', {
    ok: !!(res && res.ok), kb: (res && res.kb) || 0, error: (res && res.error) || ''
  });
  if (!res || res.ok !== true) {
    if (res && res.error === 'cancelled') return;
    toast('导出失败：' + ((res && res.error) || '未知错误'), 'error');
    return;
  }
  toast('已导出（' + res.kb + ' KB）：' + res.path, 'success');
});

// ---------- 图注（2026-12-18 J3：B 路线统一四项：图号 / 图型·参数 / 来源 / DPI） ----------
const PLOT_NAME = {
  tcm_net: '网络图', ppi_plot: 'PPI 蛋白互作网络', degree_plot: '度分布',
  tcm_sankey: '桑基图', tf_cirplot: 'TF–靶点环形图', cir_plot: '富集环形图',
  go_barplot: '富集柱状图', go_dotplot: '富集气泡图', pathway_ccplot: '通路弦图',
  venn_plot: '韦恩图'
};
function plotParamSummary(fn) {
  function v(id, dft) { const el = $(id); return el && el.value !== undefined && el.value !== '' ? el.value : dft; }
  if (fn === 'tcm_net') return '布局 ' + v('plot-layout', 'kk') + '，节点上限 ' + netMaxNodes();
  if (fn === 'ppi_plot') return '节点上限 ' + netMaxNodes() + '，度数阈值 ' + netMinDegree();
  if (fn === 'degree_plot' || fn === 'cir_plot' || fn === 'go_barplot' || fn === 'go_dotplot') return 'top ' + v('plot-top', '10');
  if (fn === 'tcm_sankey') return '节点总数 ' + sankeyMaxNodes();
  if (fn === 'pathway_ccplot') return '前 ' + ccplotTop() + ' 条通路，标注 top ' + ccplotMaxLabels();
  if (fn === 'venn_plot') return '韦恩类型 type=' + v('plot-venn-type', '1');
  return '';
}
function showPlotCaption(fn, res) {
  const el = $('plot-caption');
  if (!el) return;
  const meta = state.lastPlot && state.lastPlot.fn === fn ? state.lastPlot : null;
  const figNo = String((meta && meta.figNo) || state.figSeq || 1).padStart(2, '0');
  const dpi = (meta && meta.dpi) || ($('plot-dpi') ? $('plot-dpi').value : '150');
  const source = (meta && meta.sourceLabel) || '内置示例数据';
  const name = PLOT_NAME[fn] || fn || '图';
  const param = plotParamSummary(fn);
  let txt = '图 ' + figNo + ' · ' + name + '（' + (fn || 'plot') + (param ? '，' + param : '') + '）' +
            ' · 来源：' + source + ' · ' + dpi + ' dpi';
  if (fn === 'ppi_plot') {
    const d = ppiEdgeDataset();
    const nEdge = d ? d.rows.length : 0;
    txt += '；节点按度数保留前 ' + netMaxNodes() + ' 个核心基因，边为 STRING v12.0 物理互作（combined score ≥ 700，当前数据集 ' + nEdge + ' 条边）';
  }
  el.textContent = txt;
  el.hidden = false;
  el.style.display = '';
  show(el);
}

$('btn-plot-export').addEventListener('click', () => {
  const src = $('plot-img').src;
  if (!src) return;
  sendExportPng(src, 'tcmnp_plot_' + stamp() + '.png');
});

rdesk.on('export_png_result', function (res) {
  logEvent('INFO', 'export_png_result', { ok: !!(res && res.ok), error: (res && res.error) || '' });
  if (res && res.ok) toast('已导出：' + (res.path || ''), 'success');
  else if (res && res.error === 'cancelled') { /* 用户取消，不打扰 */ }
  else toast('导出失败：' + ((res && res.error) || '未知错误'), 'error');
});

// ---------- 结果页汇总（每条自带下载按钮）----------
function addResult(item) {
  item.id = 'r' + (state.results.length + 1);
  state.results.push(item);
  const emptyEl = $('result-empty');
  if (emptyEl) hide(emptyEl);
  const list = $('result-list');
  if (!list) return;

  const div = document.createElement('div');
  div.className = 'result-item';

  const meta = document.createElement('div');
  meta.className = 'result-meta';
  const sub = item.type === 'image'
    ? '图片'
    : (tableTotal(item.table) + ' 行 × ' +
       ((item.table && item.table.cols) ? item.table.cols.length : 0) + ' 列');
  meta.innerHTML = '<span class="result-title">' + escapeHtml(item.title) + '</span>' +
                   '<span class="result-sub">' + sub + '</span>';
  div.appendChild(meta);

  if (item.type === 'image') {
    const img = document.createElement('img');
    img.className = 'result-thumb';
    img.src = item.image;
    div.appendChild(img);
  }

  const actions = document.createElement('div');
  actions.className = 'result-actions';

  const btn = document.createElement('button');
  btn.className = 'btn tiny';
  if (item.type === 'image') {
    btn.textContent = '下载 PNG';
    btn.onclick = () => sendExportPng(item.image, item.filename);
  } else {
    btn.textContent = '下载 CSV';
    btn.onclick = () => sendExportCsv(item.table, item.filename);
  }
  actions.appendChild(btn);

  div.appendChild(actions);
  list.appendChild(div);
}

// ---------- toast（走 RDesk 原生通道；2026-12-18 J5 去掉带 6px 圆角的本地黑条兜底）----------
function toast(msg, type) {
  // RDesk rdesk.js 的原生 payload 契约是 { message, type, duration_ms }
  sendMsg('__toast__', { message: msg, type: type || 'info' });
}

// ---------- 初始化 ----------
rdesk.ready(function () {
  refreshQueryFields();
  refreshPlotFields();
  refreshTopoHint();
  // 2026-12-18 J4/J8：首屏补 aria-current（初始 active = 查询页）
  document.querySelectorAll('.nav-btn').forEach(function (b) {
    if (b.classList.contains('active')) b.setAttribute('aria-current', 'page');
  });
  logEvent('INFO', 'ui_ready', {});
});
