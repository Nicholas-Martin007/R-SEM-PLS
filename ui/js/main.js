// Application shell: views, menus, toolbar and project handling.
import { h, $, api, toast, guard, dialog, ask, confirmBox, menu, closeMenu, settings, download, icon } from './util.js';
import { Canvas, structure } from './canvas.js';
import { CALCS, TYPES, askSettings, run, runQuiet, blocked } from './calc.js';
import { reportNav, reportBody, toSheets, toHtml } from './report.js';
import { importDialog, shortCodes, derive, dataBody, scaleOf, isLong, codePrefix, codeMap } from './data.js';

const VERSION = '0.2.0';

const app = { view: 'project', projects: [], info: null, project: null, sel: null, open: new Set(settings.open || []) };
const KIND = { data: 'Data file', models: 'Model', reports: 'Report' }, ICON = { data: 'data', models: 'model', reports: 'report' };
const project = () => app.projects.find((p) => p.id === app.project);

// ---- Loading and saving ----
async function refresh() { app.projects = await api('projects'); if (!project()) app.project = app.projects[0]?.id ?? null; }
async function go(view) { await flush(); app.view = view; document.documentElement.dataset.context = view === 'compare' ? 'report' : view; render(); }
let timer, saving = Promise.resolve();
function saveSoon() { clearTimeout(timer); timer = setTimeout(() => guard(flush)(), 900); $('#status-right').textContent = 'Unsaved changes'; if (!app.dirty) { app.dirty = true; toolbar(); } }
async function flush() { clearTimeout(timer); if (app.dirty && app.model) { app.dirty = false; const { id, ...value } = app.model; saving = api('item/save', { project: app.project, kind: 'models', id, value }); await saving; $('#status-right').textContent = 'Saved'; } else await saving; }

async function openItem(kind, id, p = app.project) {
  await flush(); app.project = p; const v = await api('item/get', { project: p, kind, id });
  if (kind === 'data') { app.data = v; app.dstate = { tab: 'ind' }; return go('data'); }
  if (kind === 'reports') { app.report = v; app.saved = true; app.rstate = { current: v.canvas ? -1 : 0, tab: 0 }; return go('report'); }
  const known = project().data.map((d) => d.id); if (!known.includes(v.data)) { if (!known.length) throw new Error('Import a data file into this project first.'); v.data = known[0]; toast('The original data file is missing. The first data file of the project is used instead.', true); }
  await showModel(v);
}
async function showModel(model) {
  app.model = model; app.mdata = await api('item/get', { project: app.project, kind: 'data', id: model.data }); app.picked = new Set(); app.filter = ''; stopAuto();
  app.canvas = new Canvas(model, { results: null, info: Object.fromEntries(app.mdata.columns.map((c) => [c.name, c.label || c.name])), reports: reportPicker, onnamed: codeConstruct, onview: () => zoomFoot(),
    onchange: (same) => { saveSoon(); side(); if (!same) autoSoon(); }, onmode: (m, dropped) => { if (dropped) { app.picked.clear(); side(); } toolbar(); } });
  if (app.report?.modelId === model.id) showResults(app.report);
  await go('model'); if (longNames().length && !settings[`codes.${model.id}`]) await askCodes(); autoSoon();
}

// ---- Short codes for questionnaire items ----
const longNames = () => app.model.constructs.filter((c) => c.indicators.some(isLong));
// Codes that would clash with another column or with each other are refused.
function checkCodes(map, columns) { const used = new Set(columns.map((c) => c.name).filter((n) => !(n in map))); for (const n of Object.values(map)) { if (used.has(n)) throw new Error(`The code ${n} is already used. Choose another short code.`); used.add(n); } }
async function useCodes(map) {
  checkCodes(map, app.mdata.columns); await flush(); const v = app.canvas, f = (n) => map[n] || n;
  app.model.constructs.forEach((c) => { c.indicators = c.indicators.map(f); }); app.model.correlations.forEach((q) => { if (q.kind === 'x') { q.a = f(q.a); q.b = f(q.b); } });
  // The renaming of the columns starts before the first save, so model and data never disagree.
  const saved = renameColumns(app.mdata, map);
  v.info = Object.fromEntries(app.mdata.columns.map((c) => [c.name, c.label || c.name])); v.undoStack = []; v.redoStack = []; if (app.data?.id === app.mdata.id) app.data = null; app.picked.clear(); v.setResults(null); side(); await saved; toolbar(); autoSoon();
}
// A construct that has just been named, or has new indicators, gets its codes at once.
async function codeConstruct(name) {
  const c = app.canvas.lv(name); if (!c || /^Construct( \d+)?$/.test(name) || !c.indicators.some(isLong)) return;
  const taken = new Set(app.mdata.columns.map((q) => q.name)), base = codePrefix(name); let p = base, k = 2; const old = c.indicators.filter((i) => !isLong(i));
  // New questions continue the numbering of a construct that already has codes.
  const same = old.map((i) => /^(.*?)(\d+)$/.exec(i)).filter(Boolean); let map;
  if (same.length && same.every((q) => q[1] === same[0][1])) { let n = Math.max(...same.map((q) => +q[2])); map = Object.fromEntries(c.indicators.filter(isLong).map((i) => { do n++; while (taken.has(`${same[0][1]}${n}`)); return [i, `${same[0][1]}${n}`]; })); }
  else { map = codeMap(c.indicators, p); while (Object.values(map).some((n) => taken.has(n))) { p = `${base}${'ABCDEFGHIJ'[k++ - 2]}`; map = codeMap(c.indicators, p); } }
  await useCodes(map); const l = Object.values(map); toast(`Indicators are now ${l[0]}${l.length > 1 ? ` to ${l.at(-1)}` : ''}. Point at a box to read the full question.`);
}
async function askCodes() {
  const l = longNames(); if (!l.length) return toast('All indicators in this model already have short names.');
  const rows = l.map((c, i) => { const q = { c, own: false, name: h('input', { type: 'text', id: `name${i}`, value: c.name, 'aria-label': `Name of construct ${c.name}`, style: 'width:190px', oninput: () => { if (!q.own) q.code.value = codePrefix(q.name.value); draw(); } }), code: h('input', { type: 'text', id: `code${i}`, value: codePrefix(c.name), maxlength: 12, 'aria-label': `Short code for ${c.name}`, style: 'width:90px', oninput: () => { q.own = true; draw(); } }), shown: h('td', { class: 'txt' }) }; return q; });
  const map = (q) => (q.code.value.trim() ? codeMap(q.c.indicators, q.code.value.trim()) : {}), draw = () => rows.forEach((q) => { const v = Object.values(map(q)); q.shown.textContent = v.length ? (v.length > 2 ? `${v[0]}, ${v[1]} … ${v.at(-1)}` : v.join(', ')) : 'Full questions'; }); draw();
  const v = await dialog('Short codes for the indicators', h('div', { class: 'tablewrap', style: 'max-height:380px' }, h('table', {}, h('thead', {}, h('tr', {}, ['First question', 'Construct name', 'Short code', 'Result'].map((t) => h('th', { style: 'text-align:left' }, t)))), h('tbody', {}, rows.map((q) => h('tr', {}, h('th', { title: q.c.indicators[0], style: 'max-width:300px;white-space:normal;overflow:hidden' }, `${q.c.indicators[0].slice(0, 70)}${q.c.indicators[0].length > 70 ? '…' : ''}`), h('td', {}, q.name), h('td', {}, q.code), q.shown))))),
    [{ label: 'Keep full questions', value: null }, { label: 'Use these codes', primary: true, action: () => { const m = {}, names = app.model.constructs.map((c) => rows.find((q) => q.c === c)?.name.value.trim() ?? c.name); if (names.some((n) => !n)) throw new Error('Every construct needs a name.'); if (new Set(names).size < names.length) throw new Error('Two constructs have the same name.'); for (const q of rows) for (const [a, b] of Object.entries(map(q))) m[a] ??= b; if (!Object.keys(m).length) throw new Error('Enter at least one code.'); checkCodes(m, app.mdata.columns); return { m, names: rows.map((q) => [q.c.name, q.name.value.trim()]) }; } }], 'The yellow boxes contain whole questions. With a short code they become HER1, HER2 and so on in the model, new reports and exports. Point at a box to read the full question. You can correct the construct names here too.');
  if (!v) { settings[`codes.${app.model.id}`] = 'keep'; return; }
  await useCodes(v.m); for (const [a, b] of v.names) if (a !== b) await app.canvas.renameTo(a, b); toast(`${Object.keys(v.m).length} indicators now have short codes.`);
}

// Shows a report on the canvas, unless the model was changed after that calculation.
function showResults(r) { const v = app.canvas; if (r.canvas && structure(r.model) === structure(app.model)) { v.setResults(r.canvas); return true; } v.setResults(null); return false; }
const asReport = (c, r, m) => ({ ...r, name: `${m.name} - ${c.name}`, calc: c.key, calcName: c.name, created: new Date().toISOString(), modelId: m.id, dataId: m.data, info: app.canvas.info, model: structuredClone({ type: m.type, constructs: m.constructs, paths: m.paths, interactions: m.interactions, copulas: m.copulas, correlations: m.correlations, comments: m.comments }) });
function useReport(r, saved) { app.report = r; app.saved = saved; app.rstate = { current: r.canvas ? -1 : 0, tab: 0 }; }

// Report list above the model, as in the model view of SmartPLS.
function reportPicker() {
  const m = app.model, own = app.report?.modelId === m.id, l = (project()?.reports || []).filter((r) => r.modelId === m.id), time = (t) => new Date(t).toLocaleTimeString([], { hour12: false });
  if (!l.length && !own) return []; const now = own && !app.saved, value = own ? (app.saved ? app.report.id : 'now') : '';
  const pick = h('select', { id: 'pick-report', onchange: guard(async (e) => { if (e.target.value === 'now' || !e.target.value) return; const id = e.target.value; if (own && !app.saved && !app.report.auto && !await confirmBox('Unsaved report', `"${app.report.name}" is not saved. Discard it and show the other report?`, 'Discard')) return app.canvas.renderBar(); stopAuto(); useReport(await api('item/get', { project: app.project, kind: 'reports', id }), true); if (!showResults(app.report) && app.report.canvas) toast('The model was changed after this calculation. Open the report to see its results.'); }) },
    !own && h('option', { value: '' }, 'Choose a report'), now && h('option', { value: 'now' }, `${time(app.report.created)} - ${app.report.calcName}`), l.map((r) => h('option', { value: r.id }, r.name))); pick.value = value;
  return [h('div', {}, h('label', { for: 'pick-report' }, 'Report'), h('div', { class: 'row', style: 'flex-wrap:nowrap' }, pick, h('button', { class: 'btn primary', disabled: !own, onclick: guard(() => go('report')) }, 'Open report'), h('button', { class: 'btn danger icon', disabled: !own, title: 'Delete this report', 'aria-label': 'Delete this report', onclick: guard(dropReport) }, icon('trash'))))];
}
async function dropReport() {
  if (!await confirmBox('Delete report', `Delete "${app.report.name}"?${app.saved ? ' It is moved to the .trash folder of your workspace.' : ' It was not saved.'}`, 'Delete')) return;
  if (app.saved) await api('item/delete', { project: app.project, kind: 'reports', id: app.report.id }); app.report = null; await refresh(); app.canvas.setResults(null);
}

// ---- Automatic recalculation ----
// Only the two quick algorithms are repeated after each change. Bootstrapping is always started by the user.
const autoCalc = () => ({ pls: CALCS.pls[0], cbsem: CALCS.cbsem[0] })[app.model?.type];
let autoTimer, autoRun = 0;
function stopAuto() { clearTimeout(autoTimer); autoRun++; }
function note(t) { $('#status-text').textContent = t; }
function autoSoon() {
  stopAuto(); if (!settings.auto || !autoCalc() || app.canvas?.results) return; const c = autoCalc(), v = app.canvas, why = v.model.constructs.map((q) => v.todo(q) && `${q.name}: ${v.todo(q)}`).find(Boolean) || blocked(c, app.model, app.mdata);
  if (why) return note(why);
  const k = autoRun, m = app.model; note('Recalculating…');
  autoTimer = setTimeout(async () => { try { const r = await runQuiet(c, m, app.mdata, app.project, () => k !== autoRun); if (!r || k !== autoRun) return; const rep = { ...asReport(c, r, m), auto: true }; if (!app.report || app.report.auto || app.saved) useReport(rep, false); v.setResults(r.canvas); note(r.warning || `Updated in ${r.seconds.toFixed(1)} s`); } catch (e) { if (k === autoRun) note(`Not calculated: ${e.message}`); } }, 500);
}

// ---- Actions ----
async function newProject() { const n = await ask('New project', 'Project name', 'My project'); if (!n) return; app.project = (await api('project/create', { name: n })).id; app.open.add(app.project); await refresh(); app.sel = null; await go('project'); }
async function needProject() { if (!project()) await newProject(); if (!project()) throw new Error('Create a project first.'); }
async function importData(file) {
  await needProject(); if (!file) { const i = h('input', { type: 'file', accept: '.xlsx,.xlsm,.csv,.txt,.tsv,.sav' }); file = await new Promise((ok) => { i.onchange = () => ok(i.files[0]); i.oncancel = () => ok(null); i.click(); }); } if (!file) return;
  const v = await importDialog(file); if (!v) return; const { id } = await api('item/save', { project: app.project, kind: 'data', value: { ...v, sheets: undefined } }); app.open.add(app.project); await refresh(); await openItem('data', id);
}
async function newModel(type) {
  await needProject(); const files = project().data; if (!files.length) { toast('Import a data file first.', true); return importData(); }
  const base = { pls: 'pls-sem', cbsem: 'cb-sem', gsca: 'gsca', process: 'process', regression: 'regression' }[type], used = new Set(project().models.map((m) => m.name)); let n = base, k = 2; while (used.has(n)) n = `${base}-${k++}`;
  const name = h('input', { type: 'text', id: 'mn', value: n }), data = h('select', { id: 'md' }, files.map((d) => h('option', { value: d.id, selected: d.id === app.data?.id }, d.name)));
  const v = await dialog(`New ${TYPES[type]} model`, h('div', { class: 'form' }, h('label', { for: 'mn' }, 'Model name'), name, h('label', { for: 'md' }, 'Data file'), data), [{ label: 'Cancel', value: null }, { label: 'Save', primary: true, action: () => ({ name: name.value, type, data: data.value, constructs: [], paths: [], interactions: [], copulas: [] }) }]);
  if (!v) return; const { id } = await api('item/save', { project: app.project, kind: 'models', value: v }); app.open.add(app.project); await refresh(); await openItem('models', id);
}
async function calculate(c) {
  const no = blocked(c, app.model, app.mdata); if (no) throw new Error(no); stopAuto();
  await flush(); const m = app.model; let q; do q = await askSettings(c, m, app.mdata); while (q === 'reset'); if (!q) return;
  const r = await run(c, q.settings, m, app.mdata, app.project); if (!r) return toast('Calculation cancelled.');
  useReport(asReport(c, r, m), false); if (r.canvas) app.canvas.setResults(r.canvas); else app.canvas.renderBar();
  toast(`${c.name} finished in ${r.seconds.toFixed(1)} s.`); if (q.open) await go('report'); else toolbar();
}
// Copies the model to another method. What that method cannot use is left out and listed first.
async function convert(type) {
  await flush(); const { id, created, ...v } = structuredClone(app.model), lost = [], formative = v.constructs.filter((c) => c.mode === 'B').map((c) => c.name);
  const drop = (key, keep, text) => { if (!keep.includes(type) && v[key]?.length) { lost.push(`${v[key].length} ${text}`); v[key] = []; } };
  drop('interactions', ['pls', 'process'], 'moderating or quadratic effect(s) are left out.'); drop('copulas', ['pls'], 'Gaussian copula mark(s) are left out.'); drop('correlations', ['cbsem'], 'correlation(s) are left out.');
  if (type === 'cbsem' && formative.length) { v.constructs.forEach((c) => { c.mode = 'A'; }); lost.push(`Formative constructs become reflective: ${formative.join(', ')}. Check that this fits your theory.`); }
  const name = await dialog(`Convert to ${TYPES[type]}`, h('div', {}, h('label', { for: 'cn' }, 'Name of the new model'), h('input', { type: 'text', id: 'cn', value: `${v.name} (${TYPES[type]})`, style: 'width:100%' }), lost.length ? h('ul', { class: 'warn', style: 'margin-top:14px;padding-left:30px' }, lost.map((t) => h('li', {}, t))) : h('p', { class: 'muted', style: 'margin-top:14px' }, 'Everything in this model can be used.')), [{ label: 'Cancel', value: null }, { label: 'Convert', primary: true, action: () => $('#cn').value.trim() || undefined }], 'The current model stays unchanged.');
  if (!name) return; const n = await api('item/save', { project: app.project, kind: 'models', value: { ...v, type, name } }); await refresh(); await openItem('models', n.id);
}
const convertMenu = () => Object.entries(TYPES).filter(([k]) => k !== app.model.type).map(([k, t]) => { const single = app.model.constructs.every((c) => c.indicators.length === 1); return { label: `${t} model…`, action: () => convert(k), disabled: k === 'regression' && !single, title: k === 'regression' && !single ? 'Regression needs exactly one indicator per construct.' : null }; });
async function switchData(id) {
  const d = await api('item/get', { project: app.project, kind: 'data', id }), have = new Set(d.columns.map((c) => c.name)), gone = app.model.constructs.flatMap((c) => c.indicators).filter((i) => !have.has(i));
  if (gone.length && !await confirmBox('Use another data file', `${gone.length} indicator(s) of this model are not in "${d.name}" and will be removed: ${gone.slice(0, 8).join(', ')}${gone.length > 8 ? '…' : ''}`, 'Remove and continue')) return;
  app.model.data = id; app.model.constructs.forEach((c) => { c.indicators = c.indicators.filter((i) => have.has(i)); }); app.dirty = true; await flush(); if (app.report?.modelId === app.model.id && !app.saved) app.report = null; await showModel(app.model);
}
function dataMenu(e) { const r = e.currentTarget.getBoundingClientRect(), other = project().data.filter((d) => d.id !== app.model.data); menu(r.left, r.bottom, [{ label: 'Open data file', action: () => openItem('data', app.model.data) }, other.length && 'sep', other.length && { head: 'Use another data file' }, ...other.map((d) => ({ label: d.name, action: () => switchData(d.id) }))]); }
async function saveReport() { const n = await ask('Save report', 'Report name', app.report.name); if (!n) return; app.report.name = n; const { id } = await api('item/save', { project: app.project, kind: 'reports', value: app.report }); app.report.id = id; app.saved = true; app.open.add(app.project); await refresh(); render(); toast('Report saved in the project.'); }
async function exportExcel() { download(`${app.report.name}.xlsx`, await api('xlsx', { sheets: toSheets(app.report) })); }
function exportHtml() { download(`${app.report.name}.html`, new Blob([toHtml(app.report)], { type: 'text/html' })); }
async function toData() {
  const r = app.report, d = await api('item/get', { project: app.project, kind: 'data', id: r.dataId }), add = r.scores ? r.scores.names.map((n, j) => ({ name: `LV ${n}`, v: r.scores.rows.map((q) => q[j]), keep: r.scores.keep })) : [{ name: r.segment.name, v: r.segment.values, keep: r.segment.keep }];
  for (const a of add) { const v = Array(d.n).fill(null); a.keep.forEach((k, i) => { v[k - 1] = a.v[i]; }); let n = a.name, q = 2; while (d.columns.some((c) => c.name === n)) n = `${a.name} (${q++})`; d.columns.push({ name: n, kind: 'number', missing: v.filter((x) => x === null).length }); d.values.push(v); }
  const name = await ask('Create data file', `New data file with ${r.scores ? 'construct scores' : 'segment assignment'}`, `${d.name} + ${r.scores ? 'scores' : 'segments'}`); if (!name) return; const { id, ...value } = d; await api('item/save', { project: app.project, kind: 'data', value: { ...value, name, created: undefined } }); await refresh(); toast('Data file created in the project.');
}
async function compare() {
  const l = project().reports.filter((r) => r.id !== app.report.id); if (!l.length) throw new Error('Save at least one other report in this project first.');
  const pick = h('select', { id: 'cmp' }, l.map((r) => h('option', { value: r.id }, r.name))), id = await dialog('Compare reports', h('div', { class: 'form' }, h('label', { for: 'cmp' }, 'Compare with'), pick), [{ label: 'Cancel', value: null }, { label: 'Compare', primary: true, action: () => pick.value }]);
  if (!id) return; app.other = await api('item/get', { project: app.project, kind: 'reports', id }); if (app.rstate.current === -1 && !app.other.canvas) app.rstate.current = 0; await go('compare');
}
// Renames columns in a data file and in every model that uses it. The original text is kept as the label.
async function renameColumns(d, map) {
  const f = (n) => map[n] || n; d.columns.forEach((c) => { if (map[c.name]) { c.label ||= c.name; c.name = map[c.name]; } }); const { id, ...value } = d; await api('item/save', { project: app.project, kind: 'data', id, value });
  for (const m of project().models) { const { id: mid, ...v } = await api('item/get', { project: app.project, kind: 'models', id: m.id }); if (v.data !== d.id) continue; v.constructs.forEach((c) => { c.indicators = c.indicators.map(f); }); (v.correlations || []).forEach((q) => { if (q.kind === 'x') { q.a = f(q.a); q.b = f(q.b); } }); await api('item/save', { project: app.project, kind: 'models', id: mid, value: v }); }
  await refresh();
}
async function applyNames(map) { await renameColumns(app.data, map); app.model = null; app.dirty = false; render(); toast('Indicator names updated.'); }
async function saveData() { const { id, ...value } = app.data; await api('item/save', { project: app.project, kind: 'data', id, value }); await refresh(); }
async function renameItem(p, kind, item) {
  const n = await ask('Rename', 'Name', item?.name ?? p.name); if (!n) return;
  if (!item) await api('project/rename', { project: p.id, name: n }); else { const { id, ...value } = await api('item/get', { project: p.id, kind, id: item.id }); await api('item/save', { project: p.id, kind, id, value: { ...value, name: n } }); } await refresh(); render();
}
async function deleteItem(p, kind, item) {
  if (!await confirmBox('Delete', `Delete "${item?.name ?? p.name}"${item ? '' : ' with all its data, models and reports'}? It is moved to the .trash folder of your workspace.`, 'Delete')) return;
  if (item && app.model?.id === item.id) { app.model = null; app.dirty = false; } await api('item/delete', { project: p.id, kind, id: item?.id }); app.sel = null; await refresh(); await go('project');
}
const loadSample = async (f) => { const { id } = await api('sample', { file: f }); app.project = id; app.open.add(id); await refresh(); render(); toast('Sample project added.'); };

// ---- Menus and toolbar ----
const inModel = () => app.view === 'model', inReport = () => app.view === 'report';
const calcMenu = () => { const l = CALCS[app.model.type] || CALCS.pls; return [...new Set(l.map((c) => c.group))].flatMap((g) => [{ head: g }, ...l.filter((c) => c.group === g).map((c) => { const no = blocked(c, app.model, app.mdata); return { label: c.name, title: no || c.text, disabled: !!no, action: () => calculate(c) }; })]); };
const MENUS = {
  'PLS Studio': () => [{ label: 'New project…', action: newProject }, { label: 'Import data file…', action: () => importData() }, 'sep', ...Object.entries(TYPES).map(([k, t]) => ({ label: `New ${t} model…`, action: () => newModel(k) })), 'sep', { label: 'Save', key: 'Ctrl+S', action: save, disabled: !(inModel() || (inReport() && !app.saved)) }, { label: 'Export report to Excel', action: exportExcel, disabled: !inReport() }, { label: 'Export report to HTML', action: exportHtml, disabled: !inReport() }, { label: 'Export model as image (PNG)', action: image, disabled: !inModel() }, { label: 'Export model as SVG', action: () => download(`${app.model.name}.svg`, new Blob([app.canvas.svgText()], { type: 'image/svg+xml' })), disabled: !inModel() }, 'sep', { label: 'About PLS Studio', action: about }],
  Edit: () => [{ label: 'Undo', key: 'Ctrl+Z', action: () => app.canvas.undo(), disabled: !inModel() || !app.canvas.undoStack.length }, { label: 'Redo', key: 'Ctrl+Y', action: () => app.canvas.redo(), disabled: !inModel() || !app.canvas.redoStack.length }, 'sep', { label: 'Select all constructs', key: 'Ctrl+A', action: () => app.canvas.selectAll(), disabled: !inModel() }, { label: 'Delete selection', key: 'Del', action: () => app.canvas.remove(), disabled: !inModel() }],
  View: () => [{ label: 'Project view', action: () => go('project') }, { label: 'Current model', action: () => go('model'), disabled: !app.model }, { label: 'Latest report', action: () => go('report'), disabled: !app.report }, 'sep', { label: 'Fit model to window', action: () => app.canvas.fit(), disabled: !inModel() }, 'sep', { head: 'Decimals in reports' }, ...[2, 3, 4].map((n) => ({ label: `0.${'0'.repeat(n)}`, on: (settings.decimals ?? 3) === n, action: () => { settings.decimals = n; render(); } }))],
  Calculate: () => (app.model && inModel() ? calcMenu() : [{ label: 'Open a model to calculate', disabled: true }]),
  Accessibility: () => [{ head: 'Text size' }, ...[[1, 'Normal'], [1.15, 'Large'], [1.3, 'Larger']].map(([k, t]) => ({ label: t, on: (settings.scale || 1) === k, action: () => { settings.scale = k; theme(); } })), 'sep', { label: 'High contrast', on: !!settings.contrast, action: () => { settings.contrast = !settings.contrast; theme(); } }, { label: 'Mark results with ✓ and ✗', on: settings.marks !== false, action: () => { settings.marks = settings.marks === false; theme(); } }],
  Themes: () => [['light', 'Light'], ['classic', 'Classic blue and green'], ['dark', 'Dark'], ['system', 'Same as Windows']].map(([k, t]) => ({ label: t, on: (settings.theme || 'light') === k, action: () => { settings.theme = k; theme(); } })),
  Help: () => [{ label: 'How to start', action: help }],
};
async function image() { download(`${app.model.name}.png`, await app.canvas.png()); }
async function save() { if (inModel()) { app.dirty = true; await flush(); toast('Model saved.'); toolbar(); } else if (inReport() && !app.saved) await saveReport(); }
const help = () => dialog('How to start', h('ol', { style: 'max-width:560px;padding-left:20px' }, ['Create a project and import your data file (.xlsx, .csv or .sav).', 'For questionnaire exports, open the data file and choose Short codes.', 'Create a PLS-SEM model. Drag indicators from the left onto the canvas to create constructs.', 'Choose Connect and drag from one construct to another. Constructs turn blue when they are ready. Drop on a path to add a moderation.', 'Choose Calculate, then PLS-SEM algorithm, then Bootstrapping.'].map((t) => h('li', { style: 'margin-bottom:7px' }, t))), [{ label: 'Close', primary: true, value: true }]);
const about = () => dialog('About PLS Studio', h('div', { style: 'max-width:560px' }, h('p', {}, 'PLS Studio is an independent, open-source application for structural equation modeling. It uses R with lavaan, cSEM and REndo and is licensed under GPL-3.'), h('p', {}, 'It is not affiliated with or endorsed by SmartPLS GmbH.'), h('p', { class: 'muted' }, `Workspace: ${app.info.workspace}`), h('p', { class: 'muted' }, `R: ${app.info.r || 'not found'}`)), [{ label: 'Close', primary: true, value: true }]);

function toolbar() {
  const b = (ic, label, action, tone, o = {}) => h('button', { 'aria-pressed': o.on === undefined ? null : String(o.on), disabled: o.disabled, title: o.title || label, onclick: (e) => guard(action)(e) }, h('span', { class: `dot${tone ? ` t-${tone}` : ''}` }, icon(ic)), h('span', {}, label)), sep = () => h('div', { class: 'sep' }), c = app.canvas;
  const mode = (m, ic, label, t) => b(ic, label, () => c.setMode(c.mode === m ? 'select' : m), '', { on: c.mode === m, title: t }), drop = (list) => (e) => { const r = (e.currentTarget?.getBoundingClientRect ? e.currentTarget : $('#toolbar')).getBoundingClientRect(); menu(r.left, r.bottom, list()); };
  const look = { pls: ['model', 'dark'], cbsem: ['corr', 'orange'], gsca: ['connect', 'violet'], process: ['mod', 'teal'], regression: ['func', 'green'] };
  const sets = {
    project: () => [b('folder', 'New project', newProject, 'blue'), b('data', 'Import data', () => importData(), 'teal'), sep(), Object.entries(TYPES).map(([k, t]) => b(look[k][0], t.replace('Path analysis / ', ''), () => newModel(k), look[k][1], { title: `New ${t} model` })), (app.model || app.report) && sep(), app.model && b('edit', 'Open model', () => go('model'), 'green'), app.report && b('report', 'Last report', () => go('report'), 'amber')],
    data: () => [b('back', 'Back', () => go('project'), 'amber'), sep(), b('tag', 'Short codes', async () => { const m = await shortCodes(app.data); if (m) await applyNames(m); }, 'orange'), b('func', 'Derive', async () => { const l = await derive(app.data); if (!l) return; for (const q of l) { app.data.columns.push({ name: q.name, kind: 'number', missing: q.v.filter((x) => x === null).length }); app.data.values.push(q.v); } await saveData(); render(); toast(`${l.length} indicator(s) added.`); }, 'teal'), sep(), b('model', 'New PLS-SEM', () => newModel('pls'), 'dark')],
    model: () => { const t = app.model.type, plain = t === 'pls' || t === 'process'; return [b('back', 'Back', () => go('project'), 'amber'), b('save', 'Save', save, 'mint', { disabled: !app.dirty }), b('convert', 'Convert', drop(convertMenu), 'orange', { title: 'Copy this model to another method' }), b('gear', 'Calculate', drop(calcMenu), 'green'), sep(), mode('select', 'select', 'Select', 'Select and move (V)'), mode('lv', 'lv', t === 'pls' ? 'Latent variable' : 'Construct', 'Click the canvas to add a construct (L)'), mode('connect', 'connect', 'Connect', 'Drag from one construct to another (C)'),
      plain && mode('quad', 'quad', 'Quadratic effect', 'Click a path to add or remove a quadratic effect'), plain && mode('mod', 'mod', 'Moderating effect', 'Drag from the moderator onto a path (M)'), t === 'pls' && mode('gc', 'gc', 'Gaussian copula', 'Click the paths to test for endogeneity'), t === 'cbsem' && mode('corr', 'corr', 'Correlation', 'Correlate two constructs or two indicator error terms'), longNames().length > 0 && b('tag', 'Short codes', askCodes, 'orange', { title: 'Replace long questions with codes such as HER1' }), mode('note', 'note', 'Comment', 'Click the canvas to add a text'), b('trash', 'Delete', () => c.remove(), c.sel.size ? 'red' : '', { disabled: !c.sel.size, title: 'Delete the selection (Del)' })]; },
    report: () => [b('back', 'Back', () => go('project'), 'amber'), app.report.modelId && b('edit', 'Edit', async () => { if (app.model?.id === app.report.modelId) return go('model'); await openItem('models', app.report.modelId); }, 'blue', { title: 'Back to the model' }), sep(), b('save', 'Save report', saveReport, 'mint', { disabled: app.saved }), b('excel', 'Excel', exportExcel, 'teal'), b('html', 'HTML', exportHtml, 'teal'), (app.report.scores || app.report.segment) && [sep(), b('data', 'Create data file', toData, 'amber', { title: app.report.scores ? 'New data file with construct scores (for two-stage higher-order models)' : 'New data file with the segment of each case' })], sep(), b('compare', 'Compare', compare, 'teal')],
    compare: () => [b('back', 'Back', () => go('report'), 'amber')],
  };
  const keep = document.activeElement?.closest?.('#toolbar') && document.activeElement.title;
  $('#toolbar').replaceChildren(...sets[app.view]().flat(9).filter(Boolean)); if (keep) [...document.querySelectorAll('#toolbar button')].find((q) => q.title === keep)?.focus();
}
// Title bars of both panes.
function heads() {
  const t = (a, b2) => h('div', {}, h('b', { title: a }, a), h('small', {}, b2 || '\u00a0')), solid = (ic, l, fn) => h('button', { class: 'solid', title: l, 'aria-label': l, onclick: guard(fn) }, icon(ic)), P = project(), v = app.view, R = app.report;
  const tools = () => { settings.tools = settings.tools === false; app.canvas.props.hidden = settings.tools === false; app.canvas.renderProps(); heads(); };
  const main = { project: () => [t(app.sel ? P?.[app.sel.kind].find((q) => q.id === app.sel.id)?.name || '' : P?.name || 'Welcome', app.sel ? KIND[app.sel.kind] : P ? 'Project' : 'PLS Studio')], data: () => [t(app.data.name, `Data file: ${app.data.n} observations, ${app.data.columns.length} columns`)], model: () => [t(app.model.name, TYPES[app.model.type]), h('button', { 'aria-pressed': String(settings.tools !== false), onclick: tools }, 'Tools')], report: () => [t(R.name, app.saved ? 'Saved report' : 'Not saved yet')], compare: () => [t(`${R.name}  |  ${app.other.name}`, 'Report comparison')] }[v]();
  const left = { project: () => [t('Workspace', `${app.projects.length} project(s)`), solid('plus', 'New project', newProject)], data: () => [t('Data file', P?.name)], model: () => [t('Indicators', app.mdata.name), h('button', { class: 'solid', title: 'Data file', 'aria-label': 'Data file', 'aria-haspopup': 'menu', onclick: dataMenu }, icon('db'))], report: () => [t(R.calcName || 'Report', new Date(R.created).toLocaleString())], compare: () => [t('Report comparison', P?.name)] }[v]();
  $('#head').replaceChildren(...main); return h('div', { class: 'head' }, left);
}
const board = () => (app.view === 'model' ? app.canvas : app.view === 'report' && app.rstate.current === -1 ? app.rstate.canvas : null);
function zoomFoot() { const c = board(), i = $('#zoom'); if (!c || !i) return; const p = Math.round(100 * c.view.k); i.value = p; i.setAttribute('aria-valuetext', `${p}%`); $('#zoom-text').textContent = `${p}%`; }
function foot() {
  const c = board(), m = app.view === 'model', can = m && !!autoCalc(), by = (l, fn) => h('button', { class: 'link', 'aria-haspopup': 'menu', onclick: (e) => { const r = e.currentTarget.getBoundingClientRect(); menu(r.left, r.top - 260, fn()); } }, l);
  const set = (k, v) => () => { app[k] = v; side(); }, row = (k, v, t, d) => ({ label: t, on: (app[k] || d) === v, action: set(k, v) });
  $('#foot-side').replaceChildren(h('span', {}, h('b', {}, 'PLS Studio '), `v. ${VERSION}`), ...(m ? [h('span', { class: 'grow' }), by('Filter', () => [{ head: 'Show indicators' }, row('only', 'all', 'All', 'all'), row('only', 'free', 'Not used in the model', 'all'), row('only', 'used', 'Used in the model', 'all'), 'sep', ...['MET', 'ORD', 'CAT', '0|1'].map((q) => row('only', q, q, 'all'))]), by('Sort', () => [{ head: 'Sort indicators by' }, row('sort', 'index', 'Position in the data file', 'index'), row('sort', 'name', 'Name', 'index'), row('sort', 'scale', 'Scale', 'index')])] : []));
  $('#foot-main').replaceChildren(...(m ? [h('label', { class: 'switch', title: can ? 'Repeats the basic algorithm after every change to the model' : 'Available for PLS-SEM and CB-SEM models' }, 'Recalculate automatically', h('input', { type: 'checkbox', role: 'switch', checked: can && !!settings.auto, disabled: !can, onchange: (e) => { settings.auto = e.target.checked; note(''); autoSoon(); } }))] : []));
  $('#foot-view').replaceChildren(...(c ? [h('div', { class: 'row', style: 'flex-wrap:nowrap' }, h('button', { class: 'btn small', title: 'Back to 100%', onclick: () => board()?.zoomTo(1) }, 'Reset'), h('span', { id: 'zoom-text', style: 'min-width:44px;text-align:right' }), h('input', { type: 'range', id: 'zoom', min: 20, max: 250, 'aria-label': 'Zoom', oninput: (e) => board()?.zoomTo(e.target.value / 100) }))] : [])); if (c) { c.onview = zoomFoot; zoomFoot(); }
}

// ---- Views ----
function tree() {
  const row = (cls, ic, label, on, click, open, ctx) => h('button', { class: cls, role: 'treeitem', 'aria-selected': String(on), title: label, onclick: click, ondblclick: open, onkeydown: (e) => { if (e.key === 'Enter' && open) { e.preventDefault(); open(); } if (e.key === 'ContextMenu' || (e.shiftKey && e.key === 'F10')) { e.preventDefault(); const r = e.target.getBoundingClientRect(); menu(r.left + 30, r.bottom, ctx); } }, oncontextmenu: (e) => { e.preventDefault(); menu(e.clientX, e.clientY, ctx); } }, icon(ic), h('span', {}, label));
  return h('div', { class: 'tree scroll', role: 'tree', 'aria-label': 'Projects' }, app.projects.length ? app.projects.map((p) => { const open = app.open.has(p.id), base = [{ label: 'Rename…', action: () => renameItem(p) }, { label: 'Delete…', action: () => deleteItem(p) }];
    return [row('', 'folder', `${open ? '▾' : '▸'} ${p.name}`, app.project === p.id && !app.sel, () => { const same = app.project === p.id && !app.sel; app.project = p.id; app.sel = null; if (same || !open) open ? app.open.delete(p.id) : app.open.add(p.id); settings.open = [...app.open]; render(); }, null, base),
      open && Object.keys(KIND).map((k) => p[k].map((i) => row('l1', ICON[k], i.name, app.sel?.id === i.id, () => { app.project = p.id; if (app.sel?.id !== i.id) { app.sel = { kind: k, id: i.id }; render(); } }, () => guard(openItem)(k, i.id, p.id), [{ label: 'Open', key: 'Enter', action: () => openItem(k, i.id, p.id) }, { label: 'Rename…', action: () => renameItem(p, k, i) }, { label: 'Duplicate', action: async () => { await api('item/duplicate', { project: p.id, kind: k, id: i.id }); await refresh(); render(); } }, 'sep', { label: 'Delete…', action: () => deleteItem(p, k, i) }])))]; }) : h('p', { class: 'muted', style: 'padding:10px' }, 'No projects yet. Create one or add the sample project.'));
}
function welcome() {
  const i = app.sel && project()?.[app.sel.kind].find((q) => q.id === app.sel.id), card = (t, d, label, fn, primary) => h('div', { class: 'card' }, h('h3', {}, t), h('p', {}, d), h('button', { class: `btn small${primary ? ' primary' : ''}`, onclick: guard(fn) }, label));
  return h('div', { class: 'page' }, !app.info.r && h('p', { class: 'warn' }, 'R was not found on this computer. Install R 4.1 or newer to run calculations.'),
    i && [h('h1', {}, i.name), h('p', { class: 'muted' }, [KIND[app.sel.kind], app.sel.kind === 'models' && TYPES[i.type], i.n && `${i.n} observations, ${i.columns} columns`, i.created && `created ${new Date(i.created).toLocaleString()}`].filter(Boolean).join(' · ')), h('div', { class: 'row', style: 'margin-bottom:26px' }, h('button', { class: 'btn primary', onclick: () => guard(openItem)(app.sel.kind, i.id) }, 'Open'), h('button', { class: 'btn', onclick: () => guard(renameItem)(project(), app.sel.kind, i) }, 'Rename'), h('button', { class: 'btn', onclick: () => guard(deleteItem)(project(), app.sel.kind, i) }, 'Delete'))],
    !i && project() && [h('h1', {}, project().name), h('div', { class: 'cards' }, card('Data', project().data.length ? `${project().data.length} data file(s) in this project.` : 'Import an Excel, CSV or SPSS file. You can also drop it anywhere in this window.', 'Import data', () => importData(), !project().data.length), card('Model', project().models.length ? `${project().models.length} model(s) in this project.` : 'Draw a path model from your indicators.', 'New PLS-SEM model', () => newModel('pls'), project().data.length && !project().models.length))],
    !project() && [h('h1', {}, 'Welcome to PLS Studio'), h('div', { class: 'cards' }, card('Start your own analysis', 'Create a project, import your data and draw the model.', 'New project', newProject, true))],
    h('h2', {}, 'Sample projects'), h('div', { class: 'cards' }, app.info.samples.map((q) => card(q.name, q.text, 'Add to workspace', () => loadSample(q.file)))));
}
function indicators() {
  const used = new Set(app.model.constructs.flatMap((c) => c.indicators)), all = app.mdata.columns.map((c, j) => ({ ...c, no: j, scale: scaleOf(c, app.mdata.values[j]) })).filter((c) => c.kind !== 'text'), only = app.only || 'all', by = app.sort || 'index';
  const cols = all.filter((c) => only === 'all' || (only === 'free' ? !used.has(c.name) : only === 'used' ? used.has(c.name) : c.scale === only)).sort((a, b) => (by === 'name' ? a.name.localeCompare(b.name, undefined, { numeric: true }) : by === 'scale' ? a.scale.localeCompare(b.scale) || a.no - b.no : a.no - b.no)); let last = null; const list = h('div', { class: 'scroll inds', role: 'group', 'aria-label': 'Indicators' });
  const fill = () => { const l = cols.filter((c) => !app.filter || `${c.name} ${c.label || ''}`.toLowerCase().includes(app.filter.toLowerCase())); list.replaceChildren(...(l.length ? l.map((c, i) => h('button', { class: `ind${used.has(c.name) ? ' used' : ''}`, draggable: true, title: `${c.label || c.name}${used.has(c.name) ? ' (used in the model)' : ''}`, 'aria-pressed': String(app.picked.has(c.name)),
    onclick: (e) => { if (e.shiftKey && last !== null) l.slice(Math.min(last, i), Math.max(last, i) + 1).forEach((k) => app.picked.add(k.name)); else if (e.ctrlKey || app.picked.has(c.name) || !e.detail) app.picked.has(c.name) ? app.picked.delete(c.name) : app.picked.add(c.name); else app.picked = new Set([c.name]); last = i; fill(); list.children[i].focus(); make.disabled = !app.picked.size; },
    ondragstart: (e) => { if (!app.picked.has(c.name)) app.picked = new Set([c.name]); e.dataTransfer.setData('application/x-indicators', JSON.stringify(all.map((k) => k.name).filter((n) => app.picked.has(n)))); e.dataTransfer.effectAllowed = 'copy'; } }, h('span', { class: 'n' }, c.no), h('span', {}, c.name), h('span', {}, c.scale))) : [h('p', { class: 'muted', style: 'padding:12px' }, 'No indicators match the search or filter.')])); };
  const make = h('button', { class: 'btn small', disabled: !app.picked.size, style: 'margin:8px', onclick: () => { const l = all.map((k) => k.name).filter((n) => app.picked.has(n)), v = app.canvas, s = v.selected(); app.picked.clear(); if (s.length === 1) v.addIndicators(s[0].name, l); else v.addConstruct((v.board.clientWidth / 2 - v.view.x) / v.view.k, (v.board.clientHeight / 2 - v.view.y) / v.view.k, l); side(); } }, app.canvas.selected().length === 1 ? 'Add to selected construct' : 'Create construct'); fill();
  return [h('div', { style: 'padding:8px' }, h('input', { type: 'search', placeholder: `Search ${all.length} indicators, ${used.size} used`, 'aria-label': 'Search indicators', value: app.filter || '', style: 'width:100%', oninput: (e) => { app.filter = e.target.value; fill(); } })), list, make];
}
function side() {
  const top = $('#side .scroll')?.scrollTop || 0;
  $('#side').replaceChildren(heads(), ...{ project: () => [tree()], data: () => [h('div', { class: 'tree scroll' }, [['ind', 'Indicators'], ['raw', 'Raw data']].map(([k, t]) => h('button', { 'aria-current': String(app.dstate.tab === k), onclick: () => { app.dstate.tab = k; render(); } }, icon('data'), h('span', {}, t))))], model: indicators,
    report: () => [reportNav(app.report, app.rstate, () => render(true))], compare: () => [reportNav(app.report, app.rstate, () => render(true))] }[app.view]());
  const l = $('#side .scroll'); if (l) l.scrollTop = top;
}
function render(keep) {
  closeMenu(); document.title = `${{ project: 'Projects', data: app.data?.name, model: app.model?.name, report: app.report?.name, compare: 'Compare reports' }[app.view]} - PLS Studio`; toolbar(); side(); const d = $('#detail'); if (!keep) d.scrollTop = 0;
  const twin = (r) => { const q = app.report.sections[app.rstate.current], i = app.rstate.current === -1 ? -1 : r.sections.findIndex((x) => x.name === q.name && x.group === q.group); return h('div', {}, i === -1 && app.rstate.current !== -1 ? h('p', { class: 'note', style: 'margin:20px' }, `"${q.name}" is not part of ${r.name}.`) : reportBody(r, { ...app.rstate, current: i, show: null }, () => render(true))); };
  d.replaceChildren({ project: welcome, data: () => dataBody(app.data, app.dstate, { rename: guard(async (n) => { const v = await ask('Rename indicator', 'Name', n); if (!v || v === n) return; if (app.data.columns.some((c) => c.name === v)) throw new Error('This name is already used.'); await applyNames({ [n]: v }); }), rescale: guard(async (c, v) => { c.scale = v; await saveData(); toast(`Scale of ${c.name} saved.`); }) }), model: () => app.canvas.el, report: () => reportBody(app.report, app.rstate, () => render(true)), compare: () => { const box = h('div', { class: 'compare' }, twin(app.report), twin(app.other)); return box; } }[app.view]());
  foot(); note(app.view === 'model' ? '' : project() ? `Project: ${project().name}` : 'Ready'); if (app.view === 'model') app.canvas.renderBar();
}
function theme() {
  const t = settings.theme || 'light', d = document.documentElement; d.dataset.theme = t === 'system' ? (matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light') : t;
  d.dataset.contrast = settings.contrast ? 'high' : 'normal'; d.dataset.marks = settings.marks === false ? 'off' : 'on'; d.style.setProperty('--ui', settings.scale || 1);
}

// ---- Global input ----
Object.keys(MENUS).forEach((n) => $('#menubar').append(h('button', { 'aria-haspopup': 'menu', 'aria-expanded': 'false', onclick: (e) => { const b = e.currentTarget, open = b.getAttribute('aria-expanded') === 'true'; closeMenu(); if (open) return; const r = b.getBoundingClientRect(); menu(r.left, r.bottom, MENUS[n]()); b.setAttribute('aria-expanded', true); } }, n)));
addEventListener('keydown', (e) => {
  if (document.querySelector('dialog[open]')) return; const k = e.key.toLowerCase(), typing = e.target.matches?.('input, select, textarea');
  if (e.ctrlKey && k === 's') { e.preventDefault(); return guard(save)(); } if (typing || !inModel()) return; const c = app.canvas;
  if (e.ctrlKey && k === 'z') { e.preventDefault(); c.undo(); } else if (e.ctrlKey && k === 'y') { e.preventDefault(); c.redo(); } else if (e.ctrlKey && k === 'a') { e.preventDefault(); c.selectAll(); }
  else if (k === 'delete' || k === 'backspace') c.remove(); else if (k === 'f2' && c.selected().length === 1) guard(() => c.rename(c.selected()[0].name))(); else if (!e.ctrlKey && !e.altKey && { v: 1, c: 1, l: 1 }[k]) c.setMode({ v: 'select', c: 'connect', l: 'lv' }[k]); else if (!e.ctrlKey && k === 'm' && ['pls', 'process'].includes(app.model.type)) c.setMode('mod'); else if (k === 'escape') { c.sel.clear(); c.setMode('select'); }
});
addEventListener('dragover', (e) => { if (e.dataTransfer?.types.includes('Files')) e.preventDefault(); });
addEventListener('drop', (e) => { const f = e.dataTransfer?.files[0]; if (f) { e.preventDefault(); guard(importData)(f); } });
addEventListener('beforeunload', (e) => { if (app.dirty) { guard(flush)(); e.preventDefault(); } });
const split = $('#split'), width = (w) => { w = Math.min(600, Math.max(180, w)); document.documentElement.style.setProperty('--side', `${w}px`); settings.side = w; };
split.addEventListener('pointerdown', (e) => { split.setPointerCapture(e.pointerId); const m = (q) => width(q.clientX); split.addEventListener('pointermove', m); split.addEventListener('pointerup', () => split.removeEventListener('pointermove', m), { once: true }); });
split.addEventListener('keydown', (e) => { const d = { ArrowLeft: -20, ArrowRight: 20 }[e.key]; if (d) width($('#side').offsetWidth + d); });

theme(); if (settings.side) width(settings.side);
guard(async () => { app.info = await api('info'); await refresh(); await go('project'); })();
window.plsStudio = app;
