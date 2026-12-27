// Application shell: views, menus, toolbar and project handling.
import { h, $, api, toast, guard, dialog, ask, confirmBox, menu, closeMenu, settings, download, icon } from './util.js';
import { Canvas } from './canvas.js';
import { CALCS, TYPES, askSettings, run } from './calc.js';
import { reportNav, reportBody, toSheets, toHtml } from './report.js';
import { importDialog, shortCodes, derive, dataBody } from './data.js';

const app = { view: 'project', projects: [], info: null, project: null, sel: null, open: new Set(settings.open || []) };
const KIND = { data: 'Data file', models: 'Model', reports: 'Report' }, ICON = { data: 'data', models: 'model', reports: 'report' };
const project = () => app.projects.find((p) => p.id === app.project);

// ---- Loading and saving ----
async function refresh() { app.projects = await api('projects'); if (!project()) app.project = app.projects[0]?.id ?? null; }
async function go(view) { await flush(); app.view = view; document.documentElement.dataset.context = view === 'compare' ? 'report' : view; render(); }
let timer, saving = Promise.resolve();
function saveSoon() { clearTimeout(timer); timer = setTimeout(() => guard(flush)(), 900); $('#status-right').textContent = 'Unsaved changes'; app.dirty = true; toolbar(); }
async function flush() { clearTimeout(timer); if (app.dirty && app.model) { app.dirty = false; const { id, ...value } = app.model; saving = api('item/save', { project: app.project, kind: 'models', id, value }); await saving; $('#status-right').textContent = 'Saved'; } else await saving; }

async function openItem(kind, id, p = app.project) {
  await flush(); app.project = p; const v = await api('item/get', { project: p, kind, id });
  if (kind === 'data') { app.data = v; app.dstate = { tab: 'ind' }; return go('data'); }
  if (kind === 'reports') { app.report = v; app.saved = true; app.rstate = { current: v.canvas ? -1 : 0, tab: 0 }; return go('report'); }
  const known = project().data.map((d) => d.id); if (!known.includes(v.data)) { if (!known.length) throw new Error('Import a data file into this project first.'); v.data = known[0]; toast('The original data file is missing. The first data file of the project is used instead.', true); }
  await showModel(v);
}
async function showModel(model, results) {
  app.model = model; app.mdata = await api('item/get', { project: app.project, kind: 'data', id: model.data }); app.picked = new Set();
  app.canvas = new Canvas(model, { results, info: Object.fromEntries(app.mdata.columns.map((c) => [c.name, c.label || c.name])), onchange: () => { saveSoon(); side(); }, onmode: (m, dropped) => { if (dropped) { app.picked.clear(); side(); } toolbar(); } });
  await go('model');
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
  await flush(); const m = app.model; let q; do q = await askSettings(c, m, app.mdata); while (q === 'reset'); if (!q) return;
  const r = await run(c, q.settings, m, app.mdata, app.project); if (!r) return toast('Calculation cancelled.');
  app.report = { ...r, name: `${m.name} - ${c.name}`, calc: c.key, calcName: c.name, created: new Date().toISOString(), modelId: m.id, dataId: m.data, info: app.canvas.info, model: structuredClone({ constructs: m.constructs, paths: m.paths, interactions: m.interactions, copulas: m.copulas }) };
  app.saved = false; app.rstate = { current: r.canvas ? -1 : 0, tab: 0 };
  if (r.canvas) { const v = app.canvas; v.results = r.canvas; if (r.canvas.paths.some((p) => p.p != null)) Object.assign(v.show, { inner: 'coefp', outer: 'loadp' }); v.render(); }
  toast(`${c.name} finished in ${r.seconds.toFixed(1)} s.`); if (q.open) await go('report'); else toolbar();
}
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
async function applyNames(map) {
  const d = app.data; d.columns.forEach((c) => { if (map[c.name]) { c.label ||= c.name; c.name = map[c.name]; } }); await saveData();
  for (const m of project().models) { const v = await api('item/get', { project: app.project, kind: 'models', id: m.id }); if (v.data !== d.id) continue; const { id, ...value } = v; value.constructs.forEach((c) => { c.indicators = c.indicators.map((i) => map[i] || i); }); await api('item/save', { project: app.project, kind: 'models', id, value }); }
  app.model = null; app.dirty = false; render(); toast('Indicator names updated.');
}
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
const calcMenu = () => { const l = CALCS[app.model.type] || CALCS.pls; return [...new Set(l.map((c) => c.group))].flatMap((g) => [{ head: g }, ...l.filter((c) => c.group === g).map((c) => ({ label: c.name, title: c.text, action: () => calculate(c) }))]); };
const MENUS = {
  File: () => [{ label: 'New project…', action: newProject }, { label: 'Import data file…', action: () => importData() }, 'sep', ...Object.entries(TYPES).map(([k, t]) => ({ label: `New ${t} model…`, action: () => newModel(k) })), 'sep', { label: 'Save', key: 'Ctrl+S', action: save, disabled: !(inModel() || (inReport() && !app.saved)) }, { label: 'Export report to Excel', action: exportExcel, disabled: !inReport() }, { label: 'Export report to HTML', action: exportHtml, disabled: !inReport() }, { label: 'Export model as image (PNG)', action: image, disabled: !inModel() }, { label: 'Export model as SVG', action: () => download(`${app.model.name}.svg`, new Blob([app.canvas.svgText()], { type: 'image/svg+xml' })), disabled: !inModel() }],
  Edit: () => [{ label: 'Undo', key: 'Ctrl+Z', action: () => app.canvas.undo(), disabled: !inModel() || !app.canvas.undoStack.length }, { label: 'Redo', key: 'Ctrl+Y', action: () => app.canvas.redo(), disabled: !inModel() || !app.canvas.redoStack.length }, 'sep', { label: 'Select all constructs', key: 'Ctrl+A', action: selectAll, disabled: !inModel() }, { label: 'Delete selection', key: 'Del', action: () => app.canvas.remove(), disabled: !inModel() }],
  View: () => [{ label: 'Project view', action: () => go('project') }, { label: 'Current model', action: () => go('model'), disabled: !app.model }, { label: 'Latest report', action: () => go('report'), disabled: !app.report }, 'sep', { label: 'Fit model to window', action: () => app.canvas.fit(), disabled: !inModel() }, 'sep', { head: 'Decimals in reports' }, ...[2, 3, 4].map((n) => ({ label: `0.${'0'.repeat(n)}${(settings.decimals ?? 3) === n ? '  ✓' : ''}`, action: () => { settings.decimals = n; render(); } }))],
  Themes: () => [['light', 'Light'], ['dark', 'Dark'], ['system', 'Same as Windows']].map(([k, t]) => ({ label: `${t}${(settings.theme || 'light') === k ? '  ✓' : ''}`, action: () => { settings.theme = k; theme(); } })),
  Calculate: () => (app.model && inModel() ? calcMenu() : [{ label: 'Open a model to calculate', disabled: true }]),
  Help: () => [{ label: 'How to start', action: help }, { label: 'About PLS Studio', action: about }],
};
async function image() { download(`${app.model.name}.png`, await app.canvas.png()); }
function selectAll() { app.canvas.sel = new Set(app.canvas.model.constructs.map((c) => `c:${c.name}`)); app.canvas.render(); }
async function save() { if (inModel()) { app.dirty = true; await flush(); toast('Model saved.'); toolbar(); } else if (inReport() && !app.saved) await saveReport(); }
const help = () => dialog('How to start', h('ol', { style: 'max-width:560px;padding-left:20px' }, ['Create a project and import your data file (.xlsx, .csv or .sav).', 'For questionnaire exports, open the data file and choose Short codes.', 'Create a PLS-SEM model. Drag indicators from the left onto the canvas to create constructs.', 'Choose Connect and drag from one construct to another. Drop on a path to add a moderation.', 'Choose Calculate, then PLS-SEM algorithm, then Bootstrapping.'].map((t) => h('li', { style: 'margin-bottom:7px' }, t))), [{ label: 'Close', primary: true, value: true }]);
const about = () => dialog('About PLS Studio', h('div', { style: 'max-width:560px' }, h('p', {}, 'PLS Studio is an independent, open-source application for structural equation modeling. It uses R with lavaan, cSEM and REndo and is licensed under GPL-3.'), h('p', {}, 'It is not affiliated with or endorsed by SmartPLS GmbH.'), h('p', { class: 'muted' }, `Workspace: ${app.info.workspace}`), h('p', { class: 'muted' }, `R: ${app.info.r || 'not found'}`)), [{ label: 'Close', primary: true, value: true }]);

function toolbar() {
  const b = (ic, label, action, o = {}) => h('button', { 'aria-pressed': o.on === undefined ? null : String(o.on), disabled: o.disabled, title: o.title || label, onclick: (e) => guard(action)(e) }, icon(ic), h('span', {}, label)), sep = () => h('div', { class: 'sep' }), title = (t, u) => h('div', { class: 'title' }, t, h('small', {}, u)), c = app.canvas;
  const mode = (m, ic, label, t) => b(ic, label, () => c.setMode(c.mode === m ? 'select' : m), { on: c.mode === m, title: t });
  const sets = {
    project: () => [b('folder', 'New project', newProject), b('data', 'Import data', () => importData()), sep(), Object.entries(TYPES).map(([k, t]) => b(k === 'pls' ? 'model' : k === 'regression' ? 'func' : 'connect', t.replace('Path analysis / ', ''), () => newModel(k))), sep(), app.model && b('model', 'Open model', () => go('model')), app.report && b('report', 'Last report', () => go('report'))],
    data: () => [b('back', 'Back', () => go('project')), sep(), b('tag', 'Short codes', async () => { const m = await shortCodes(app.data); if (m) await applyNames(m); }), b('func', 'Derive', async () => { const l = await derive(app.data); if (!l) return; for (const q of l) { app.data.columns.push({ name: q.name, kind: 'number', missing: q.v.filter((x) => x === null).length }); app.data.values.push(q.v); } await saveData(); render(); toast(`${l.length} indicator(s) added.`); }), sep(), b('model', 'New PLS-SEM', () => newModel('pls')), title(app.data.name, 'Data file')],
    model: () => [b('back', 'Back', () => go('project')), b('save', 'Save', save, { disabled: !app.dirty }), sep(), mode('select', 'select', 'Select', 'Select and move (V)'), mode('lv', 'lv', 'Latent variable', 'Click the canvas to add a construct (L)'), mode('connect', 'connect', 'Connect', 'Drag from one construct to another, or onto a path to moderate it (C)'), mode('quad', 'quad', 'Quadratic', 'Click a path to add or remove a quadratic effect'), app.model.type === 'pls' && mode('gc', 'gc', 'Gaussian copula', 'Click the paths to test for endogeneity'), sep(), b('undo', 'Undo', () => c.undo(), { disabled: !c.undoStack.length }), b('redo', 'Redo', () => c.redo(), { disabled: !c.redoStack.length }), sep(), b('play', 'Calculate', (e) => { const r = e.currentTarget?.getBoundingClientRect?.() || $('#toolbar').getBoundingClientRect(); menu(r.left, r.bottom, calcMenu()); }), app.report?.modelId === app.model.id && b('report', 'Report', () => go('report')), b('image', 'Image', image), title(app.model.name, `${TYPES[app.model.type]} · ${app.mdata.name}`)],
    report: () => [b('back', 'Back', () => go('project')), app.report.modelId && b('edit', 'Edit', async () => { if (app.model?.id === app.report.modelId) return go('model'); await openItem('models', app.report.modelId); }), sep(), b('save', 'Save report', saveReport, { disabled: app.saved }), b('excel', 'Excel', exportExcel), b('html', 'HTML', exportHtml), b('compare', 'Compare', compare), (app.report.scores || app.report.segment) && [sep(), b('data', 'Create data file', toData, { title: app.report.scores ? 'New data file with construct scores (for two-stage higher-order models)' : 'New data file with the segment of each case' })], title(app.report.name, app.saved ? 'Saved report' : 'Not saved yet')],
    compare: () => [b('back', 'Back', () => go('report')), title(`${app.report.name}  |  ${app.other.name}`, 'Report comparison')],
  };
  $('#toolbar').replaceChildren(...sets[app.view]().flat(9).filter(Boolean));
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
  const used = new Set(app.model.constructs.flatMap((c) => c.indicators)), cols = app.mdata.columns.filter((c) => c.kind !== 'text'); let last = null; const list = h('div', { class: 'scroll', role: 'group', 'aria-label': 'Indicators' });
  const fill = () => { const l = cols.filter((c) => !app.filter || `${c.name} ${c.label || ''}`.toLowerCase().includes(app.filter.toLowerCase())); list.replaceChildren(...l.map((c, i) => h('button', { class: `ind${used.has(c.name) ? ' used' : ''}`, draggable: true, title: `${c.label || c.name}${used.has(c.name) ? ' (used in the model)' : ''}`, 'aria-pressed': String(app.picked.has(c.name)),
    onclick: (e) => { if (e.shiftKey && last !== null) l.slice(Math.min(last, i), Math.max(last, i) + 1).forEach((k) => app.picked.add(k.name)); else if (e.ctrlKey || app.picked.has(c.name) || !e.detail) app.picked.has(c.name) ? app.picked.delete(c.name) : app.picked.add(c.name); else app.picked = new Set([c.name]); last = i; fill(); list.children[i].focus(); make.disabled = !app.picked.size; },
    ondragstart: (e) => { if (!app.picked.has(c.name)) app.picked = new Set([c.name]); e.dataTransfer.setData('application/x-indicators', JSON.stringify(cols.map((k) => k.name).filter((n) => app.picked.has(n)))); e.dataTransfer.effectAllowed = 'copy'; } }, h('i'), h('span', {}, c.name)))); };
  const make = h('button', { class: 'btn small', disabled: !app.picked.size, style: 'margin:8px', onclick: () => { const l = cols.map((k) => k.name).filter((n) => app.picked.has(n)), v = app.canvas, s = v.selected(); app.picked.clear(); if (s.length === 1) v.addIndicators(s[0].name, l); else v.addConstruct((v.board.clientWidth / 2 - v.view.x) / v.view.k, (v.board.clientHeight / 2 - v.view.y) / v.view.k, l); side(); } }, app.canvas.selected().length === 1 ? 'Add to selected construct' : 'Create construct'); fill();
  return [h('div', { class: 'side-head' }, 'Indicators ', h('span', { class: 'muted', style: 'font-weight:400' }, `${used.size} of ${cols.length} used`)), h('div', { style: 'padding:8px 8px 0' }, h('input', { type: 'search', placeholder: 'Search', 'aria-label': 'Search indicators', value: app.filter || '', style: 'width:100%', oninput: (e) => { app.filter = e.target.value; fill(); } })), list, make];
}
function side() {
  const top = $('#side .scroll')?.scrollTop || 0;
  $('#side').replaceChildren(...{ project: () => [h('div', { class: 'side-head' }, 'Workspace'), tree()], data: () => [h('div', { class: 'side-head' }, 'Data file'), h('div', { class: 'tree scroll' }, [['ind', 'Indicators'], ['raw', 'Raw data']].map(([k, t]) => h('button', { 'aria-current': String(app.dstate.tab === k), onclick: () => { app.dstate.tab = k; render(); } }, icon('data'), h('span', {}, t))))], model: indicators,
    report: () => [h('div', { class: 'side-head' }, 'Report'), reportNav(app.report, app.rstate, () => render(true))], compare: () => [h('div', { class: 'side-head' }, 'Report comparison'), reportNav(app.report, app.rstate, () => render(true))] }[app.view]());
  const l = $('#side .scroll'); if (l) l.scrollTop = top;
}
function render(keep) {
  closeMenu(); document.title = `${{ project: 'Projects', data: app.data?.name, model: app.model?.name, report: app.report?.name, compare: 'Compare reports' }[app.view]} - PLS Studio`; toolbar(); side(); const d = $('#detail'); if (!keep) d.scrollTop = 0;
  const twin = (r) => { const q = app.report.sections[app.rstate.current], i = app.rstate.current === -1 ? -1 : r.sections.findIndex((x) => x.name === q.name && x.group === q.group); return h('div', {}, i === -1 && app.rstate.current !== -1 ? h('p', { class: 'note', style: 'margin:20px' }, `"${q.name}" is not part of ${r.name}.`) : reportBody(r, { ...app.rstate, current: i, show: null }, () => render(true))); };
  d.replaceChildren({ project: welcome, data: () => dataBody(app.data, app.dstate, { rename: guard(async (n) => { const v = await ask('Rename indicator', 'Name', n); if (!v || v === n) return; if (app.data.columns.some((c) => c.name === v)) throw new Error('This name is already used.'); await applyNames({ [n]: v }); }) }), model: () => app.canvas.el, report: () => reportBody(app.report, app.rstate, () => render(true)), compare: () => { const box = h('div', { class: 'compare' }, twin(app.report), twin(app.other)); return box; } }[app.view]());
  $('#status-text').textContent = project() ? `Project: ${project().name}` : 'Ready';
}
function theme() { const t = settings.theme || 'light'; document.documentElement.dataset.theme = t === 'system' ? (matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light') : t; }

// ---- Global input ----
Object.keys(MENUS).forEach((n) => $('#menubar').append(h('button', { 'aria-haspopup': 'menu', 'aria-expanded': 'false', onclick: (e) => { const b = e.currentTarget, open = b.getAttribute('aria-expanded') === 'true'; closeMenu(); if (open) return; const r = b.getBoundingClientRect(); menu(r.left, r.bottom, MENUS[n]()); b.setAttribute('aria-expanded', true); } }, n)));
addEventListener('keydown', (e) => {
  if (document.querySelector('dialog[open]')) return; const k = e.key.toLowerCase(), typing = e.target.matches?.('input, select, textarea');
  if (e.ctrlKey && k === 's') { e.preventDefault(); return guard(save)(); } if (typing || !inModel()) return; const c = app.canvas;
  if (e.ctrlKey && k === 'z') { e.preventDefault(); c.undo(); } else if (e.ctrlKey && k === 'y') { e.preventDefault(); c.redo(); } else if (e.ctrlKey && k === 'a') { e.preventDefault(); selectAll(); }
  else if (k === 'delete' || k === 'backspace') c.remove(); else if (k === 'f2' && c.selected().length === 1) guard(() => c.rename(c.selected()[0].name))(); else if (!e.ctrlKey && !e.altKey && { v: 1, c: 1, l: 1 }[k]) c.setMode({ v: 'select', c: 'connect', l: 'lv' }[k]); else if (k === 'escape') { c.sel.clear(); c.setMode('select'); }
});
addEventListener('dragover', (e) => { if (e.dataTransfer?.types.includes('Files')) e.preventDefault(); });
addEventListener('drop', (e) => { const f = e.dataTransfer?.files[0]; if (f) { e.preventDefault(); guard(importData)(f); } });
addEventListener('beforeunload', (e) => { if (app.dirty) { guard(flush)(); e.preventDefault(); } });
const split = $('#split'), width = (w) => { w = Math.min(600, Math.max(180, w)); $('#work').style.setProperty('--side', `${w}px`); settings.side = w; };
split.addEventListener('pointerdown', (e) => { split.setPointerCapture(e.pointerId); const m = (q) => width(q.clientX); split.addEventListener('pointermove', m); split.addEventListener('pointerup', () => split.removeEventListener('pointermove', m), { once: true }); });
split.addEventListener('keydown', (e) => { const d = { ArrowLeft: -20, ArrowRight: 20 }[e.key]; if (d) width($('#side').offsetWidth + d); });

theme(); if (settings.side) width(settings.side);
guard(async () => { app.info = await api('info'); await refresh(); await go('project'); })();
window.plsStudio = app;
