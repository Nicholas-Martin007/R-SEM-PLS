// Data view: indicator statistics, raw data, short codes and derived indicators.
import { h, api, dialog, columnFormat, toast, guard, settings } from './util.js';
import { drawChart } from './charts.js';

// Measurement scale of a column. The user can set it; otherwise it follows from the values.
export const SCALES = { MET: 'Metric', ORD: 'Ordinal', CAT: 'Categorical', '0|1': 'Binary' };
const scales = new WeakMap();
export function scaleOf(c, values) {
  if (c.kind === 'text') return 'TXT'; if (c.scale) return c.scale; if (scales.has(c)) return scales.get(c);
  const seen = new Set(); for (const v of values) { if (v !== null) seen.add(v); if (seen.size > 2) break; }
  const s = seen.size === 2 ? '0|1' : c.kind === 'category' ? 'CAT' : 'MET'; scales.set(c, s); return s;
}
const scalePick = (c, values, onchange) => h('select', { 'aria-label': `Scale of ${c.name}`, onclick: (e) => e.stopPropagation(), onchange }, Object.entries(SCALES).map(([v, t]) => h('option', { value: v, selected: scaleOf(c, values) === v }, t)));

export function describe(v) {
  const x = v.filter((q) => typeof q === 'number'), n = x.length; if (!n) return { n };
  const mean = x.reduce((a, b) => a + b, 0) / n, m = (p) => x.reduce((a, b) => a + (b - mean) ** p, 0), sd = Math.sqrt(m(2) / (n - 1)), o = [...x].sort((a, b) => a - b), mid = n % 2 ? o[(n - 1) / 2] : (o[n / 2 - 1] + o[n / 2]) / 2;
  return { n, mean, median: mid, min: o[0], max: o[n - 1], sd, kurt: n > 3 && sd ? n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * m(4) / sd ** 4 - 3 * (n - 1) ** 2 / ((n - 2) * (n - 3)) : null, skew: n > 2 && sd ? n / ((n - 1) * (n - 2)) * m(3) / sd ** 3 : null };
}

export function importDialog(file) {
  const gap = h('input', { type: 'text', id: 'miss', value: settings.missing || '', placeholder: 'For example -99' }), name = h('input', { type: 'text', id: 'dn', value: file.name.replace(/\.\w+$/, '').slice(0, 80), style: 'width:100%' });
  const sheet = h('select', { id: 'sheet', onchange: () => load() }), sheetRow = h('div', { class: 'form full', hidden: true, style: 'display:contents' }), box = h('div', { style: 'margin-top:14px' }); let table, use = [];
  const load = guard(async () => {
    box.replaceChildren(h('p', {}, 'Reading file…')); settings.missing = gap.value.trim(); table = null;
    try { table = await api(`import?${new URLSearchParams({ name: file.name, missing: gap.value.trim(), sheet: sheet.value })}`, null, file); } catch (e) { box.replaceChildren(h('p', { class: 'warn' }, e.message)); return; }
    if (table.sheets?.length > 1 && !sheet.options.length) { sheet.append(...table.sheets.map((q) => h('option', {}, q))); sheetRow.replaceChildren(h('label', { for: 'sheet' }, 'Worksheet'), sheet); sheetRow.hidden = false; }
    const text = table.columns.filter((c) => c.kind === 'text').length, cat = table.columns.filter((c) => c.kind === 'category').length, miss = table.columns.reduce((a, c) => a + c.missing, 0), total = table.n * table.columns.length;
    const ends = (j) => { let lo = Infinity, hi = -Infinity; for (const v of table.values[j]) if (typeof v === 'number') { lo = Math.min(lo, v); hi = Math.max(hi, v); } return lo === Infinity ? ['', ''] : [+lo.toFixed(3), +hi.toFixed(3)]; };
    use = table.columns.map(() => true); const all = h('input', { type: 'checkbox', checked: true, 'aria-label': 'Import all columns', onchange: (e) => { use.fill(e.target.checked); box.querySelectorAll('tbody input').forEach((q) => { q.checked = e.target.checked; }); } });
    box.replaceChildren(h('p', {}, `${table.n} observations, ${table.columns.length} columns, ${miss} missing values (${(100 * miss / total).toFixed(1)}%). Choose which columns to import and how they are measured.`), (cat || text) ? h('p', { class: 'muted' }, `${cat} text column(s) were coded as numbers so they can define groups. ${text} free-text column(s) are kept but cannot be used in models.`) : '',
      h('div', { class: 'tablewrap', style: 'max-height:300px;width:100%' }, h('table', { style: 'width:100%' }, h('thead', {}, h('tr', {}, h('th', {}, all, ' Name'), ['Missing', 'Scale', 'Min', 'Max'].map((t) => h('th', {}, t)))), h('tbody', {}, table.columns.map((c, j) => { const [lo, hi] = ends(j), id = `imp${j}`; return h('tr', {}, h('th', { title: c.name }, h('input', { type: 'checkbox', id, checked: true, onchange: (e) => { use[j] = e.target.checked; } }), ' ', h('label', { for: id }, c.name)), h('td', {}, c.missing), h('td', { class: 'txt' }, c.kind === 'text' ? 'Text' : scalePick(c, table.values[j], (e) => { c.scale = e.target.value; })), h('td', {}, lo), h('td', {}, hi)); })))));
  });
  gap.addEventListener('change', load); load();
  return dialog('Import data file', h('div', { style: 'width:760px;max-width:100%' }, h('div', { class: 'form' }, h('label', { for: 'dn' }, 'Name'), name, sheetRow), box, h('div', { class: 'missing' }, h('strong', {}, 'Missing value treatment'), h('p', { style: 'margin:2px 0 8px' }, 'Empty cells and NA are treated as missing. If your file marks missing answers with a number such as -99, enter it here.'), h('div', { class: 'row' }, h('label', { for: 'miss' }, 'Marker'), gap, h('button', { type: 'button', class: 'btn small', onclick: () => load() }, 'Apply marker')))),
    [{ label: 'Cancel', value: null }, { label: 'Import', primary: true, action: () => { if (!table) throw new Error('The file could not be read yet.'); if (gap.value.trim() !== (settings.missing || '')) { load(); throw new Error('The missing value marker changed. Please check the columns again.'); } const k = table.columns.map((_, j) => j).filter((j) => use[j]); if (!k.length) throw new Error('Select at least one column.'); return { ...table, columns: k.map((j) => table.columns[j]), values: k.map((j) => table.values[j]), name: name.value }; } }], 'Choose a name, the columns to import and their scale.');
}

// Long questionnaire texts such as "1. Saya …" become codes such as HER1. Numbering that restarts begins a new group.
export function numberedGroups(columns) {
  const out = []; let last = Infinity;
  columns.forEach((c, j) => { const m = /^\s*[A-Z]*\s*(\d+)\s*[.)]/i.exec(c.name); if (!m) { last = Infinity; return; } const k = +m[1]; if (k <= last || !out.length) out.push([]); out.at(-1).push(j); last = k; });
  return out.filter((g) => g.length > 1);
}
export async function shortCodes(data) {
  const groups = numberedGroups(data.columns); if (!groups.length) { toast('No numbered questions such as "1. …" were found. Rename single indicators in the table.'); return null; }
  const inputs = groups.map((g, i) => h('input', { type: 'text', id: `g${i}`, placeholder: 'For example FOMO', maxlength: 20 }));
  return dialog('Short codes for questionnaire items', h('div', {}, h('p', {}, 'Each block of numbered questions gets a short code. The full question stays visible as a tooltip. Models in this project are updated.'), h('div', { class: 'form' }, groups.map((g, i) => [h('label', { for: `g${i}` }, `${g.length} questions`), h('div', {}, inputs[i], h('small', {}, data.columns[g[0]].name.slice(0, 90)))]))),
    [{ label: 'Cancel', value: null }, { label: 'Apply', primary: true, action: () => { const map = {}, used = new Set(data.columns.map((c) => c.name)); inputs.forEach((q, i) => { const p = q.value.trim(); if (p) groups[i].forEach((j, k) => { const n = `${p}${k + 1}`; if (used.has(n)) throw new Error(`The name ${n} is already used.`); used.add(n); map[data.columns[j].name] = n; }); }); if (!Object.keys(map).length) throw new Error('Enter at least one code.'); return map; } }]);
}

// Questionnaire texts are too long for a model box, so they get a code made from the construct name: Herding gives HER1, HER2, …
export const isLong = (n) => n.length > 13 || /\s/.test(n.trim()) || /^\s*\d+\s*[.)]/.test(n);
export function codePrefix(name) {
  const w = name.replace(/[^\p{L}\p{N}\s_-]/gu, '').split(/[\s_-]+/).filter((q) => q && !/^(and|of|the|dan|di|yang|to|terhadap)$/i.test(q)); if (!w.length) return 'X';
  return (w.length > 1 ? w.map((q) => q[0]).join('') : w[0].length <= 4 ? w[0] : w[0].slice(0, 3)).toUpperCase();
}
// Old name to new name for the long indicators of one construct. The number of the question is kept when it is unique in the block.
export function codeMap(indicators, prefix) {
  const no = indicators.map((n) => /^\s*[A-Z]*\s*(\d+)\s*[.)]/i.exec(n)?.[1]), own = no.every(Boolean) && new Set(no).size === no.length;
  return Object.fromEntries(indicators.map((n, k) => [n, `${prefix}${/\d$/.test(prefix) ? '_' : ''}${own ? +no[k] : k + 1}`]).filter(([n]) => isLong(n)));
}

const DERIVE = { mean: 'Mean of the selected columns', sum: 'Sum of the selected columns', reverse: 'Reverse coding (min + max − x)', z: 'Standardize', center: 'Mean center', log: 'Natural logarithm', square: 'Square', dummy: 'Dummy variables (one per value)' };
export async function derive(data) {
  const cols = data.columns.map((c, j) => [c, j]).filter(([c]) => c.kind !== 'text'), op = h('select', { id: 'op' }, Object.entries(DERIVE).map(([v, t]) => h('option', { value: v }, t))), list = h('div', { class: 'checks full' }, cols.map(([c, j]) => h('label', {}, h('input', { type: 'checkbox', value: j }), ` ${c.name}`))), lo = h('input', { type: 'number', id: 'lo', step: 'any' }), hi = h('input', { type: 'number', id: 'hi', step: 'any' }), nm = h('input', { type: 'text', id: 'nn' });
  return dialog('Derive indicators', h('div', { class: 'form' }, h('label', { for: 'op' }, 'Calculation'), op, h('label', { for: 'nn' }, 'Name (mean and sum)'), nm, h('label', { for: 'lo' }, 'Scale minimum (reverse coding)'), lo, h('label', { for: 'hi' }, 'Scale maximum (reverse coding)'), hi, h('strong', { class: 'full' }, 'Columns'), list), [{ label: 'Cancel', value: null }, { label: 'Create', primary: true, action: () => {
    const js = [...list.querySelectorAll('input:checked')].map((i) => +i.value), k = op.value, out = []; if (!js.length) throw new Error('Select at least one column.');
    const add = (name, v) => { let n = name, q = 2; while (data.columns.some((c) => c.name === n) || out.some((o) => o.name === n)) n = `${name} (${q++})`; out.push({ name: n, v }); }, map = (j, f) => data.values[j].map((x) => (x === null ? null : f(x)));
    if (k === 'mean' || k === 'sum') add(nm.value.trim() || `${k}_${data.columns[js[0]].name}`, Array.from({ length: data.n }, (_, i) => { const r = js.map((j) => data.values[j][i]).filter((x) => x !== null); return r.length < js.length ? null : r.reduce((a, b) => a + b, 0) / (k === 'mean' ? r.length : 1); }));
    else for (const j of js) { const c = data.columns[j], d = describe(data.values[j]);
      if (k === 'reverse') { const a = lo.value === '' ? d.min : +lo.value, b = hi.value === '' ? d.max : +hi.value; if (d.min < a || d.max > b) throw new Error(`${c.name} has values outside the scale you entered.`); add(`${c.name}_r`, map(j, (x) => a + b - x)); }
      if (k === 'z') add(`${c.name}_z`, map(j, (x) => (x - d.mean) / d.sd)); if (k === 'center') add(`${c.name}_c`, map(j, (x) => x - d.mean)); if (k === 'square') add(`${c.name}_sq`, map(j, (x) => x * x));
      if (k === 'log') { if (d.min <= 0) throw new Error(`${c.name} has values of zero or below, which have no logarithm.`); add(`${c.name}_ln`, map(j, Math.log)); }
      if (k === 'dummy') { const set = [...new Set(data.values[j].filter((x) => x !== null))]; if (set.length > 30) throw new Error(`${c.name} has too many distinct values.`); set.sort((a, b) => a - b).forEach((v) => add(`${c.name}_${c.labels?.[v] ?? v}`, map(j, (x) => +(x === v)))); } }
    return out; } }]);
}

export function dataBody(data, state, { rename, rescale }) {
  if (state.tab === 'raw') {
    const size = 200, pages = Math.ceil(data.n / size); state.page = Math.min(state.page || 0, pages - 1); const from = state.page * size, box = h('div', { class: 'report' });
    const draw = () => box.replaceChildren(...dataBody(data, state, { rename, rescale }).childNodes), nav = (d) => () => { state.page += d; draw(); };
    box.append(h('div', { class: 'row', style: 'margin-bottom:10px' }, h('h1', {}, 'Raw data'), h('button', { class: 'btn small', disabled: !state.page, onclick: nav(-1) }, 'Previous'), h('span', {}, `Rows ${from + 1} to ${Math.min(data.n, from + size)} of ${data.n}`), h('button', { class: 'btn small', disabled: state.page >= pages - 1, onclick: nav(1) }, 'Next')),
      h('div', { class: 'tablewrap' }, h('table', {}, h('thead', {}, h('tr', {}, h('th', {}, 'Case'), data.columns.map((c) => h('th', { title: c.label || c.name }, c.name)))), h('tbody', {}, Array.from({ length: Math.min(size, data.n - from) }, (_, i) => h('tr', {}, h('th', {}, from + i + 1), data.values.map((v, j) => { const q = v[from + i], c = data.columns[j]; return h('td', { class: typeof q === 'string' ? 'txt' : null, title: c.labels?.[q] }, q === null ? '' : typeof q === 'number' ? +q.toFixed(4) : q.slice(0, 60)); }))))))); return box;
  }
  const stats = data.columns.map((c, j) => (c.kind === 'text' ? {} : describe(data.values[j]))), F = Object.fromEntries(['mean', 'median', 'min', 'max', 'sd', 'kurt', 'skew'].map((k) => [k, columnFormat(stats.flatMap((d) => (k === 'min' || k === 'max' ? [d.min, d.max] : [d[k]])))]));
  const chart = h('div', { style: 'margin-top:16px' }), labels = data.columns.some((c) => c.label && c.label !== c.name);
  const show = (c, j, tr) => { tr.parentNode.querySelectorAll('.sel').forEach((q) => q.classList.remove('sel')); tr.classList.add('sel'); const v = data.values[j].filter((q) => q !== null), set = [...new Set(v)].sort((a, b) => a - b); if (c.kind === 'text') return chart.replaceChildren();
    if (set.length <= 30) { const n = set.map((q) => v.filter((x) => x === q).length); return chart.replaceChildren(h('h2', { style: 'margin-bottom:8px' }, `Frequencies: ${c.name}`), drawChart({ type: 'bar', name: c.name, labels: set.map((q) => c.labels?.[q] ?? String(q)), values: n })); }
    const lo = set[0], w = (set.at(-1) - lo) / 25 || 1, n = Array(25).fill(0); v.forEach((q) => { n[Math.min(24, Math.floor((q - lo) / w))]++; }); chart.replaceChildren(h('h2', { style: 'margin-bottom:8px' }, `Distribution: ${c.name}`), drawChart({ type: 'hist', items: [{ name: c.name, mids: n.map((_, i) => lo + (i + .5) * w), counts: n }] })); };
  return h('div', { class: 'report' }, h('header', {}, h('h1', {}, data.name), h('span', { class: 'muted' }, `${data.n} observations, ${data.columns.length} columns. Select a row to see its distribution.`)),
    h('div', { class: 'tablewrap', style: 'max-height:calc(100vh - 330px)' }, h('table', {}, h('thead', {}, h('tr', {}, ['Name', '', 'Scale', 'Missings', 'Mean', 'Median', 'Min', 'Max', 'Standard deviation', 'Excess kurtosis', 'Skewness', ...(labels ? ['Full text'] : [])].map((t) => h('th', { scope: 'col' }, t || h('span', { class: 'muted' }, 'Rename'))))), h('tbody', {}, data.columns.map((c, j) => { const d = stats[j]; const tr = h('tr', { onclick: () => show(c, j, tr) }, h('th', { scope: 'row', title: c.label || c.name, tabindex: 0, onkeydown: (e) => { if (e.key === 'Enter') show(c, j, tr); } }, c.name), h('td', {}, h('button', { class: 'btn small', 'aria-label': `Rename ${c.name}`, onclick: (e) => { e.stopPropagation(); rename(c.name); } }, '✎')), h('td', { class: 'txt' }, c.kind === 'text' ? 'Text' : scalePick(c, data.values[j], (e) => rescale(c, e.target.value))), h('td', {}, c.missing), Object.keys(F).map((k) => h('td', {}, d[k] === undefined || d[k] === null ? '' : F[k](d[k]))), labels && h('td', { class: 'txt', style: 'white-space:normal;min-width:360px' }, c.label && c.label !== c.name ? c.label : '')); return tr; })))), chart);
}
