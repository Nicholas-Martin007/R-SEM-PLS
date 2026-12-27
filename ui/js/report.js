// Report viewer: navigation on the left, tables and charts on the right, export to Excel and HTML.
import { h, columnFormat, toast, guard, icon } from './util.js';
import { drawChart } from './charts.js';
import { Canvas } from './canvas.js';

// Colour thresholds follow the published guideline table (Hair et al.).
const RULE = {
  loading: (v) => (v >= .7 ? 'good' : 'bad'), rel: (v) => (v >= .7 ? 'good' : 'bad'), ave: (v) => (v >= .5 ? 'good' : 'bad'), f2: (v) => (v >= .15 ? 'good' : v >= .02 ? '' : 'bad'),
  htmt: (v) => (v <= .85 ? 'good' : v <= .9 ? '' : 'bad'), vif: (v) => (v <= 3 ? 'good' : v <= 5 ? '' : 'bad'), p: (v) => (v <= .05 ? 'good' : 'bad'), pinv: (v) => (v >= .05 ? 'good' : 'bad'), q2: (v) => (v >= 0 ? 'good' : 'bad'),
};
const TEXT = { loading: 'Green: at least 0.70', rel: 'Reliability green: at least 0.70', ave: 'AVE green: at least 0.50', f2: 'Green: at least 0.15, red: below 0.02', htmt: 'Green: up to 0.85, red: above 0.90', vif: 'VIF green: up to 3, red: above 5', p: 'p values green: up to 0.05', pinv: 'Green: at least 0.05', q2: 'Green: 0 or higher', vsLM_RMSE: 'PLS-SEM errors green: lower than the linear model benchmark' };

function judge(b, col, row) {
  const r = b.rule && (typeof b.rule === 'string' ? b.rule : b.rule[b.columns[col]]), v = b.cells[col][row];
  if (!r || typeof v !== 'number') return '';
  if (r.startsWith('vs')) { const w = b.cells[b.columns.indexOf(r.slice(2))]?.[row]; return typeof w === 'number' ? (v < w ? 'good' : 'bad') : ''; }
  return RULE[r]?.(v) || '';
}
const LIMIT = 300;
export function drawTable(b) {
  const F = b.cells.map(columnFormat), body = h('tbody'), fill = (n) => body.replaceChildren(...b.rows.slice(0, n).map((r, i) => h('tr', {}, h('th', { scope: 'row', title: r }, r), b.columns.map((_, j) => { const v = b.cells[j][i], c = judge(b, j, i); return h('td', { class: c || (typeof v === 'string' ? 'txt' : null) }, F[j](v)); }))));
  fill(LIMIT);
  const rules = [...new Set((typeof b.rule === 'string' ? [b.rule] : Object.values(b.rule || {})).map((r) => TEXT[r]).filter(Boolean))];
  const copy = () => { navigator.clipboard.writeText([['', ...b.columns], ...b.rows.map((r, i) => [r, ...b.cells.map((c, j) => F[j](c[i]))])].map((r) => r.join('\t')).join('\n')).then(() => toast('Table copied. Paste it into Excel or Word.')); };
  const q = (t) => JSON.stringify(String(t)), copyR = () => { const text = `${(b.name || 'results').toLowerCase().replace(/[^a-z0-9]+/g, '_').replace(/^_|_$|^(?=\d)/g, '') || 'results'} <- data.frame(check.names = FALSE,\n  row.names = make.unique(c(${b.rows.map(q).join(', ')})),\n${b.columns.map((c, j) => `  ${q(c)} = c(${b.cells[j].map((v) => (v === null || v === undefined ? 'NA' : typeof v === 'number' ? v : q(v))).join(', ')})`).join(',\n')})\n`; return navigator.clipboard.writeText(text).then(() => toast('R code copied. Paste it into R or RStudio.')); };
  const more = b.rows.length > LIMIT && h('button', { class: 'btn small', onclick: (e) => { fill(b.rows.length); e.target.remove(); } }, `Show all ${b.rows.length} rows`);
  return h('div', {}, h('div', { class: 'row', style: 'margin-bottom:8px' }, h('button', { class: 'btn small', onclick: guard(copy) }, 'Copy to Excel'), h('button', { class: 'btn small', onclick: guard(copyR) }, 'Copy to R'), more, h('span', { class: 'muted' }, rules.join('. '))),
    h('div', { class: 'tablewrap', tabindex: 0, role: 'region', 'aria-label': b.name || 'Table' }, h('table', {}, h('thead', {}, h('tr', {}, h('th', { scope: 'col' }, b.corner || ''), b.columns.map((c) => h('th', { scope: 'col' }, c)))), body)));
}

// state = { current: section index or -1, tab } is shared so that two reports can be compared in step.
export function reportNav(report, state, onpick) {
  const groups = [...new Set(report.sections.map((q) => q.group))], pick = (i, tab) => () => { state.current = i; state.tab = tab; onpick(); };
  const item = (label, i) => h('button', { 'aria-current': String(state.current === i), onclick: pick(i, 0) }, h('span', { class: i === -1 ? 'leaf' : 'fold' }), h('span', {}, label));
  // The open section lists its tables and charts below it.
  const subs = (q, i) => { const l = q.blocks.filter((b) => b.kind !== 'note'); return state.current === i && l.length > 1 && l.map((b, k) => h('button', { class: 'sub', 'aria-current': String((state.tab || 0) === k), onclick: pick(i, k) }, icon(b.kind === 'table' ? 'data' : 'report'), h('span', {}, b.name || 'Results'))); };
  return h('div', { class: 'tree scroll' }, report.canvas && [h('div', { class: 'group' }, 'Graphical'), item('Graphical output', -1)], groups.map((g) => [h('div', { class: 'group' }, g), report.sections.map((q, i) => q.group === g && [item(q.name, i), subs(q, i)])]));
}

export function reportBody(report, state, redraw) {
  if (state.current === -1 && report.canvas) {
    const c = new Canvas(structuredClone(report.model), { readonly: true, results: report.canvas, info: report.info || {} });
    c.setResults(report.canvas); if (state.show) c.show = state.show; state.show = c.show; c.renderBar(); c.render(); state.canvas = c; return c.el;
  }
  const q = report.sections[Math.max(0, Math.min(state.current, report.sections.length - 1))], tabs = q.blocks.filter((b) => b.kind !== 'note'), notes = q.blocks.filter((b) => b.kind === 'note'); state.tab = Math.min(state.tab || 0, Math.max(0, tabs.length - 1));
  const b = tabs[state.tab];
  return h('div', { class: 'report' }, h('header', {}, h('h1', {}, q.name), h('span', { class: 'muted' }, report.name)),
    tabs.length > 1 && h('div', { class: 'tabs', role: 'tablist' }, tabs.map((t, i) => h('button', { role: 'tab', 'aria-selected': String(i === state.tab), onclick: () => { state.tab = i; redraw(); } }, t.name || 'Results'))),
    b && (b.kind === 'table' ? drawTable(b) : drawChart(b)), notes.map((n) => h('p', { class: 'note', style: 'margin-top:14px' }, n.text)));
}

export function toSheets(report) {
  const B = (v) => ({ v, b: true });
  return [{ name: 'Overview', rows: [[B('PLS Studio report')], ['Report', report.name], ['Calculation', report.calcName], ['Created', report.created || new Date().toISOString()], [], [B('Group'), B('Result')], ...report.sections.map((q) => [q.group, q.name])] },
    ...report.sections.map((q) => ({ name: q.name, rows: [[B(q.name)], [], ...q.blocks.flatMap((b) => b.kind === 'note' ? [[b.text], []] : b.kind === 'table' ? [[B(b.name || '')], [B(b.corner || ''), ...b.columns.map(B)], ...b.rows.map((r, i) => [r, ...b.cells.map((c) => c[i])]), []] : [])] }))];
}

const esc = (t) => String(t ?? '').replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[c]);
export function toHtml(report) {
  const table = (b) => { const F = b.cells.map(columnFormat); return `<h3>${esc(b.name)}</h3><table><thead><tr><th>${esc(b.corner)}</th>${b.columns.map((c) => `<th>${esc(c)}</th>`).join('')}</tr></thead><tbody>${b.rows.slice(0, 2000).map((r, i) => `<tr><th>${esc(r)}</th>${b.columns.map((_, j) => `<td class="${judge(b, j, i)}">${esc(F[j](b.cells[j][i]))}</td>`).join('')}</tr>`).join('')}</tbody></table>`; };
  let pic = ''; if (report.canvas) { const c = new Canvas(structuredClone(report.model), { readonly: true, results: report.canvas }); c.setResults(report.canvas); pic = `<h2>Graphical output</h2>${c.svgText()}`; }
  return `<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>${esc(report.name)}</title><style>body{font:14px/1.5 "Segoe UI",sans-serif;margin:32px;color:#191f28}table{border-collapse:collapse;margin:6px 0 22px;font-variant-numeric:tabular-nums}th,td{border:1px solid #c9d0d9;padding:4px 10px;text-align:right}tbody th{text-align:left;font-weight:500}thead th{background:#57606a;color:#fff}.good{color:#0b6b2b;font-weight:600}.bad{color:#b3261e;font-weight:600}svg{max-width:100%;height:auto}h2{margin-top:34px;border-bottom:2px solid #0a69db}</style></head><body><h1>${esc(report.name)}</h1><p>${esc(report.calcName)}</p>${pic}${report.sections.map((q) => `<h2>${esc(q.group)}: ${esc(q.name)}</h2>${q.blocks.map((b) => (b.kind === 'table' ? table(b) : b.kind === 'note' ? `<p>${esc(b.text)}</p>` : '')).join('')}`).join('')}</body></html>`;
}
