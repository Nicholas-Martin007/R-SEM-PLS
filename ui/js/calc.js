// The list of calculations, their settings and the run dialog.
import { h, api, dialog, settings, toast } from './util.js';

const F = {
  scheme: { label: 'Weighting scheme', type: 'select', value: 'path', options: { path: 'Path (recommended)', factor: 'Factor', centroid: 'Centroid', pca: 'PCA', sum: 'Sum scores' } },
  maxit: { label: 'Maximum iterations', type: 'number', value: 3000, min: 10, max: 100000 },
  stop: { label: 'Stop criterion (10^-x)', type: 'number', value: 7, min: 3, max: 12 },
  missing: { label: 'Missing values', type: 'select', value: 'mean', options: { mean: 'Mean replacement', casewise: 'Casewise deletion' } },
  weight: { label: 'Weighting vector (WPLS)', type: 'column', value: '', none: 'None' },
  subsamples: { label: 'Subsamples', type: 'number', value: 10000, min: 100, max: 100000, help: '1,000 for a first look, 10,000 for final results.' },
  complete: { label: 'Amount of results', type: 'select', value: true, options: { true: 'Complete (slower)', false: 'Most important (faster)' }, bool: true },
  ci: { label: 'Confidence interval method', type: 'select', value: 'percentile', options: { percentile: 'Percentile bootstrap', studentized: 'Student-t (bootstrap standard error)', bca: 'Bias-corrected and accelerated (BCa)' } },
  tails: { label: 'Test type', type: 'select', value: 'two', options: { two: 'Two tailed', one: 'One tailed' } },
  alpha: { label: 'Significance level', type: 'number', value: .05, min: .001, max: .5, step: .001 },
  seed: { label: 'Random seed', type: 'number', value: 12345, min: 1, max: 1e9, help: 'The same seed always gives the same result.' },
  parallel: { label: 'Do parallel processing', type: 'check', value: true },
  folds: { label: 'Number of folds', type: 'number', value: 10, min: 2, max: 1000 },
  reps: { label: 'Number of repetitions', type: 'number', value: 10, min: 1, max: 100 },
  technique: { label: 'Antecedents used', type: 'select', value: 'EA', options: { EA: 'Earliest antecedents', DA: 'Direct antecedents' } },
  permutations: { label: 'Permutations', type: 'number', value: 1000, min: 100, max: 50000 },
  target: { label: 'Target construct', type: 'endo' },
  scope: { label: 'Constructs included', type: 'select', value: 'all', options: { all: 'All predecessors', direct: 'Direct predecessors' } },
  scaleMin: { label: 'Scale minimum', type: 'number', value: '', optional: true, help: 'For example 1. Empty: smallest value in the data.' },
  scaleMax: { label: 'Scale maximum', type: 'number', value: '', optional: true, help: 'For example 5. Empty: largest value in the data.' },
  distance: { label: 'Omission distance', type: 'number', value: 7, min: 5, max: 12 },
  segments: { label: 'Number of segments', type: 'number', value: 2, min: 2, max: 8 },
  upto: { label: 'Compare up to (segments)', type: 'number', value: 4, min: 2, max: 8 },
  starts: { label: 'Repetitions (random starts)', type: 'number', value: 10, min: 1, max: 100 },
  posStarts: { label: 'Random starts', type: 'number', value: 3, min: 1, max: 20 },
  posIter: { label: 'Maximum iterations', type: 'number', value: 200, min: 10, max: 5000 },
  fimixStart: { label: 'Start from FIMIX-PLS', type: 'check', value: true },
  groups: { type: 'groups' },
  center: { label: 'Center interaction variables', type: 'select', value: 'none', options: { none: 'No', mean: 'Mean center' } },
  estimator: { label: 'Estimator', type: 'select', value: 'ML', options: { ML: 'Maximum likelihood (ML)', MLR: 'Robust ML (MLR)', MLM: 'Satorra-Bentler (MLM)' } },
  cfa: { label: 'Model', type: 'select', value: false, options: { false: 'Structural model (SEM)', true: 'Confirmatory factor analysis (CFA)' }, bool: true },
  dependent: { label: 'Dependent variable', type: 'endo' },
  power: { label: 'Target power', type: 'number', value: .8, min: .5, max: .99, step: .01 },
  block: { label: 'Indicators', type: 'block' },
};
const PLS = ['scheme', 'maxit', 'stop', 'missing'], BOOT = ['subsamples', 'ci', 'tails', 'alpha', 'seed', 'parallel'];
const C = (key, group, name, text, fields, extra = {}) => ({ key, calc: extra.calc || key, group, name, text, fields, ...extra });
const STD = 'Standard algorithms', CON = 'Consistent algorithms', OTH = 'More methods';

export const CALCS = {
  pls: [
    C('pls', STD, 'PLS-SEM algorithm', 'Estimates the path model and reports loadings, reliability, validity, R-square and fit.', [...PLS, 'weight']),
    C('bootstrap', STD, 'Bootstrapping', 'Tests the significance of paths, indirect effects, loadings, weights and quality criteria.', [...BOOT.slice(0, 1), 'complete', ...BOOT.slice(1), ...PLS, 'weight']),
    C('blindfolding', STD, 'Blindfolding', 'Stone-Geisser Q². Legacy procedure: PLSpredict is preferred today.', ['distance', 'missing']),
    C('cta', STD, 'Confirmatory tetrad analysis (CTA-PLS)', 'Tests whether a construct with four or more indicators should be reflective or formative.', ['subsamples', 'alpha', 'seed', 'parallel', 'missing']),
    C('ipma', STD, 'Importance-performance map (IPMA)', 'Compares the importance and the performance of the predecessors of a target construct.', ['target', 'scope', 'scaleMin', 'scaleMax', 'missing']),
    C('predict', STD, 'PLSpredict / CVPAT', 'Out-of-sample predictive power with k-fold cross-validation.', ['folds', 'reps', 'technique', 'seed', 'missing']),
    C('fimix', STD, 'Finite mixture segmentation (FIMIX-PLS)', 'Uncovers unobserved segments in the structural model.', ['segments', 'upto', 'starts', 'seed', 'missing']),
    C('pos', STD, 'Prediction-oriented segmentation (PLS-POS)', 'Assigns cases to segments that maximize the explained variance.', ['segments', 'fimixStart', 'posStarts', 'posIter', 'seed', 'missing']),
    C('mga', STD, 'Bootstrap multigroup analysis', 'Compares two groups with PLS-MGA, parametric and Welch-Satterthwaite tests.', ['groups', 'subsamples', 'tails', 'alpha', 'seed', 'parallel', 'missing']),
    C('permutation', STD, 'Permutation multigroup analysis and MICOM', 'Permutation test of group differences plus measurement invariance.', ['groups', 'permutations', 'tails', 'alpha', 'seed', 'parallel', 'missing']),
    C('plsc', CON, 'Consistent PLS-SEM algorithm', 'Corrects reflective constructs for measurement error (PLSc).', PLS, { calc: 'pls', fixed: { consistent: true } }),
    C('bootstrapc', CON, 'Consistent bootstrapping', 'Bootstrapping for the consistent PLS algorithm.', [...BOOT.slice(0, 1), 'complete', ...BOOT.slice(1), ...PLS], { calc: 'bootstrap', fixed: { consistent: true } }),
    C('mgac', CON, 'Consistent bootstrap multigroup analysis', 'Multigroup analysis based on consistent PLS.', ['groups', 'subsamples', 'tails', 'alpha', 'seed', 'parallel', 'missing'], { calc: 'mga', fixed: { consistent: true } }),
    C('permutationc', CON, 'Consistent permutation', 'Permutation test based on consistent PLS.', ['groups', 'permutations', 'tails', 'alpha', 'seed', 'parallel', 'missing'], { calc: 'permutation', fixed: { consistent: true } }),
    C('nca', OTH, 'Necessary condition analysis (NCA)', 'Finds conditions that must be present for a high outcome, using construct scores.', ['target', 'permutations', 'seed', 'parallel', 'missing']),
    C('copula', OTH, 'Gaussian copula (endogeneity)', 'Tests the paths you marked with the Gaussian copula tool.', ['subsamples', 'seed', 'parallel', 'missing']),
    C('pca', OTH, 'Principal component analysis (PCA)', 'Components, loadings, KMO and Bartlett test for a set of indicators.', ['block']),
    C('power', OTH, 'Sample size and power', 'Minimum sample size with the inverse square root method.', ['alpha', 'power']),
  ],
  cbsem: [
    C('cbsem', STD, 'CB-SEM algorithm', 'Covariance-based SEM or CFA, estimated with lavaan.', ['cfa', 'estimator', 'missing']),
    C('cbsemb', STD, 'CB-SEM bootstrapping', 'Bootstrap standard errors and percentile intervals.', ['cfa', 'subsamples', 'seed', 'missing'], { calc: 'cbsem', fixed: { bootstrap: true }, defaults: { subsamples: 1000 } }),
    C('cbsem_mga', STD, 'Multigroup analysis and invariance', 'Configural, metric, scalar and strict invariance for two groups.', ['groups', 'cfa', 'estimator', 'missing']),
    C('pca', OTH, 'Principal component analysis (PCA)', 'Components, loadings, KMO and Bartlett test.', ['block']),
  ],
  gsca: [C('gsca', STD, 'GSCA algorithm and bootstrapping', 'Generalized structured component analysis, estimated with cSEM.', ['subsamples', 'seed', 'parallel', 'missing'], { defaults: { subsamples: 1000 } })],
  process: [C('process', STD, 'Path analysis / PROCESS bootstrapping', 'Mediation, moderation and moderated mediation with mean scores and unstandardized OLS.', ['subsamples', 'center', 'alpha', 'seed', 'parallel', 'missing'])],
  regression: [
    C('regression', STD, 'Linear regression', 'OLS with ANOVA, robust standard errors and collinearity checks.', ['dependent']),
    C('regressionb', STD, 'Regression bootstrapping', 'Adds bootstrap standard errors and intervals.', ['dependent', 'subsamples', 'seed', 'parallel'], { calc: 'regression', fixed: { bootstrap: true } }),
    C('logistic', STD, 'Logistic regression', 'For a dependent variable coded 0/1.', ['dependent'], { calc: 'regression', fixed: { logistic: true } }),
    C('nca', OTH, 'Necessary condition analysis (NCA)', 'Ceiling lines, effect sizes and bottleneck table.', ['target', 'permutations', 'seed', 'parallel', 'missing']),
  ],
};
export const TYPES = { pls: 'PLS-SEM', cbsem: 'CB-SEM', gsca: 'GSCA', process: 'Path analysis / PROCESS', regression: 'Regression' };

export function groupColumns(data, model) {
  const used = new Set(model.constructs.flatMap((c) => c.indicators));
  return data.columns.map((c, j) => ({ ...c, set: c.kind === 'text' ? [] : [...new Set(data.values[j].filter((v) => v !== null))].sort((a, b) => a - b) })).filter((c) => c.set.length > 1 && c.set.length <= 30 && !used.has(c.name));
}
// Why a calculation cannot run on this model yet, or an empty text. Shown in the menu instead of failing later.
export function blocked(c, model, data) {
  if (!model.constructs.length) return 'Draw a model first.';
  if (c.fields.includes('groups') && !groupColumns(data, model).length) return 'Needs a grouping variable with 2 to 30 values that is not an indicator in the model.';
  if (c.key === 'copula' && !model.copulas.length) return 'Mark paths with the Gaussian copula tool first.';
  if (c.key === 'cta' && !model.constructs.some((q) => q.indicators.length > 3)) return 'Needs a construct with at least four indicators.';
  if (!['pca', 'power', 'cbsem', 'cbsemb', 'cbsem_mga'].includes(c.key) && !model.paths.length) return 'Connect the constructs first.';
  return '';
}
function groupField(data, model, old = {}) {
  const cols = groupColumns(data, model);
  if (!cols.length) throw new Error('No grouping variable found. It needs 2 to 30 distinct values and must not be an indicator in the model.');
  const pick = h('select', { id: 'f-group', onchange: () => draw() }, cols.map((c) => h('option', { value: c.name, selected: c.name === old.group }, c.name))), box = h('div', { class: 'row full', style: 'align-items:flex-start' });
  let a, b;
  const draw = () => { const c = cols[pick.selectedIndex], n = (v) => data.values[data.columns.findIndex((q) => q.name === c.name)].filter((x) => x === v).length;
    const list = (t, k) => { const d = h('div', { class: 'checks', style: 'flex:1;min-width:200px' }, h('strong', {}, t), c.set.map((v, i) => h('label', {}, h('input', { type: 'checkbox', value: v, checked: i === k }), ` ${c.labels?.[v] ?? v} (n = ${n(v)})`))); return d; };
    a = list('Group A', 0); b = list('Group B', 1); box.replaceChildren(a, b); };
  draw(); const read = (d) => [...d.querySelectorAll('input:checked')].map((i) => +i.value);
  return { nodes: [h('label', { for: 'f-group' }, 'Grouping variable'), pick, box], read: () => { const r = { group: pick.value, valuesA: read(a), valuesB: read(b) }; if (!r.valuesA.length || !r.valuesB.length) throw new Error('Choose at least one value for each group.'); if (r.valuesA.some((v) => r.valuesB.includes(v))) throw new Error('A value cannot belong to both groups.'); return r; } };
}

export async function askSettings(c, model, data) {
  const memory = settings[`calc.${c.key}`] || {}, readers = [], endo = model.constructs.map((q) => q.name).filter((n) => model.paths.some((p) => p[1] === n));
  const TAB = { scheme: 'PLS setup', maxit: 'PLS setup', stop: 'PLS setup', missing: 'Data', weight: 'Data' };
  const nodes = c.fields.map((key) => {
    if (key === 'groups') { const g = groupField(data, model, memory); readers.push(g.read); return g.nodes; }
    const f = F[key], id = `f-${key}`, start = memory[key] ?? c.defaults?.[key] ?? f.value; let input, read;
    if (f.type === 'check') { input = h('input', { type: 'checkbox', id, checked: start }); read = () => input.checked; }
    else if (f.type === 'number') { input = h('input', { type: 'number', id, value: start ?? '', min: f.min, max: f.max, step: f.step || (f.optional ? 'any' : 1), required: !f.optional }); read = () => (input.value === '' ? null : +input.value); }
    else { const opts = f.type === 'endo' ? Object.fromEntries(endo.map((e) => [e, e])) : f.type === 'column' ? { '': f.none, ...Object.fromEntries(data.columns.filter((q) => q.kind === 'number').map((q) => [q.name, q.name])) } : f.type === 'block' ? { '*': 'All indicators in the model', ...Object.fromEntries(model.constructs.filter((q) => q.indicators.length > 1).map((q) => [q.name, q.name])) } : f.options;
      if (f.type === 'endo' && !endo.length) throw new Error('The model needs at least one path first.');
      input = h('select', { id }, Object.entries(opts).map(([v, t]) => h('option', { value: v, selected: String(start ?? endo.at(-1)) === v }, t))); if (f.type === 'endo' && !endo.includes(start)) input.value = endo.at(-1); read = () => (f.bool ? input.value === 'true' : input.value); }
    readers.push(() => ({ [key]: read() })); return [h('label', { for: id }, f.label), h('div', {}, input, f.help && h('small', {}, f.help))];
  });
  const open = h('input', { type: 'checkbox', checked: true, id: 'f-open' }), name = { bootstrap: 'Bootstrapping setup' }[c.calc] || 'Setup', tabs = [...new Set(c.fields.map((k) => TAB[k] || name))].sort((a, b) => (a === name ? -1 : b === name ? 1 : a === 'Data' ? 1 : -1));
  // All tabs stay in the page, so every setting is read and checked no matter which tab is open.
  const panes = tabs.map((t, i) => h('div', { class: 'form', role: 'tabpanel', 'aria-label': t, style: i ? 'display:none' : null }, nodes.filter((_, k) => (TAB[c.fields[k]] || name) === t)));
  const show = (i) => { panes.forEach((p, k) => { p.style.display = k === i ? '' : 'none'; }); [...bar.children].forEach((b, k) => b.setAttribute('aria-selected', String(k === i))); }, bar = h('div', { class: 'tabs', role: 'tablist' }, tabs.map((t, i) => h('button', { type: 'button', role: 'tab', 'aria-selected': String(!i), onclick: () => show(i) }, t)));
  panes.forEach((p, i) => p.addEventListener('invalid', () => show(i), true));
  return dialog(c.name, h('div', { style: 'min-width:520px;min-height:200px' }, tabs.length > 1 && bar, panes, h('label', { class: 'row', style: 'margin-top:16px;justify-content:flex-end' }, open, 'Open report')), [
    { label: 'Default settings', link: true, action: () => { settings[`calc.${c.key}`] = null; return 'reset'; } }, { label: 'Cancel', value: null },
    { label: 'Start calculation', primary: true, action: () => { const st = Object.assign({}, ...readers.map((r) => r())); settings[`calc.${c.key}`] = st; return { settings: { ...st, ...c.fixed }, open: open.checked }; } }], c.text);
}

async function start(c, st, model, data, project) {
  const set = Object.fromEntries(Object.entries(st).filter(([, v]) => v !== null && v !== ''));
  if (c.calc === 'pca') set.variables = [...new Set(model.constructs.filter((q) => set.block === '*' || q.name === set.block).flatMap((q) => q.indicators))];
  if (c.calc === 'regression') { const one = (n) => { const q = model.constructs.find((k) => k.name === n); if (q.indicators.length !== 1) throw new Error(`Regression variables need exactly one indicator: ${n} has ${q.indicators.length}.`); return q.indicators[0]; }; set.independent = model.paths.filter((p) => p[1] === set.dependent).map((p) => one(p[0])); set.dependent = one(set.dependent); }
  return (await api('calc/start', { project, data: data.id, calc: c.calc, settings: set, model: { constructs: model.constructs.map(({ name, mode, indicators }) => ({ name, mode, indicators })), paths: model.paths, interactions: model.interactions, copulas: model.copulas, correlations: model.correlations || [] } })).id;
}
// Runs without a dialog, for automatic recalculation. stopped() tells that a newer run has replaced this one.
export async function runQuiet(c, model, data, project, stopped) {
  const st = { ...Object.fromEntries(c.fields.filter((k) => F[k]?.value !== undefined).map((k) => [k, F[k].value])), ...c.defaults, ...settings[`calc.${c.key}`], ...c.fixed }, id = await start(c, st, model, data, project);
  for (;;) { await new Promise((r) => setTimeout(r, 120)); if (stopped()) { await api('calc/cancel', { id }); return null; } if ((await api('calc/status', { id })).done) break; }
  const r = await api('calc/result', { id }); if (!r.ok) throw new Error(r.error); return r;
}
export async function run(c, st, model, data, project) {
  const id = await start(c, st, model, data, project);
  const bar = h('progress', { max: 1, 'aria-label': 'Progress' }), text = h('p', { role: 'status' }, 'Starting R…'), t0 = Date.now(); let stop = false, close;
  const shown = dialog(c.name, (cl) => { close = cl; return h('div', {}, text, bar); }, [{ label: 'Cancel calculation', action: async () => { stop = true; await api('calc/cancel', { id }); return null; } }]);
  try {
    for (;;) {
      await new Promise((r) => setTimeout(r, 250)); if (stop) return null;
      const q = await api('calc/status', { id }); if (q.share > 0) bar.value = q.share;
      text.textContent = `${q.text}… ${Math.round((Date.now() - t0) / 1000)} s`; if (q.done) break;
    }
    const r = await api('calc/result', { id }); if (!r.ok) throw new Error(r.error);
    if (r.warning) toast(r.warning, true); return r;
  } finally { close?.(null); await shown; }
}
