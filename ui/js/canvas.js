// Model canvas: draws constructs, indicators and paths as SVG, and lets the user edit them.
import { h, s, fmt, menu, dialog, ask, toast, guard, icon, settings } from './util.js';

const R = 36, IW = 92, IH = 25, GAP = 33, DIST = 185, ERR = 13, INK = 1.5;
// Long blocks are packed more tightly so that large models stay readable.
const gap = (c) => (c.indicators.length > 8 ? 28 : GAP);
// Everything that belongs to a model and can be undone.
const KEYS = ['constructs', 'paths', 'interactions', 'copulas', 'correlations', 'comments'];
// Fallback colours are used when the drawing is exported as a standalone file.
const CSS = `.md0 text{font:12px Arial,"Segoe UI",sans-serif;fill:var(--ink,#111)}
.lv circle{fill:var(--node,#3196ff);stroke:var(--node-line,none);stroke-width:1.5}.md0 .lv .in{fill:#fff;font-size:19px;font-weight:700;text-anchor:middle}.md0 .lv .nm{font-size:13px;font-weight:700;text-anchor:middle}
.it rect{fill:var(--item,#ffff68);stroke:var(--item-line,none)}.md0 .it .tx{fill:#111;text-anchor:middle}
.ln{stroke:var(--ink,#111);fill:none}.ar{fill:var(--ink,#111)}
.er circle,.er path{fill:var(--err,#9bcdce);stroke:var(--item-line,none)}.er line{stroke:var(--err,#9bcdce);stroke-width:1.5}.md0 .er text{font-size:9px;fill:#111;text-anchor:middle}
.md{stroke:var(--mod,#0a7d62);stroke-width:1.5;stroke-dasharray:6 4;fill:none}.cv .ln{stroke:var(--mod,#0a7d62)}.cv .ar{fill:var(--mod,#0a7d62)}.dot{fill:var(--mod,#0a7d62);stroke:var(--panel,#fff);stroke-width:2}.gc{fill:var(--panel,#fff);stroke:var(--mod,#0a7d62);stroke-width:1.5}
.md0 .lb{paint-order:stroke;stroke:var(--panel,#fff);stroke-width:5px;stroke-linejoin:round;text-anchor:middle}.md0 .pt .lb{font-weight:700}.md0 .sm{font-size:11px}.nt rect{fill:transparent}.md0 .nt text{font-size:14px}
.mono .lv circle,.mono .er circle,.mono .it rect{fill:#fff;stroke:#111}.md0.mono .lv .in{fill:#111}.mono .er line,.mono .md,.mono .cv .ln{stroke:var(--ink,#111)}.mono .er path,.mono .dot,.mono .cv .ar{fill:var(--ink,#111)}
.lv.todo circle{fill:var(--todo,#f99885)}.md0 .lv.todo .in{fill:#111}.sel.lv circle,.sel.it rect,.sel.nt rect{stroke:var(--sel,#0a3a80);stroke-width:4}.sel .ln{stroke:var(--sel,#0a3a80);stroke-width:4}.sel .ar{fill:var(--sel,#0a3a80)}.sel .dot{stroke:var(--sel,#0a3a80);stroke-width:4}`;

const OUTER = { auto: 'Outer weights / loadings', autop: 'Weights / loadings (p values)', loading: 'Outer loadings', weight: 'Outer weights', p: 'P values', t: 'T values', none: 'None' };
const INNER = { coef: 'Path coefficients', coefp: 'Coefficients (p values)', p: 'P values', t: 'T values', total: 'Total effects', f2: 'f-square', none: 'None' };
const INSIDE = { r2: 'R-square', r2adj: 'R-square adjusted', ave: 'AVE', alpha: "Cronbach's alpha", rhoA: 'rho_a', rhoC: 'rho_c', none: 'None' };
const WIDTH = { none: 'Off', rel: 'Use relative values', abs: 'Use absolute values' };
// What a set of results depends on. Moving things around or adding comments keeps results valid.
export const structure = (m) => JSON.stringify([m.constructs.map((c) => [c.name, c.mode, [...c.indicators].sort()]).sort(), [...m.paths].sort(), m.interactions.map((i) => [i.name, i.factors, i.target]), m.copulas, m.correlations || []]);

export class Canvas {
  constructor(model, { readonly = false, onchange, onmode, onview, onnamed, reports, results = null, info = {} } = {}) {
    for (const k of KEYS) model[k] ||= [];
    Object.assign(this, { model, readonly, onchange, onmode, onview, onnamed, reports, results, info, mode: 'select', sel: new Set(), had: false, undoStack: [], redoStack: [], view: { x: 0, y: 0, k: 1 } });
    this.show = { inner: 'coef', outer: 'auto', inside: 'r2', width: 'none' };
    this.board = s('svg', { class: 'board', role: 'group', 'aria-label': 'Path model' });
    this.hint = h('div', { class: 'hint' }); this.props = h('div', { class: 'props' });
    this.props.hidden = settings.tools === false; this.bar = h('div', { class: 'resultbar' });
    this.el = h('div', { class: 'modelview' }, this.bar, h('div', { class: 'canvas' }, this.board, this.hint), !readonly && this.props);
    this.events(); if (!readonly) this.renderProps(); this.renderBar(); this.render(); requestAnimationFrame(() => (this.model.constructs.length || this.model.comments.length) && this.fit());
  }

  // ---- Model helpers ----
  lv(name) { return this.model.constructs.find((c) => c.name === name); }
  snapshot() { return JSON.stringify(KEYS.map((k) => this.model[k])); }
  restore(t) { const before = structure(this.model); JSON.parse(t).forEach((v, k) => { this.model[KEYS[k]] = v; }); this.sel.clear(); this.changed(before); }
  // Drops correlations whose construct or indicator no longer exists.
  prune() { const items = new Set(this.model.constructs.flatMap((c) => c.indicators)), ok = (k, n) => (k === 'c' ? !!this.lv(n) : items.has(n)); this.model.correlations = this.model.correlations.filter((q) => ok(q.kind, q.a) && ok(q.kind, q.b)); }
  // Runs one edit with undo support.
  edit(fn) {
    if (this.readonly) return;
    const before = this.snapshot(), was = structure(this.model); fn(); this.prune(); if (this.snapshot() === before) return this.render();
    this.undoStack.push(before); if (this.undoStack.length > 100) this.undoStack.shift(); this.redoStack = [];
    this.changed(was);
  }
  setResults(v) { this.results = v; this.show = v?.paths.some((p) => p.p != null) ? { ...this.show, inner: 'coefp', outer: 'autop' } : { ...this.show, inner: this.show.inner === 'coefp' ? 'coef' : this.show.inner, outer: this.show.outer === 'autop' ? 'auto' : this.show.outer }; this.renderBar(); this.render(); }
  changed(was) { const same = !was || was === structure(this.model); if (!same && this.results) { this.results = null; this.renderBar(); } this.render(); this.onchange?.(same); }
  undo() { if (this.undoStack.length) { this.redoStack.push(this.snapshot()); this.restore(this.undoStack.pop()); } }
  redo() { if (this.redoStack.length) { this.undoStack.push(this.snapshot()); this.restore(this.redoStack.pop()); } }
  uniqueName(base) { const used = new Set([...this.model.constructs, ...this.model.interactions].map((c) => c.name)); let n = base, k = 2; while (used.has(n)) n = `${base} ${k++}`; return n; }
  setMode(m) { this.mode = m; this.start = null; this.overlay.replaceChildren(); this.board.style.cursor = { select: '', lv: 'copy', note: 'text' }[m] ?? 'crosshair'; this.onmode?.(m); this.renderBar(); this.render(); }

  addConstruct(x, y, indicators = []) {
    const prefix = indicators.length ? indicators[0].replace(/[\s_.-]*\d+$/, '') : '';
    const name = this.uniqueName(prefix && prefix.length <= 20 ? prefix.toUpperCase() : 'Construct');
    this.edit(() => { this.model.constructs.push({ name, mode: 'A', x: Math.round(x), y: Math.round(y), side: 'left', indicators: [...indicators] }); this.sel = new Set([`c:${name}`]); });
    guard(() => this.rename(name))();
  }
  addIndicators(name, list) { this.edit(() => { const c = this.lv(name); c.indicators.push(...list.filter((i) => !c.indicators.includes(i))); }); guard(async () => this.onnamed?.(name))(); }
  async rename(name) { const v = await ask('Name the construct', 'Construct name', name); if (v) await this.renameTo(name, v); }
  async renameTo(name, v) {
    if (v === name) return this.onnamed?.(v); if (v !== this.uniqueName(v)) return toast(`"${v}" is already used.`, true);
    this.edit(() => { const f = (n) => (n === name ? v : n); this.lv(name).name = v; this.model.paths = this.model.paths.map((p) => p.map(f)); this.model.copulas = this.model.copulas.map((p) => p.map(f)); for (const q of this.model.correlations) if (q.kind === 'c') { q.a = f(q.a); q.b = f(q.b); }
      for (const i of this.model.interactions) { i.factors = i.factors.map(f); i.target = f(i.target); if (!/^QE/.test(i.name)) i.name = [...i.factors.slice(1), i.factors[0]].join(' x '); else i.name = `QE (${i.factors[0]})`; }
      this.sel = new Set([`c:${v}`]); });
    await this.onnamed?.(v);
  }
  connect(from, to) {
    if (from === to) return;
    if (this.model.paths.some((p) => p[0] === from && p[1] === to)) return toast('These constructs are already connected.');
    const seen = new Set(), reach = (n) => n === from || (!seen.has(n) && (seen.add(n), this.model.paths.some((p) => p[0] === n && reach(p[1]))));
    if (reach(to)) return toast('This path would create a loop, which PLS-SEM does not allow.', true);
    this.edit(() => { this.model.paths.push([from, to]); this.autoSide(from); this.autoSide(to); });
  }
  // Keeps indicators clear of the paths until the user chooses a side.
  autoSide(name) {
    const c = this.lv(name); if (c.sideFixed) return;
    const near = this.model.paths.filter((p) => p.includes(name)).map((p) => this.lv(p[0] === name ? p[1] : p[0])).filter(Boolean), free = { left: 0, right: 0, bottom: 0, top: 0 };
    for (const o of near) { const dx = o.x - c.x, dy = o.y - c.y, d = Math.hypot(dx, dy) || 1; for (const [k, v] of [['left', -dx], ['right', dx], ['bottom', dy], ['top', -dy]]) free[k] = Math.max(free[k], v / d); }
    c.side = Object.keys(free).sort((a, b) => Math.round(10 * (free[a] - free[b])))[0];
  }
  // Moderation: from a construct to a path, or to an existing interaction for a three-way effect.
  moderate(mod, from, to, base) {
    if ([from, to].includes(mod)) return toast('The moderator must differ from the predictor and the outcome. For a curved effect use Quadratic effect.', true);
    const factors = base ? [...base.factors, mod] : [from, mod], name = [...factors.slice(1), factors[0]].join(' x ');
    const same = (a, b) => [...a].sort().join('\n') === [...b].sort().join('\n');
    if (this.model.interactions.some((i) => i.target === to && same(i.factors, factors))) return toast('This moderation already exists.');
    const add = (f) => { if (!this.model.interactions.some((i) => i.target === to && same(i.factors, f))) this.model.interactions.push({ name: this.uniqueName([...f.slice(1), f[0]].join(' x ')), factors: f, target: to }); };
    this.edit(() => { if (base) { add([from, mod]); add([base.factors[1], mod]); } this.model.interactions.push({ name: this.uniqueName(name), factors, target: to }); for (const f of new Set(factors)) if (!this.model.paths.some((p) => p[0] === f && p[1] === to)) this.model.paths.push([f, to]); });
  }
  quadratic(from, to) { const k = this.model.interactions.findIndex((i) => i.target === to && i.factors.length === 2 && i.factors.every((f) => f === from)); this.edit(() => (k >= 0 ? this.model.interactions.splice(k, 1) : this.model.interactions.push({ name: this.uniqueName(`QE (${from})`), factors: [from, from], target: to }))); }
  copula(from, to) { const k = this.model.copulas.findIndex((p) => p[0] === from && p[1] === to); this.edit(() => (k >= 0 ? this.model.copulas.splice(k, 1) : this.model.copulas.push([from, to]))); }
  // CB-SEM only: a covariance between two constructs (or their residuals) or between two indicator error terms.
  correlate(x, y) {
    if (x.t !== y.t || !['c', 'x'].includes(x.t)) return toast('Correlate two constructs, or two indicator error terms.', true);
    const kind = x.t, a = x.a.at(-1), b = y.a.at(-1); if (a === b) return;
    if (this.model.correlations.some((q) => q.kind === kind && [q.a, q.b].includes(a) && [q.a, q.b].includes(b))) return toast('This correlation already exists.');
    if (kind === 'c' && this.model.paths.some((p) => p.includes(a) && p.includes(b))) return toast('These constructs are connected by a path. A path and a correlation cannot be estimated together.', true);
    if (kind === 'x' && [x, y].some((q) => this.lv(q.a[0]).indicators.length === 1)) return toast('A single indicator has no error term, so it cannot be correlated.', true);
    this.edit(() => this.model.correlations.push({ kind, a, b }));
  }
  async note(k, at) {
    const old = this.model.comments[k], t = h('textarea', { id: 'note', rows: 5, style: 'width:100%' }); t.value = old?.text || ''; setTimeout(() => t.focus());
    const v = await dialog(old ? 'Edit comment' : 'Add comment', h('div', { style: 'width:420px;max-width:100%' }, h('label', { for: 'note' }, 'Text shown on the model'), t), [{ label: 'Cancel', value: null }, { label: 'OK', primary: true, action: () => t.value.trim() || undefined }]);
    if (v) this.edit(() => { if (old) this.model.comments[k].text = v; else this.model.comments.push({ text: v, x: Math.round(at.x), y: Math.round(at.y) }); });
  }
  // Places constructs in columns from cause to outcome.
  arrange() {
    const cs = this.model.constructs; if (!cs.length) return; const rank = Object.fromEntries(cs.map((c) => [c.name, 0])), P = this.model.paths;
    for (let k = 0; k < cs.length; k++) for (const [a, b] of P) rank[b] = Math.max(rank[b], rank[a] + 1);
    for (const c of cs) { const next = P.filter((p) => p[0] === c.name).map((p) => rank[p[1]]); if (next.length && !P.some((p) => p[1] === c.name)) rank[c.name] = Math.min(...next) - 1; }
    const last = Math.max(...Object.values(rank)), high = (c) => Math.max(110, c.hidden ? 0 : c.indicators.length * gap(c) + 26);
    this.edit(() => {
      let top = -70, bottom = 70; const pos = {};
      const column = (l, x, side) => { let y = -l.reduce((t, c) => t + high(c), 0) / 2; top = Math.min(top, y); bottom = Math.max(bottom, -y); for (const c of l) { Object.assign(c, { x, y: Math.round(y + high(c) / 2), side, sideFixed: true }); pos[c.name] = c.y; y += high(c); } };
      const at = (k) => cs.filter((c) => rank[c.name] === k), centre = (c) => { const q = P.filter((p) => p[1] === c.name && p[0] in pos).map((p) => pos[p[0]]); return q.length ? q.reduce((a, b) => a + b, 0) / q.length : 0; };
      column(at(0), 0, 'left'); if (last) column(at(last), last * 290, 'right');
      for (let k = 1; k < last; k++) { const l = at(k).sort((a, b) => centre(a) - centre(b)), small = l.filter((c) => c.indicators.length < 4), big = l.filter((c) => c.indicators.length >= 4);
        small.forEach((c, i) => { const up = i < small.length / 2 && small.length > 1; Object.assign(c, { x: k * 290, y: Math.round((i - (small.length - 1) / 2) * 200), side: up ? 'top' : 'bottom', sideFixed: true }); pos[c.name] = c.y; top = Math.min(top, c.y - 150); bottom = Math.max(bottom, c.y + 150); });
        big.forEach((c, i) => { const up = i % 2 === 0; Object.assign(c, { x: k * 290, y: Math.round(up ? top - 60 : bottom + 60), side: up ? 'top' : 'bottom', sideFixed: true }); pos[c.name] = c.y; if (up) top = c.y - 150; else bottom = c.y + 150; }); }
    }); this.fit();
  }
  remove() {
    if (!this.sel.size) return;
    this.edit(() => { const m = this.model, gone = (t) => new Set([...this.sel].filter((q) => q.startsWith(`["${t}"`)).map((q) => JSON.parse(q)[1])), n = gone('n'), cr = gone('r'); m.comments = m.comments.filter((_, k) => !n.has(k)); m.correlations = m.correlations.filter((_, k) => !cr.has(k)); for (const id of this.sel) { const [t, ...r] = JSON.parse(id[1] === ':' ? JSON.stringify([id[0], id.slice(2)]) : id);
      if (t === 'c') { m.constructs = m.constructs.filter((c) => c.name !== r[0]); m.paths = m.paths.filter((p) => !p.includes(r[0])); m.copulas = m.copulas.filter((p) => !p.includes(r[0])); m.interactions = m.interactions.filter((i) => i.target !== r[0] && !i.factors.includes(r[0])); }
      if (t === 'p') { m.paths = m.paths.filter((p) => p[0] !== r[0] || p[1] !== r[1]); m.copulas = m.copulas.filter((p) => p[0] !== r[0] || p[1] !== r[1]); m.interactions = m.interactions.filter((i) => i.target !== r[1] || !i.factors.includes(r[0])); }
      if (t === 'i') m.interactions = m.interactions.filter((i) => i.name !== r[0]);
      if (t === 'x') { const c = this.lv(r[0]); if (c) c.indicators = c.indicators.filter((q) => q !== r[1]); } }
      this.sel.clear(); });
  }
  selected() { return this.model.constructs.filter((c) => this.sel.has(`c:${c.name}`)); }
  align(kind) {
    const l = this.selected(); if (l.length < 2) return toast('Select at least two constructs first.');
    this.edit(() => { const a = kind === 'h' || kind === 'dh' ? 'x' : 'y', b = a === 'x' ? 'y' : 'x';
      if (kind[0] === 'd') { l.sort((p, q) => p[a] - q[a]); const st = (l.at(-1)[a] - l[0][a]) / (l.length - 1); l.forEach((c, i) => { c[a] = Math.round(l[0][a] + i * st); }); }
      else { const v = Math.round(l.reduce((t, c) => t + c[b], 0) / l.length); l.forEach((c) => { c[b] = v; }); } });
  }
  setSide(side) { const l = this.selected(); if (!l.length) return toast('Select a construct first.'); this.edit(() => l.forEach((c) => { c.side = side; c.sideFixed = true; })); }
  invert(name) { this.edit(() => { const c = this.lv(name); c.mode = c.mode === 'A' ? 'B' : 'A'; }); }

  async editConstruct(name) {
    const c = this.lv(name); let list = [...c.indicators];
    const mode = h('select', { id: 'cm' }, h('option', { value: 'A', selected: c.mode === 'A' }, 'Reflective (Mode A)'), h('option', { value: 'B', selected: c.mode === 'B' }, 'Formative (Mode B)'));
    const box = h('div', { class: 'checks full' });
    const draw = () => box.replaceChildren(...(list.length ? list.map((i, k) => h('div', { class: 'row', style: 'justify-content:space-between;padding:2px 0' }, h('span', { style: 'max-width:480px' }, i),
      h('span', { class: 'row' }, h('button', { type: 'button', class: 'btn small', disabled: !k, 'aria-label': `Move ${i} up`, onclick: () => { [list[k - 1], list[k]] = [list[k], list[k - 1]]; draw(); } }, '↑'), h('button', { type: 'button', class: 'btn small', 'aria-label': `Remove ${i}`, onclick: () => { list.splice(k, 1); draw(); } }, 'Remove')))) : [h('span', { class: 'muted' }, 'No indicators')]));
    draw();
    const ok = await dialog(`Construct: ${name}`, h('div', { class: 'form' }, h('label', { for: 'cm' }, 'Measurement model'), mode, h('strong', { class: 'full' }, 'Indicators'), box), [{ label: 'Rename…', value: 'rename' }, { label: 'Cancel', value: null }, { label: 'OK', primary: true, value: 'ok' }]);
    if (ok === 'rename') return this.rename(name);
    if (ok) this.edit(() => { c.mode = mode.value; c.indicators = list; });
  }

  // ---- Geometry ----
  itemPos(c, i) { const n = c.indicators.length, o = i - (n - 1) / 2, d = c.side === 'right' ? 1 : -1;
    if (c.side === 'top' || c.side === 'bottom') return { x: c.x + o * (IW + 8), y: c.y + (c.side === 'top' ? -1 : 1) * 125 };
    return { x: c.x + d * DIST, y: c.y + o * gap(c) }; }
  itemError(c, i) { const p = this.itemPos(c, i); return c.side === 'top' || c.side === 'bottom' ? { x: p.x, y: p.y + (c.side === 'top' ? -1 : 1) * 42 } : { x: p.x + (c.side === 'right' ? 1 : -1) * (IW / 2 + 40), y: p.y }; }
  // The error term of an endogenous construct sits where paths, indicators and the name leave most room.
  constructError(c) {
    const busy = this.model.paths.filter((p) => p.includes(c.name)).map((p) => this.lv(p[0] === c.name ? p[1] : p[0])).map((o) => Math.atan2(o.y - c.y, o.x - c.x)), side = { left: Math.PI, right: 0, top: -Math.PI / 2, bottom: Math.PI / 2 }[c.side];
    busy.push(side, side + .35, side - .35, c.side === 'bottom' ? -Math.PI / 2 : Math.PI / 2); const gap = (a) => Math.min(...busy.map((b) => Math.abs(Math.atan2(Math.sin(a - b), Math.cos(a - b)))));
    const a = Array.from({ length: 16 }, (_, k) => k * Math.PI / 8).sort((p, q) => gap(q) - gap(p))[0]; return { x: c.x + 100 * Math.cos(a), y: c.y + 100 * Math.sin(a) };
  }
  segment(a, b, ra = R, rb = R + 2) { const d = Math.hypot(b.x - a.x, b.y - a.y) || 1, ux = (b.x - a.x) / d, uy = (b.y - a.y) / d; return { x1: a.x + ux * ra, y1: a.y + uy * ra, x2: b.x - ux * rb, y2: b.y - uy * rb }; }
  itemSegment(c, p) { const side = c.side === 'left' || c.side === 'right', q = side ? { x: p.x + (c.x > p.x ? 1 : -1) * IW / 2, y: p.y } : { x: p.x, y: p.y + (c.y > p.y ? 1 : -1) * IH / 2 }; const g = this.segment(c, q, R, 0); return c.mode === 'A' ? g : this.segment(q, c, 0, R); }
  anchor(i) { const [a, b] = [this.lv(i.factors[0]), this.lv(i.target)]; const same = this.model.interactions.filter((q) => q.target === i.target && q.factors[0] === i.factors[0]); const t = .6 + .12 * same.indexOf(i), g = this.segment(a, b); return { x: g.x1 + (g.x2 - g.x1) * t, y: g.y1 + (g.y2 - g.y1) * t }; }

  // ---- Drawing ----
  value(o, kind, formative) {
    if (!o || kind === 'none') return '';
    if (kind === 'coefp') return o.coef == null ? '' : `${fmt(o.coef)}${o.p != null ? ` (${fmt(o.p)})` : ''}`;
    if (kind === 'auto' || kind === 'autop') { const v = formative && o.weight != null ? o.weight : o.loading; return v == null ? '' : `${fmt(v)}${kind === 'autop' && o.p != null ? ` (${fmt(o.p)})` : ''}`; }
    return o[kind] != null ? fmt(o[kind]) : '';
  }
  // A line with an arrowhead that grows with the line width.
  arrow(g, w = INK) {
    const d = Math.hypot(g.x2 - g.x1, g.y2 - g.y1) || 1, ux = (g.x2 - g.x1) / d, uy = (g.y2 - g.y1) / d, len = 7.5 + 1.7 * w, half = 3 + w, bx = g.x2 - ux * len, by = g.y2 - uy * len, f = (v) => v.toFixed(1);
    return [s('line', { class: 'ln', x1: g.x1, y1: g.y1, x2: g.x2 - ux * len * .8, y2: g.y2 - uy * len * .8, 'stroke-width': w.toFixed(2) }), s('path', { class: 'ar', d: `M${f(g.x2)} ${f(g.y2)}L${f(bx - uy * half)} ${f(by + ux * half)}L${f(bx + uy * half)} ${f(by - ux * half)}Z` })];
  }
  // Curved double arrow for correlations.
  curve(A, B, ra, rb) {
    const mx = (A.x + B.x) / 2, my = (A.y + B.y) / 2, d = Math.hypot(B.x - A.x, B.y - A.y) || 1, k = Math.min(110, 25 + d * .22), C = { x: mx + (B.y - A.y) / d * k, y: my - (B.x - A.x) / d * k }, p = this.segment(C, A, 0, ra), q = this.segment(C, B, 0, rb);
    const tip = (g) => { const e = Math.hypot(g.x2 - g.x1, g.y2 - g.y1) || 1, ux = (g.x2 - g.x1) / e, uy = (g.y2 - g.y1) / e; return s('path', { class: 'ar', d: `M${g.x2} ${g.y2}L${g.x2 - ux * 10 - uy * 4.5} ${g.y2 - uy * 10 + ux * 4.5}L${g.x2 - ux * 10 + uy * 4.5} ${g.y2 - uy * 10 - ux * 4.5}Z` }); }, path = `M${p.x2} ${p.y2}Q${C.x} ${C.y} ${q.x2} ${q.y2}`;
    return { x: (p.x2 + q.x2) / 4 + C.x / 2, y: (p.y2 + q.y2) / 4 + C.y / 2, nodes: [s('path', { d: path, fill: 'none', stroke: 'transparent', 'stroke-width': 14 }), s('path', { class: 'ln', d: path, 'stroke-width': INK }), tip(p), tip(q)] };
  }
  errorTerm(e, to, text) { const g = this.segment(e, to, ERR, 0), d = Math.hypot(to.x - e.x, to.y - e.y) || 1, z = { x: g.x2 - (to.x - e.x) / d * 5, y: g.y2 - (to.y - e.y) / d * 5 }; return s('g', { class: 'er' }, s('line', g), s('path', { d: `M${z.x - 5} ${z.y}L${z.x} ${z.y - 5}L${z.x + 5} ${z.y}L${z.x} ${z.y + 5}Z` }), s('circle', { cx: e.x, cy: e.y, r: ERR }), text && s('text', { x: e.x, y: e.y + 3 }, text)); }
  // What is still missing before a construct can be calculated. Such constructs are drawn in another colour with an exclamation mark.
  todo(c) { if (!c.indicators.length) return 'It has no indicators yet. Drag indicators onto it.'; const linked = [...this.model.paths, ...this.model.correlations.filter((q) => q.kind === 'c').map((q) => [q.a, q.b])].some((p) => p.includes(c.name)); return linked || this.model.type === 'cbsem' ? '' : 'It is not connected yet. Choose Connect and drag to another construct.'; }
  noteSize(n) { const l = n.text.split('\n'); return { l, w: Math.max(...l.map((t) => t.length)) * 7.4 + 12, h: l.length * 19 + 8 }; }
  drawing() {
    const m = this.model, res = this.results, cb = m.type === 'cbsem', on = (id) => (this.sel.has(id) ? ' sel' : ''), at = (t, k) => ({ x: t.x1 + (t.x2 - t.x1) * k, y: t.y1 + (t.y2 - t.y1) * k });
    const pathRes = (a, b) => res?.paths.find((p) => p.from === a && p.to === b), itemRes = (c, name) => res?.items.find((q) => q.construct === c.name && q.item === name), itemVal = (c, r) => (this.show.outer === 'loading' || c.mode === 'A' ? r.loading : r.weight ?? r.loading);
    const top = (l) => Math.max(.01, ...l.map((v) => Math.abs(v || 0))), max = { p: top((res?.paths || []).map((p) => p.coef)), i: top((res?.items || []).map((i) => i.loading ?? i.weight)) }, thick = (v, k, base) => (v == null || this.show.width === 'none' ? base : base + 5 * Math.min(1, Math.abs(v) / (this.show.width === 'rel' ? max[k] : 1)));
    const cut = (t, n) => (t.length > n ? `${t.slice(0, n - 1)}…` : t), focus = this.readonly ? null : 0, spot = {}, taken = [];
    // Slides a coefficient along its path until it no longer covers another one.
    const free = (g) => { const l = [.42, .3, .54, .22, .66].map((k) => at(g, k)), q = l.find((v) => taken.every((o) => Math.abs(o.x - v.x) > 52 || Math.abs(o.y - v.y) > 15)) || l[0]; taken.push(q); return q; };
    const items = m.constructs.filter((c) => !c.hidden).map((c) => c.indicators.map((name, i) => { const p = this.itemPos(c, i), g = this.itemSegment(c, p), r = itemRes(c, name), q = at(g, c.mode === 'A' ? .56 : .44), id = JSON.stringify(['x', c.name, name]), e = cb && this.itemError(c, i), single = c.indicators.length === 1; if (e) spot[name] = e;
      return s('g', { class: `it${on(id)}`, 'data-id': id }, this.arrow(g, thick(r && itemVal(c, r), 'i', 1)), e && this.errorTerm(e, c.side === 'top' || c.side === 'bottom' ? { x: p.x, y: p.y + (e.y > p.y ? 1 : -1) * IH / 2 } : { x: p.x + (e.x > p.x ? 1 : -1) * IW / 2, y: p.y }, single && 'σ=0'), s('rect', { x: p.x - IW / 2, y: p.y - IH / 2, width: IW, height: IH }), s('text', { class: 'tx', x: p.x, y: p.y + 4 }, cut(name, 13)), s('title', {}, this.info[name] || name), (r || (cb && !i)) && s('text', { class: 'lb sm', x: q.x, y: q.y + 4 }, r ? this.value(r, this.show.outer, c.mode === 'B') : 'λ=1')); }));
    return [
      m.comments.map((n, k) => { const id = JSON.stringify(['n', k]), z = this.noteSize(n); return s('g', { class: `nt${on(id)}`, 'data-id': id, tabindex: focus, 'aria-label': `Comment: ${n.text}` }, s('rect', { x: n.x, y: n.y, width: z.w, height: z.h, rx: 3 }), s('text', {}, z.l.map((t, q) => s('tspan', { x: n.x + 6, y: n.y + 19 + q * 19 }, t)))); }),
      items,
      cb && m.constructs.filter((c) => m.paths.some((p) => p[1] === c.name)).map((c) => { const e = this.constructError(c), g = this.segment(e, c, 0, R); return this.errorTerm(e, { x: g.x2, y: g.y2 }); }),
      m.paths.map(([a, b]) => { const A = this.lv(a), B = this.lv(b); if (!A || !B) return null; const g = this.segment(A, B), r = pathRes(a, b), q = r && free(g), id = JSON.stringify(['p', a, b]);
        return s('g', { class: `pt${on(id)}`, 'data-id': id, tabindex: focus, 'aria-label': `Path from ${a} to ${b}` }, s('line', { ...g, stroke: 'transparent', 'stroke-width': 14 }), this.arrow(g, thick(r?.coef, 'p', INK)),
          m.copulas.some((p) => p[0] === a && p[1] === b) && (() => { const z = at(g, .2); return [s('circle', { class: 'gc', cx: z.x, cy: z.y, r: 11 }), s('text', { class: 'sm', x: z.x, y: z.y + 4, 'text-anchor': 'middle' }, 'GC')]; })(), r && s('text', { class: 'lb', x: q.x, y: q.y + 4 }, this.value(r, this.show.inner))); }),
      m.correlations.map((c, k) => { const A = c.kind === 'c' ? this.lv(c.a) : spot[c.a], B = c.kind === 'c' ? this.lv(c.b) : spot[c.b]; if (!A || !B) return null; const id = JSON.stringify(['r', k]), g = this.curve(A, B, c.kind === 'c' ? R + 2 : ERR + 1, c.kind === 'c' ? R + 2 : ERR + 1), r = res?.correlations?.[k]; return s('g', { class: `cv${on(id)}`, 'data-id': id, tabindex: focus, 'aria-label': `Correlation between ${c.a} and ${c.b}` }, g.nodes, r && s('text', { class: 'lb', x: g.x, y: g.y + 4 }, this.value(r, this.show.inner))); }),
      m.interactions.map((i) => { if (!this.lv(i.factors[0]) || !this.lv(i.target)) return null; const p = this.anchor(i), mod = this.lv(i.factors.at(-1)), quad = new Set(i.factors).size === 1, id = JSON.stringify(['i', i.name]), r = pathRes(i.name, i.target), g = !quad && mod && this.segment(mod, p, R, 6);
        return s('g', { class: `in${on(id)}`, 'data-id': id, tabindex: focus, 'aria-label': `Interaction ${i.name} on ${i.target}` }, g && s('line', { class: 'md', ...g }), s('circle', { class: 'dot', cx: p.x, cy: p.y, r: 8 }), s('title', {}, i.name), quad && s('text', { class: 'lb sm', x: p.x, y: p.y + 21 }, 'QE'), r && s('text', { class: 'lb', x: g ? (g.x1 + g.x2) / 2 : p.x, y: g ? (g.y1 + g.y2) / 2 : p.y - 13 }, this.value(r, this.show.inner))); }),
      m.constructs.map((c) => { const r = res?.constructs.find((q) => q.name === c.name), below = c.side !== 'bottom' || c.hidden, todo = !this.readonly && this.todo(c);
        return s('g', { class: `lv${on(`c:${c.name}`)}${todo ? ' todo' : ''}`, 'data-id': `c:${c.name}`, tabindex: focus, 'aria-label': `Construct ${c.name}, ${c.mode === 'A' ? 'reflective' : 'formative'}, ${c.indicators.length} indicators${todo ? `. ${todo}` : ''}` }, todo && s('title', {}, `${c.name}: ${todo}`), s('circle', { cx: c.x, cy: c.y, r: R }), r && s('text', { class: 'in', x: c.x, y: c.y + 7 }, this.value(r, this.show.inside)), s('text', { class: 'nm lb', x: c.x, y: below ? c.y + R + 18 : c.y - R - 9 }, c.name), todo && s('text', { class: 'in', x: c.x, y: c.y + 7 }, '!')); }),
    ].flat(9).filter(Boolean);
  }
  render() {
    const focus = document.activeElement?.closest?.('.board') === this.board ? document.activeElement.dataset.id : null, v = this.view, move = `translate(${v.x} ${v.y}) scale(${v.k})`;
    this.layer = s('g', { transform: move, class: `md0${settings.mono ? ' mono' : ''}` }, this.drawing()); this.overlay = s('g', { transform: move });
    this.board.replaceChildren(s('style', {}, CSS), this.layer, this.overlay);
    if (focus) [...this.layer.querySelectorAll('[data-id]')].find((e) => e.dataset.id === focus)?.focus();
    this.hint.replaceChildren(...(this.model.constructs.length || this.readonly ? [] : [h('div', {}, h('h2', {}, 'Start your model'), h('p', {}, 'Select indicators on the left and drag them here to create a construct.'), h('p', {}, 'Then choose Connect and drag from one construct to another.'))]));
    this.sync?.(); this.onview?.(v.k); const has = this.sel.size > 0; if (has !== this.had) { this.had = has; this.onmode?.(this.mode); }
  }
  tips() {
    return { select: ['Double-click an empty space to create a construct, or drag indicators onto the canvas.', 'Shift-click selects several items. Drag an indicator to move the block to another side. Right-click shows more actions.'], lv: ['Click where the new construct should go.'], connect: ['Press on a construct and drag to another construct to draw a path.', 'Drag onto an existing path to add a moderating effect.'], mod: ['Press on the moderator and drag it onto the path that it changes.'],
      quad: ['Click a path to add or remove a quadratic effect.'], gc: ['Click the paths whose predictor may be endogenous.'], corr: ['Drag between two constructs, or between two indicators to correlate their error terms.', 'Constructs without incoming paths are correlated automatically.'], note: ['Click where the comment should go.'] }[this.mode];
  }
  // The bar above the model: which report is shown and which values appear on the model.
  renderBar() {
    const extra = this.reports?.() || [], pick = (label, key, opts) => { const id = `show-${key}-${this.readonly}`; return h('div', {}, h('label', { for: id }, label), h('select', { id, onchange: (e) => { this.show[key] = e.target.value; this.render(); } }, Object.entries(opts).map(([v, t]) => h('option', { value: v, selected: this.show[key] === v }, t)))); };
    this.bar.hidden = this.readonly && !this.results; this.bar.replaceChildren(...extra, ...(this.results ? [pick('Inner model', 'inner', INNER), pick('Constructs', 'inside', INSIDE), pick('Outer model', 'outer', OUTER), pick('Highlight paths', 'width', WIDTH)] : this.readonly ? [] : [h('div', { class: 'tips' }, this.tips().map((t) => h('div', {}, t)))]));
  }
  renderProps() {
    const b = (ic, l, fn, on) => h('button', { class: 'btn', title: l, 'aria-label': l, 'aria-pressed': on === undefined ? null : String(on), onclick: fn }, icon(ic)), group = (t, ...l) => [h('h3', {}, t), h('div', { class: 'grid' }, l)], again = (fn) => () => { fn(); this.renderProps(); this.render(); };
    const undo = b('undo', 'Undo (Ctrl+Z)', () => this.undo()), redo = b('redo', 'Redo (Ctrl+Y)', () => this.redo());
    this.sync = () => { undo.disabled = !this.undoStack.length; redo.disabled = !this.redoStack.length; };
    this.props.replaceChildren(h('div', { class: 'grid' }, undo, redo),
      ...group('Canvas', b('marquee', 'Select all constructs (Ctrl+A)', () => this.selectAll()), b('fit', 'Fit model to window', () => this.fit())),
      ...group('Coloring', b('drop', 'Model in color', again(() => { settings.mono = false; }), !settings.mono), b('ink', 'Model in black and white, for print', again(() => { settings.mono = true; }), !!settings.mono)),
      ...group('Defaults', b('wand', 'Arrange the model automatically', () => this.arrange()), b('invert', 'Switch selected constructs between reflective and formative', () => { const l = this.selected(); if (!l.length) return toast('Select a construct first.'); this.edit(() => l.forEach((c) => { c.mode = c.mode === 'A' ? 'B' : 'A'; })); })),
      ...group('Indicators', ...['left', 'right', 'top', 'bottom'].map((q) => b(`i-${q}`, `Place indicators of selected constructs: ${q}`, () => this.setSide(q)))),
      ...group('Align', b('row', 'Align selected constructs in one row', () => this.align('h')), b('col', 'Align selected constructs in one column', () => this.align('v')), b('spreadh', 'Distribute horizontally', () => this.align('dh')), b('spreadv', 'Distribute vertically', () => this.align('dv'))),
      h('div', { class: 'grow' }), h('div', { class: 'grid' }, b('magnet', 'Snap to grid while moving', again(() => { settings.snap = settings.snap === false; }), settings.snap !== false), b('marker', 'Highlight strong paths', () => { this.show.width = this.show.width === 'none' ? 'rel' : 'none'; this.renderProps(); this.renderBar(); this.render(); }, this.show.width !== 'none')));
    this.sync();
  }
  selectAll() { this.sel = new Set(this.model.constructs.map((c) => `c:${c.name}`)); this.render(); }

  // ---- View ----
  bounds() { const xs = [], ys = []; for (const c of this.model.constructs) { xs.push(c.x - 60, c.x + 60); ys.push(c.y - 58, c.y + 60); if (!c.hidden) c.indicators.forEach((_, i) => { const p = this.itemPos(c, i); xs.push(p.x - IW / 2 - 6, p.x + IW / 2 + 6); ys.push(p.y - 18, p.y + 18); if (this.model.type === 'cbsem') { const e = this.itemError(c, i); xs.push(e.x - 18, e.x + 18); ys.push(e.y - 18, e.y + 18); } }); } for (const n of this.model.comments) { const z = this.noteSize(n); xs.push(n.x, n.x + z.w); ys.push(n.y, n.y + z.h); } return xs.length ? { x: Math.min(...xs), y: Math.min(...ys), w: Math.max(...xs) - Math.min(...xs), h: Math.max(...ys) - Math.min(...ys) } : { x: 0, y: 0, w: 800, h: 600 }; }
  fit() { const b = this.bounds(), W = this.board.clientWidth || 900, H = this.board.clientHeight || 600, k = Math.min(1.3, (W - 40) / b.w, (H - 40) / b.h); this.view = { k, x: (W - b.w * k) / 2 - b.x * k, y: (H - b.h * k) / 2 - b.y * k }; this.render(); }
  zoomBy(f, px = this.board.clientWidth / 2, py = this.board.clientHeight / 2) { const v = this.view, k = Math.min(4, Math.max(.15, v.k * f)); this.view = { k, x: px - (px - v.x) * k / v.k, y: py - (py - v.y) * k / v.k }; this.render(); }
  zoomTo(k) { this.zoomBy(k / this.view.k); }
  point(e) { const r = this.board.getBoundingClientRect(), v = this.view; return { x: (e.clientX - r.left - v.x) / v.k, y: (e.clientY - r.top - v.y) / v.k }; }

  // ---- Input ----
  hit(e) { const id = document.elementFromPoint(e.clientX, e.clientY)?.closest?.('[data-id]')?.dataset.id; if (!id) return null; return id[1] === ':' ? { t: 'c', id, a: [id.slice(2)] } : (([t, ...a]) => ({ t, id, a }))(JSON.parse(id)); }
  finish(from, to) {
    if (!to) return;
    if (this.mode === 'mod' && to.t === 'c') return toast('Drop on the path that you want to moderate.', true);
    if (to.t === 'c') this.connect(from, to.a[0]); else if (to.t === 'p') this.moderate(from, ...to.a);
    else if (to.t === 'i') { const i = this.model.interactions.find((q) => q.name === to.a[0]); if (new Set(i.factors).size === 1) toast('A quadratic effect cannot be moderated in this version.', true); else if (i.factors.includes(from)) toast('This construct is already part of the interaction.', true); else if (i.factors.length > 2) toast('Interactions are limited to three constructs.', true); else this.moderate(from, i.factors[0], i.target, i); }
  }
  events() {
    const el = this.board;
    el.addEventListener('wheel', (e) => { e.preventDefault(); const r = el.getBoundingClientRect(); this.zoomBy(e.deltaY < 0 ? 1.12 : 1 / 1.12, e.clientX - r.left, e.clientY - r.top); }, { passive: false });
    el.addEventListener('pointerdown', (e) => {
      if (e.button === 2) return;
      const o = this.hit(e), p0 = this.point(e), c0 = { x: e.clientX, y: e.clientY }, v0 = { ...this.view };
      const track = (move, up) => { el.setPointerCapture(e.pointerId); const u = (q) => { el.removeEventListener('pointermove', move); el.removeEventListener('pointerup', u); el.removeEventListener('pointercancel', u); up?.(q); }; el.addEventListener('pointermove', move); el.addEventListener('pointerup', u); el.addEventListener('pointercancel', u); };
      if (e.button === 1 || this.readonly || e.altKey) { e.preventDefault(); return track((q) => { this.view = { ...v0, x: v0.x + q.clientX - c0.x, y: v0.y + q.clientY - c0.y }; this.render(); }); }
      if (this.mode === 'lv') { this.addConstruct(p0.x, p0.y); return this.setMode('select'); }
      if (this.mode === 'quad' || this.mode === 'gc') { if (o?.t === 'p') this[this.mode === 'quad' ? 'quadratic' : 'copula'](...o.a); else if (o?.t !== 'i') toast('Click a path between two constructs.'); return; }
      if (this.mode === 'note') { this.setMode('select'); return guard(() => this.note(-1, p0))(); }
      if (this.mode === 'corr') {
        if (!['c', 'x'].includes(o?.t)) return toast('Start on a construct or an indicator.'); const l = s('line', { class: 'md', x1: p0.x, y1: p0.y, x2: p0.x, y2: p0.y, 'pointer-events': 'none' }); this.overlay.replaceChildren(l);
        return track((q) => { const p = this.point(q); l.setAttribute('x2', p.x); l.setAttribute('y2', p.y); }, (q) => { const t = this.hit(q); this.overlay.replaceChildren(); if (t) this.correlate(o, t); });
      }
      if (this.mode === 'connect' || this.mode === 'mod') {
        if (this.start) { const from = this.start; this.start = null; this.overlay.replaceChildren(); return this.finish(from, o); }
        if (o?.t !== 'c') return toast('Start on a construct.');
        const c = this.lv(o.a[0]), l = s('line', { class: 'md', x1: c.x, y1: c.y, x2: p0.x, y2: p0.y, 'pointer-events': 'none' }); this.overlay.replaceChildren(l);
        return track((q) => { const p = this.point(q); l.setAttribute('x2', p.x); l.setAttribute('y2', p.y); }, (q) => { const t = this.hit(q); if (t?.id === o.id) { this.start = o.a[0]; return; } this.overlay.replaceChildren(); this.finish(o.a[0], t); });
      }
      if (o) {
        if (e.shiftKey || e.ctrlKey) { this.sel.has(o.id) ? this.sel.delete(o.id) : this.sel.add(o.id); return this.render(); }
        if (!this.sel.has(o.id)) this.sel = new Set([o.id]);
        this.render(); const before = this.snapshot(), step = settings.snap === false ? 1 : 10; let moved = false; const far = (q) => (moved ||= Math.hypot(q.clientX - c0.x, q.clientY - c0.y) >= 4), done = () => { if (moved && this.snapshot() !== before) { this.undoStack.push(before); this.redoStack = []; this.changed(); } };
        // Dragging an indicator moves the whole block to the side of the construct it is dragged to.
        if (o.t === 'x') { const c = this.lv(o.a[0]); return track((q) => { if (!far(q)) return; const p = this.point(q), dx = p.x - c.x, dy = p.y - c.y, side = Math.abs(dx) > Math.abs(dy) ? (dx > 0 ? 'right' : 'left') : dy > 0 ? 'bottom' : 'top'; if (side !== c.side) { c.side = side; c.sideFixed = true; this.render(); } }, done); }
        if (o.t !== 'c' && o.t !== 'n') return;
        const at = [...this.selected(), ...this.model.comments.filter((_, k) => this.sel.has(JSON.stringify(['n', k])))].map((c) => [c, c.x, c.y]);
        return track((q) => { if (!far(q)) return; const p = this.point(q); for (const [c, x, y] of at) { c.x = Math.round((x + p.x - p0.x) / step) * step; c.y = Math.round((y + p.y - p0.y) / step) * step; } this.render(); }, done);
      }
      if (!e.shiftKey) this.sel.clear(); this.render();
      const b = s('rect', { fill: '#1b64be22', stroke: '#1b64be', 'stroke-width': 1 }); this.overlay.append(b); let box;
      track((q) => { const p = this.point(q); box = { x: Math.min(p.x, p0.x), y: Math.min(p.y, p0.y), w: Math.abs(p.x - p0.x), h: Math.abs(p.y - p0.y) }; for (const [k, w] of [['x', box.x], ['y', box.y], ['width', box.w], ['height', box.h]]) b.setAttribute(k, w); }, () => { b.remove(); if (box) { for (const c of this.model.constructs) if (c.x > box.x && c.x < box.x + box.w && c.y > box.y && c.y < box.y + box.h) this.sel.add(`c:${c.name}`); this.render(); } });
    });
    el.addEventListener('dblclick', (e) => { const o = this.hit(e); if (this.readonly) return; if (!o && this.mode === 'select') { const p = this.point(e); return this.addConstruct(p.x, p.y); } if (o?.t === 'c') guard(() => this.editConstruct(o.a[0]))(); if (o?.t === 'n') guard(() => this.note(o.a[0]))(); });
    el.addEventListener('contextmenu', (e) => { e.preventDefault(); const o = this.hit(e); if (o && !this.readonly) this.context(o, e.clientX, e.clientY); });
    el.addEventListener('focusin', (e) => { const id = e.target.dataset?.id; if (id && !this.sel.has(id) && e.target.matches(':focus-visible')) { this.sel = new Set([id]); this.render(); } });
    el.addEventListener('keydown', (e) => { const c = this.selected(), d = { ArrowLeft: [-5, 0], ArrowRight: [5, 0], ArrowUp: [0, -5], ArrowDown: [0, 5] }[e.key];
      if (d && c.length) { e.preventDefault(); this.edit(() => c.forEach((q) => { q.x += d[0]; q.y += d[1]; })); }
      const only = this.sel.size === 1 && [...this.sel][0]; if (e.key === 'Enter' && only?.startsWith('["n"')) { e.preventDefault(); return guard(() => this.note(JSON.parse(only)[1]))(); }
      if (e.key === 'Enter' && this.mode === 'corr' && (c.length === 1 || only?.startsWith('["x"'))) { e.preventDefault(); const o = c.length === 1 ? { t: 'c', a: [c[0].name] } : { t: 'x', a: JSON.parse(only).slice(1) }; if (this.start) { this.correlate(this.start, o); this.start = null; } else { this.start = o; toast(`Correlating ${o.a.at(-1)}. Move to the partner and press Enter.`); } return; }
      if (e.key === 'Enter' && c.length === 1) { e.preventDefault(); this.mode === 'connect' ? (this.start ? (this.finish(this.start, { t: 'c', a: [c[0].name] }), this.start = null) : (this.start = c[0].name, toast(`Connecting from ${c[0].name}. Move to the target and press Enter.`))) : guard(() => this.editConstruct(c[0].name))(); } });
    el.addEventListener('dragover', (e) => { if (!this.readonly) e.preventDefault(); });
    el.addEventListener('drop', (e) => { e.preventDefault(); let list; try { list = JSON.parse(e.dataTransfer.getData('application/x-indicators')); } catch { return; } const o = this.hit(e), p = this.point(e); if (o?.t === 'c' || o?.t === 'x') this.addIndicators(o.a[0], list); else this.addConstruct(p.x, p.y, list); this.onmode?.(this.mode, true); });
  }
  context(o, x, y) {
    if (!this.sel.has(o.id)) { this.sel = new Set([o.id]); this.render(); }
    const n = o.a[0], c = o.t === 'c' && this.lv(n), del = { label: 'Delete', key: 'Del', action: () => this.remove() };
    if (c) return menu(x, y, [{ label: 'Rename…', key: 'F2', action: () => this.rename(n) }, { label: 'Edit construct…', key: 'Enter', action: () => this.editConstruct(n) }, { label: `Invert measurement model (to ${c.mode === 'A' ? 'formative' : 'reflective'})`, action: () => this.invert(n) }, 'sep', ...['left', 'right', 'top', 'bottom'].map((q) => ({ label: `Indicators ${q}`, action: () => this.setSide(q) })), { label: c.hidden ? 'Show indicators' : 'Hide indicators', action: () => this.edit(() => { c.hidden = !c.hidden; }) }, 'sep', del]);
    if (o.t === 'p') return menu(x, y, [{ label: 'Add or remove quadratic effect', action: () => this.quadratic(...o.a) }, { label: 'Mark or unmark for Gaussian copula', action: () => this.copula(...o.a) }, 'sep', del]);
    if (o.t === 'n') return menu(x, y, [{ label: 'Edit comment…', key: 'Enter', action: () => this.note(n) }, 'sep', del]);
    menu(x, y, [{ ...del, label: o.t === 'x' ? 'Remove indicator' : 'Delete' }]);
  }

  // ---- Export ----
  svgText() { const b = this.bounds(), sel = this.sel; this.sel = new Set(); const e = s('svg', { xmlns: 'http://www.w3.org/2000/svg', viewBox: `${b.x - 15} ${b.y - 15} ${b.w + 30} ${b.h + 30}`, width: b.w + 30, height: b.h + 30 }, s('style', {}, CSS), s('rect', { x: b.x - 15, y: b.y - 15, width: b.w + 30, height: b.h + 30, fill: '#fff' }), s('g', { class: `md0${settings.mono ? ' mono' : ''}` }, this.drawing())); this.sel = sel; return new XMLSerializer().serializeToString(e); }
  async png(scale = 3) { const t = this.svgText(), img = new Image(); img.src = URL.createObjectURL(new Blob([t], { type: 'image/svg+xml' })); await img.decode(); const c = h('canvas', { width: Math.round(img.width * scale), height: Math.round(img.height * scale) }); c.getContext('2d').drawImage(img, 0, 0, c.width, c.height); URL.revokeObjectURL(img.src); return new Promise((ok) => c.toBlob(ok, 'image/png')); }
}
