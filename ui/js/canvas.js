// Model canvas: draws constructs, indicators and paths as SVG, and lets the user edit them.
import { h, s, fmt, menu, dialog, ask, toast, guard } from './util.js';

const R = 36, IW = 104, IH = 22, GAP = 27, DIST = 200;
// Fallback colours are used when the drawing is exported as a standalone file.
const CSS = `text{font:12px "Segoe UI",sans-serif;fill:var(--text,#191f28)}
.lv circle{fill:var(--node,#2a72b8);stroke:var(--node-line,#174f86);stroke-width:1.5}.lv .in{fill:#fff;font-weight:600;text-anchor:middle}.lv .nm{font-size:13px;font-weight:600;text-anchor:middle}
.it rect{fill:var(--item,#f9e36c);stroke:var(--item-line,#a8901a)}.it .tx{fill:#191f28;text-anchor:middle}
.ln{stroke:var(--text-2,#55606e);stroke-width:1.4;fill:none}.th{stroke-width:1}.ar{fill:var(--text-2,#55606e)}
.md{stroke:var(--mod,#0a7d62);stroke-width:1.5;stroke-dasharray:6 4;fill:none}.dot{fill:var(--mod,#0a7d62);stroke:var(--panel,#fff);stroke-width:2}.gc{fill:var(--panel,#fff);stroke:var(--mod,#0a7d62);stroke-width:1.5}
.lb{paint-order:stroke;stroke:var(--panel,#fff);stroke-width:4px;stroke-linejoin:round;text-anchor:middle}.sm{font-size:11px}
.sel circle:first-of-type,.sel rect{stroke:#d1480f;stroke-width:3}.sel .ln{stroke:#d1480f;stroke-width:2.5}`;

const OUTER = { loading: 'Outer loadings', weight: 'Outer weights', p: 'P values', t: 'T values', loadp: 'Loadings (p values)', none: 'None' };
const INNER = { coef: 'Path coefficients', coefp: 'Coefficients (p values)', p: 'P values', t: 'T values', total: 'Total effects', f2: 'f-square', none: 'None' };
const INSIDE = { r2: 'R-square', r2adj: 'R-square adjusted', ave: 'AVE', alpha: "Cronbach's alpha", rhoA: 'rho_a', rhoC: 'rho_c', none: 'None' };

export class Canvas {
  constructor(model, { readonly = false, onchange, onmode, results = null, info = {} } = {}) {
    Object.assign(this, { model, readonly, onchange, onmode, results, info, mode: 'select', sel: new Set(), undoStack: [], redoStack: [], view: { x: 0, y: 0, k: 1 } });
    this.show = { inner: 'coef', outer: 'loading', inside: 'r2', width: false };
    this.board = s('svg', { class: 'board', role: 'group', 'aria-label': 'Path model' });
    this.hint = h('div', { class: 'hint' }); this.props = h('div', { class: 'props' });
    const zoom = h('div', { class: 'zoom' }, [['−', .8, 'Zoom out'], ['+', 1.25, 'Zoom in'], ['Fit', 0, 'Fit to window']].map(([t, k, l]) => h('button', { class: 'btn small', 'aria-label': l, onclick: () => (k ? this.zoomBy(k) : this.fit()) }, t)));
    this.el = h('div', { class: 'modelview' }, h('div', { class: 'canvas' }, this.board, this.hint, zoom), this.props);
    this.events(); this.render(); requestAnimationFrame(() => this.model.constructs.length && this.fit());
  }

  // ---- Model helpers ----
  lv(name) { return this.model.constructs.find((c) => c.name === name); }
  snapshot() { return JSON.stringify([this.model.constructs, this.model.paths, this.model.interactions, this.model.copulas]); }
  restore(t) { [this.model.constructs, this.model.paths, this.model.interactions, this.model.copulas] = JSON.parse(t); this.sel.clear(); this.changed(); }
  // Runs one edit with undo support. Results no longer belong to an edited structure, so they are cleared.
  edit(fn, keepResults) {
    if (this.readonly) return;
    const before = this.snapshot(); fn(); if (this.snapshot() === before) return this.render();
    this.undoStack.push(before); if (this.undoStack.length > 100) this.undoStack.shift(); this.redoStack = [];
    if (!keepResults) this.results = null;
    this.changed();
  }
  changed() { this.render(); this.onchange?.(); }
  undo() { if (this.undoStack.length) { this.redoStack.push(this.snapshot()); this.results = null; this.restore(this.undoStack.pop()); } }
  redo() { if (this.redoStack.length) { this.undoStack.push(this.snapshot()); this.results = null; this.restore(this.redoStack.pop()); } }
  uniqueName(base) { const used = new Set([...this.model.constructs, ...this.model.interactions].map((c) => c.name)); let n = base, k = 2; while (used.has(n)) n = `${base} ${k++}`; return n; }
  setMode(m) { this.mode = m; this.start = null; this.board.style.cursor = { select: '', lv: 'copy' }[m] ?? 'crosshair'; this.onmode?.(m); this.render(); }

  addConstruct(x, y, indicators = []) {
    const prefix = indicators.length ? indicators[0].replace(/[\s_.-]*\d+$/, '') : '';
    const name = this.uniqueName(prefix && prefix.length <= 20 ? prefix.toUpperCase() : 'Construct');
    this.edit(() => { this.model.constructs.push({ name, mode: 'A', x: Math.round(x), y: Math.round(y), side: 'left', indicators: [...indicators] }); this.sel = new Set([`c:${name}`]); });
    guard(() => this.rename(name))();
  }
  addIndicators(name, list) { this.edit(() => { const c = this.lv(name); c.indicators.push(...list.filter((i) => !c.indicators.includes(i))); }); }
  async rename(name) {
    const v = await ask('Name the construct', 'Construct name', name); if (!v || v === name) return;
    if (v !== this.uniqueName(v)) return toast(`"${v}" is already used.`, true);
    this.edit(() => { const f = (n) => (n === name ? v : n); this.lv(name).name = v; this.model.paths = this.model.paths.map((p) => p.map(f)); this.model.copulas = this.model.copulas.map((p) => p.map(f));
      for (const i of this.model.interactions) { i.factors = i.factors.map(f); i.target = f(i.target); if (!/^QE/.test(i.name)) i.name = [...i.factors.slice(1), i.factors[0]].join(' x '); else i.name = `QE (${i.factors[0]})`; }
      this.sel = new Set([`c:${v}`]); });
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
  remove() {
    if (!this.sel.size) return;
    this.edit(() => { const m = this.model; for (const id of this.sel) { const [t, ...r] = JSON.parse(id[1] === ':' ? JSON.stringify([id[0], id.slice(2)]) : id);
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
      else { const v = Math.round(l.reduce((t, c) => t + c[b], 0) / l.length); l.forEach((c) => { c[b] = v; }); } }, true);
  }
  setSide(side) { const l = this.selected(); if (!l.length) return toast('Select a construct first.'); this.edit(() => l.forEach((c) => { c.side = side; c.sideFixed = true; }), true); }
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
    return { x: c.x + d * DIST, y: c.y + o * GAP }; }
  segment(a, b, ra = R, rb = R + 2) { const d = Math.hypot(b.x - a.x, b.y - a.y) || 1, ux = (b.x - a.x) / d, uy = (b.y - a.y) / d; return { x1: a.x + ux * ra, y1: a.y + uy * ra, x2: b.x - ux * rb, y2: b.y - uy * rb }; }
  itemSegment(c, p) { const side = c.side === 'left' || c.side === 'right', q = side ? { x: p.x + (c.x > p.x ? 1 : -1) * IW / 2, y: p.y } : { x: p.x, y: p.y + (c.y > p.y ? 1 : -1) * IH / 2 }; const g = this.segment(c, q, R, 0); return c.mode === 'A' ? g : this.segment(q, c, 0, R); }
  anchor(i) { const [a, b] = [this.lv(i.factors[0]), this.lv(i.target)]; const same = this.model.interactions.filter((q) => q.target === i.target && q.factors[0] === i.factors[0]); const t = .6 + .12 * same.indexOf(i), g = this.segment(a, b); return { x: g.x1 + (g.x2 - g.x1) * t, y: g.y1 + (g.y2 - g.y1) * t }; }

  // ---- Drawing ----
  value(o, kind) {
    if (!o || kind === 'none') return '';
    if (kind === 'coefp') return `${fmt(o.coef)}${o.p != null ? ` (${fmt(o.p)})` : ''}`;
    if (kind === 'loadp') return `${fmt(o.loading)}${o.p != null ? ` (${fmt(o.p)})` : ''}`;
    return o[kind] != null ? fmt(o[kind]) : '';
  }
  drawing() {
    const m = this.model, res = this.results, on = (id) => (this.sel.has(id) ? ' sel' : ''), at = (t, k) => ({ x: t.x1 + (t.x2 - t.x1) * k, y: t.y1 + (t.y2 - t.y1) * k });
    const pathRes = (a, b) => res?.paths.find((p) => p.from === a && p.to === b), top = Math.max(.01, ...(res?.paths || []).map((p) => Math.abs(p.coef)));
    const cut = (t, n) => (t.length > n ? `${t.slice(0, n - 1)}…` : t), marker = 'url(#arrow)';
    return [
      m.constructs.filter((c) => !c.hidden).map((c) => c.indicators.map((name, i) => { const p = this.itemPos(c, i), g = this.itemSegment(c, p), r = res?.items.find((q) => q.construct === c.name && q.item === name), q = at(g, c.mode === 'A' ? .62 : .38), id = JSON.stringify(['x', c.name, name]);
        return s('g', { class: `it${on(id)}`, 'data-id': id }, s('line', { class: 'ln th', ...g, 'marker-end': marker }), s('rect', { x: p.x - IW / 2, y: p.y - IH / 2, width: IW, height: IH, rx: 2 }), s('text', { class: 'tx', x: p.x, y: p.y + 4 }, cut(name, 15)), s('title', {}, this.info[name] || name), r && s('text', { class: 'lb sm', x: q.x, y: q.y + 4 }, this.value(r, this.show.outer))); })),
      m.paths.map(([a, b]) => { const A = this.lv(a), B = this.lv(b); if (!A || !B) return null; const g = this.segment(A, B), r = pathRes(a, b), q = at(g, .4), id = JSON.stringify(['p', a, b]);
        return s('g', { class: `pt${on(id)}`, 'data-id': id, tabindex: this.readonly ? null : 0, 'aria-label': `Path from ${a} to ${b}` }, s('line', { ...g, stroke: 'transparent', 'stroke-width': 14 }), s('line', { class: 'ln', ...g, 'marker-end': marker, style: this.show.width && r ? `stroke-width:${1 + 5 * Math.abs(r.coef) / top}` : null }),
          m.copulas.some((p) => p[0] === a && p[1] === b) && (() => { const z = at(g, .2); return [s('circle', { class: 'gc', cx: z.x, cy: z.y, r: 11 }), s('text', { class: 'sm', x: z.x, y: z.y + 4, 'text-anchor': 'middle' }, 'GC')]; })(), r && s('text', { class: 'lb', x: q.x, y: q.y - 3 }, this.value(r, this.show.inner))); }),
      m.interactions.map((i) => { if (!this.lv(i.factors[0]) || !this.lv(i.target)) return null; const p = this.anchor(i), mod = this.lv(i.factors.at(-1)), quad = new Set(i.factors).size === 1, id = JSON.stringify(['i', i.name]), r = pathRes(i.name, i.target), g = !quad && mod && this.segment(mod, p, R, 6);
        return s('g', { class: `in${on(id)}`, 'data-id': id, tabindex: this.readonly ? null : 0, 'aria-label': `Interaction ${i.name} on ${i.target}` }, g && s('line', { class: 'md', ...g }), s('circle', { class: 'dot', cx: p.x, cy: p.y, r: 8 }), s('title', {}, i.name), quad && s('text', { class: 'lb sm', x: p.x, y: p.y + 21 }, 'QE'), r && s('text', { class: 'lb', x: g ? (g.x1 + g.x2) / 2 : p.x, y: g ? (g.y1 + g.y2) / 2 : p.y - 13 }, this.value(r, this.show.inner))); }),
      m.constructs.map((c) => { const r = res?.constructs.find((q) => q.name === c.name), below = c.side !== 'bottom' || c.hidden;
        return s('g', { class: `lv${on(`c:${c.name}`)}`, 'data-id': `c:${c.name}`, tabindex: this.readonly ? null : 0, 'aria-label': `Construct ${c.name}, ${c.mode === 'A' ? 'reflective' : 'formative'}, ${c.indicators.length} indicators` }, s('circle', { cx: c.x, cy: c.y, r: R }), r && s('text', { class: 'in', x: c.x, y: c.y + 4 }, this.value(r, this.show.inside)), s('text', { class: 'nm lb', x: c.x, y: below ? c.y + R + 16 : c.y - R - 7 }, c.name), !c.indicators.length && !this.readonly && s('text', { class: 'in', x: c.x, y: c.y + 4 }, 'empty')); }),
    ];
  }
  defs() { return s('defs', {}, s('marker', { id: 'arrow', viewBox: '0 0 10 10', refX: 9, refY: 5, markerWidth: 9, markerHeight: 9, orient: 'auto', markerUnits: 'userSpaceOnUse' }, s('path', { class: 'ar', d: 'M0 0 10 5 0 10z' }))); }
  render() {
    const focus = document.activeElement?.closest?.('.board') === this.board ? document.activeElement.dataset.id : null, v = this.view;
    this.layer = s('g', { transform: `translate(${v.x} ${v.y}) scale(${v.k})` }, this.drawing()); this.overlay = s('g', { transform: `translate(${v.x} ${v.y}) scale(${v.k})` });
    this.board.replaceChildren(s('style', {}, CSS), this.defs(), this.layer, this.overlay);
    if (focus) [...this.layer.querySelectorAll('[data-id]')].find((e) => e.dataset.id === focus)?.focus();
    this.hint.replaceChildren(...(this.model.constructs.length || this.readonly ? [] : [h('div', {}, h('h2', {}, 'Start your model'), h('p', {}, 'Select indicators on the left and drag them here to create a construct.'), h('p', {}, 'Then choose Connect and drag from one construct to another.'))]));
    this.renderProps();
  }
  renderProps() {
    const pick = (label, key, opts) => { const id = `show-${key}-${this.readonly}`; return [h('label', { for: id }, label), h('select', { id, disabled: !this.results, onchange: (e) => { this.show[key] = e.target.value; this.render(); } }, Object.entries(opts).map(([v, t]) => h('option', { value: v, selected: this.show[key] === v }, t)))]; };
    const b = (t, fn, l) => h('button', { class: 'btn', title: l, 'aria-label': l, onclick: fn }, t);
    this.props.replaceChildren(...[h('h3', {}, 'Results shown'), !this.results && h('small', { class: 'muted' }, 'Run a calculation to see values on the model.'), pick('Inner model', 'inner', INNER), pick('Outer model', 'outer', OUTER), pick('Constructs', 'inside', INSIDE),
      h('label', { class: 'row', style: 'font-weight:400' }, h('input', { type: 'checkbox', checked: this.show.width, disabled: !this.results, onchange: (e) => { this.show.width = e.target.checked; this.render(); } }), 'Highlight strong paths'),
      !this.readonly && [h('h3', { style: 'margin-top:12px' }, 'Indicator position'), h('div', { class: 'grid' }, ['left', 'right', 'top', 'bottom'].map((q) => b(q[0].toUpperCase() + q.slice(1), () => this.setSide(q), `Place indicators ${q}`))),
        h('h3', { style: 'margin-top:12px' }, 'Align constructs'), h('div', { class: 'grid' }, b('Same row', () => this.align('h'), 'Align in one row'), b('Same column', () => this.align('v'), 'Align in one column'), b('Spread →', () => this.align('dh'), 'Distribute horizontally'), b('Spread ↓', () => this.align('dv'), 'Distribute vertically')),
        h('small', { class: 'muted', style: 'margin-top:12px' }, 'Shift-click selects several. Double-click edits. Right-click shows more actions. To moderate, connect a construct to a path.')]].flat(9).filter(Boolean));
  }

  // ---- View ----
  bounds() { const xs = [], ys = []; for (const c of this.model.constructs) { xs.push(c.x - 60, c.x + 60); ys.push(c.y - 58, c.y + 60); if (!c.hidden) c.indicators.forEach((_, i) => { const p = this.itemPos(c, i); xs.push(p.x - IW / 2 - 6, p.x + IW / 2 + 6); ys.push(p.y - 18, p.y + 18); }); } return xs.length ? { x: Math.min(...xs), y: Math.min(...ys), w: Math.max(...xs) - Math.min(...xs), h: Math.max(...ys) - Math.min(...ys) } : { x: 0, y: 0, w: 800, h: 600 }; }
  fit() { const b = this.bounds(), W = this.board.clientWidth || 900, H = this.board.clientHeight || 600, k = Math.min(1.3, (W - 40) / b.w, (H - 40) / b.h); this.view = { k, x: (W - b.w * k) / 2 - b.x * k, y: (H - b.h * k) / 2 - b.y * k }; this.render(); }
  zoomBy(f, px = this.board.clientWidth / 2, py = this.board.clientHeight / 2) { const v = this.view, k = Math.min(4, Math.max(.15, v.k * f)); this.view = { k, x: px - (px - v.x) * k / v.k, y: py - (py - v.y) * k / v.k }; this.render(); }
  point(e) { const r = this.board.getBoundingClientRect(), v = this.view; return { x: (e.clientX - r.left - v.x) / v.k, y: (e.clientY - r.top - v.y) / v.k }; }

  // ---- Input ----
  hit(e) { const id = document.elementFromPoint(e.clientX, e.clientY)?.closest?.('[data-id]')?.dataset.id; if (!id) return null; return id[1] === ':' ? { t: 'c', id, a: [id.slice(2)] } : (([t, ...a]) => ({ t, id, a }))(JSON.parse(id)); }
  finish(from, to) {
    if (!to) return;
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
      if (this.mode === 'connect') {
        if (this.start) { const from = this.start; this.start = null; this.overlay.replaceChildren(); return this.finish(from, o); }
        if (o?.t !== 'c') return toast('Start on a construct.');
        const c = this.lv(o.a[0]), l = s('line', { class: 'md', x1: c.x, y1: c.y, x2: p0.x, y2: p0.y, 'pointer-events': 'none' }); this.overlay.replaceChildren(l);
        return track((q) => { const p = this.point(q); l.setAttribute('x2', p.x); l.setAttribute('y2', p.y); }, (q) => { const t = this.hit(q); if (t?.id === o.id) { this.start = o.a[0]; return; } this.overlay.replaceChildren(); this.finish(o.a[0], t); });
      }
      if (o) {
        if (e.shiftKey || e.ctrlKey) { this.sel.has(o.id) ? this.sel.delete(o.id) : this.sel.add(o.id); return this.render(); }
        if (!this.sel.has(o.id)) this.sel = new Set([o.id]);
        this.render(); if (o.t !== 'c') return;
        const at = this.selected().map((c) => [c, c.x, c.y]), before = this.snapshot(); let moved = false;
        return track((q) => { const p = this.point(q); if (!moved && Math.hypot(q.clientX - c0.x, q.clientY - c0.y) < 4) return; moved = true; for (const [c, x, y] of at) { c.x = Math.round((x + p.x - p0.x) / 5) * 5; c.y = Math.round((y + p.y - p0.y) / 5) * 5; } this.render(); }, () => { if (moved) { this.undoStack.push(before); this.redoStack = []; this.changed(); } });
      }
      if (!e.shiftKey) this.sel.clear(); this.render();
      const b = s('rect', { fill: '#1b64be22', stroke: '#1b64be', 'stroke-width': 1 }); this.overlay.append(b); let box;
      track((q) => { const p = this.point(q); box = { x: Math.min(p.x, p0.x), y: Math.min(p.y, p0.y), w: Math.abs(p.x - p0.x), h: Math.abs(p.y - p0.y) }; for (const [k, w] of [['x', box.x], ['y', box.y], ['width', box.w], ['height', box.h]]) b.setAttribute(k, w); }, () => { b.remove(); if (box) { for (const c of this.model.constructs) if (c.x > box.x && c.x < box.x + box.w && c.y > box.y && c.y < box.y + box.h) this.sel.add(`c:${c.name}`); this.render(); } });
    });
    el.addEventListener('dblclick', (e) => { const o = this.hit(e); if (o?.t === 'c' && !this.readonly) guard(() => this.editConstruct(o.a[0]))(); });
    el.addEventListener('contextmenu', (e) => { e.preventDefault(); const o = this.hit(e); if (o && !this.readonly) this.context(o, e.clientX, e.clientY); });
    el.addEventListener('focusin', (e) => { const id = e.target.dataset?.id; if (id && !this.sel.has(id) && e.target.matches(':focus-visible')) { this.sel = new Set([id]); this.render(); } });
    el.addEventListener('keydown', (e) => { const c = this.selected(), d = { ArrowLeft: [-5, 0], ArrowRight: [5, 0], ArrowUp: [0, -5], ArrowDown: [0, 5] }[e.key];
      if (d && c.length) { e.preventDefault(); this.edit(() => c.forEach((q) => { q.x += d[0]; q.y += d[1]; }), true); }
      if (e.key === 'Enter' && c.length === 1) { e.preventDefault(); this.mode === 'connect' ? (this.start ? (this.finish(this.start, { t: 'c', a: [c[0].name] }), this.start = null) : (this.start = c[0].name, toast(`Connecting from ${c[0].name}. Move to the target and press Enter.`))) : guard(() => this.editConstruct(c[0].name))(); } });
    el.addEventListener('dragover', (e) => { if (!this.readonly) e.preventDefault(); });
    el.addEventListener('drop', (e) => { e.preventDefault(); let list; try { list = JSON.parse(e.dataTransfer.getData('application/x-indicators')); } catch { return; } const o = this.hit(e), p = this.point(e); if (o?.t === 'c' || o?.t === 'x') this.addIndicators(o.a[0], list); else this.addConstruct(p.x, p.y, list); this.onmode?.(this.mode, true); });
  }
  context(o, x, y) {
    if (!this.sel.has(o.id)) { this.sel = new Set([o.id]); this.render(); }
    const n = o.a[0], c = o.t === 'c' && this.lv(n), del = { label: 'Delete', key: 'Del', action: () => this.remove() };
    if (c) return menu(x, y, [{ label: 'Rename…', key: 'F2', action: () => this.rename(n) }, { label: 'Edit construct…', key: 'Enter', action: () => this.editConstruct(n) }, { label: `Invert measurement model (to ${c.mode === 'A' ? 'formative' : 'reflective'})`, action: () => this.invert(n) }, 'sep', ...['left', 'right', 'top', 'bottom'].map((q) => ({ label: `Indicators ${q}`, action: () => this.setSide(q) })), { label: c.hidden ? 'Show indicators' : 'Hide indicators', action: () => this.edit(() => { c.hidden = !c.hidden; }, true) }, 'sep', del]);
    if (o.t === 'p') return menu(x, y, [{ label: 'Add or remove quadratic effect', action: () => this.quadratic(...o.a) }, { label: 'Mark or unmark for Gaussian copula', action: () => this.copula(...o.a) }, 'sep', del]);
    menu(x, y, [{ ...del, label: o.t === 'x' ? 'Remove indicator' : 'Delete' }]);
  }

  // ---- Export ----
  svgText() { const b = this.bounds(), sel = this.sel; this.sel = new Set(); const e = s('svg', { xmlns: 'http://www.w3.org/2000/svg', viewBox: `${b.x - 15} ${b.y - 15} ${b.w + 30} ${b.h + 30}`, width: b.w + 30, height: b.h + 30 }, s('style', {}, CSS), this.defs(), s('rect', { x: b.x - 15, y: b.y - 15, width: b.w + 30, height: b.h + 30, fill: '#fff' }), this.drawing()); this.sel = sel; return new XMLSerializer().serializeToString(e); }
  async png(scale = 3) { const t = this.svgText(), img = new Image(); img.src = URL.createObjectURL(new Blob([t], { type: 'image/svg+xml' })); await img.decode(); const c = h('canvas', { width: Math.round(img.width * scale), height: Math.round(img.height * scale) }); c.getContext('2d').drawImage(img, 0, 0, c.width, c.height); URL.revokeObjectURL(img.src); return new Promise((ok) => c.toBlob(ok, 'image/png')); }
}
