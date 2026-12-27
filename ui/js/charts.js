// Report charts. Every chart sits next to its table, so no value is available by hover only.
import { h, s, fmt, columnFormat } from './util.js';

const tip = h('div', { id: 'tip', hidden: true }); document.body.append(tip);
function showTip(e, title, lines) {
  tip.replaceChildren(h('b', {}, title), ...lines.map((l) => h('div', {}, l))); tip.hidden = false;
  const r = e.target.getBoundingClientRect(), x = e.clientX || r.right, y = e.clientY || r.top;
  tip.style.left = `${Math.min(x + 14, innerWidth - tip.offsetWidth - 8)}px`; tip.style.top = `${Math.min(y + 14, innerHeight - tip.offsetHeight - 8)}px`;
}
const hideTip = () => { tip.hidden = true; };
const hover = (title, lines) => ({ tabindex: 0, 'aria-label': `${title}: ${lines.join(', ')}`, onpointermove: (e) => showTip(e, title, lines), onfocus: (e) => showTip(e, title, lines), onpointerleave: hideTip, onblur: hideTip });

function ticks(lo, hi, n = 5) {
  if (hi - lo < 1e-12) { lo -= .5; hi += .5; }
  const raw = (hi - lo) / n, p = 10 ** Math.floor(Math.log10(raw)), step = [1, 2, 2.5, 5, 10].map((k) => k * p).find((k) => k >= raw - 1e-12);
  const out = []; for (let v = Math.floor(lo / step + 1e-9) * step; v < hi + step * .999; v += step) out.push(+v.toFixed(10)); return out;
}
const short = (t, n = 34) => (t.length > n ? `${t.slice(0, n - 1)}…` : t);
const tick = (v) => String(+v.toFixed(4));

function bar({ labels, values, line, name }) {
  const pad = Math.min(250, 20 + 6.8 * Math.max(...labels.map((l) => short(l).length))), W = 780, top = line ? 18 : 0, H = labels.length * 32 + 42 + top, F = columnFormat(values);
  const t = ticks(Math.min(0, ...values), Math.max(0, line || 0, ...values)), x = (v) => pad + (v - t[0]) / (t.at(-1) - t[0]) * (W - pad - 60);
  return s('svg', { width: W, height: H, role: 'img', 'aria-label': `Bar chart: ${name}` },
    t.map((v) => [s('line', { class: v === 0 ? 'axis' : 'g', x1: x(v), x2: x(v), y1: 6 + top, y2: H - 28 }), s('text', { x: x(v), y: H - 10, 'text-anchor': 'middle' }, tick(v))]),
    labels.map((l, i) => {
      const y = 12 + top + i * 32, v = values[i], a = x(0), b = x(v), r = Math.min(4, Math.abs(b - a)), d = v < 0 ? -1 : 1;
      return s('g', hover(F(v), line ? [l, `Threshold ${line}`] : [l]), s('rect', { x: 0, y: y - 6, width: W, height: 32, fill: 'transparent' }), s('text', { class: 'v', x: pad - 8, y: y + 14, 'text-anchor': 'end' }, short(l)),
        s('path', { fill: 'var(--series-1)', d: `M${a} ${y}H${b - d * r}Q${b} ${y} ${b} ${y + r}V${y + 20 - r}Q${b} ${y + 20} ${b - d * r} ${y + 20}H${a}Z` }), s('text', { class: 'v', x: b + d * 6, y: y + 14, 'text-anchor': v < 0 ? 'end' : 'start' }, F(v)));
    }),
    line && [s('line', { x1: x(line), x2: x(line), y1: 6 + top, y2: H - 28, stroke: 'var(--text-2)', 'stroke-width': 1.5, 'stroke-dasharray': '6 4' }), s('text', { x: x(line), y: 14, 'text-anchor': 'middle' }, `Threshold ${line}`)]);
}

function frame(xs, ys, W, H, xlab, ylab, flatX) {
  const L = 62, B = 46, tx = ticks(Math.min(...xs), Math.max(...xs)), ty = ticks(Math.min(...ys), Math.max(...ys));
  const x = (v) => L + (v - tx[0]) / (tx.at(-1) - tx[0]) * (W - L - 24), y = (v) => H - B - (v - ty[0]) / (ty.at(-1) - ty[0]) * (H - B - 14);
  const g = [ty.map((v) => [s('line', { class: 'g', x1: L, x2: W - 24, y1: y(v), y2: y(v) }), s('text', { x: L - 8, y: y(v) + 4, 'text-anchor': 'end' }, tick(v))]),
    (flatX || tx).map((v) => s('text', { x: x(v), y: H - B + 18, 'text-anchor': 'middle' }, tick(v))), s('line', { class: 'axis', x1: L, x2: W - 24, y1: y(ty[0]), y2: y(ty[0]) }),
    s('text', { x: (L + W) / 2, y: H - 6, 'text-anchor': 'middle' }, xlab), s('text', { transform: `translate(14 ${(H - B) / 2}) rotate(-90)`, 'text-anchor': 'middle' }, ylab)];
  return { x, y, g, L, B, tx, ty };
}

function lines({ x: xs, series, xlab, ylab, name }) {
  const W = 680, H = 400, f = frame(xs, series.flatMap((q) => q.y), W, H, xlab, ylab, xs.length <= 12 ? xs : null), cross = s('line', { class: 'axis', y1: 14, y2: H - f.B, visibility: 'hidden' });
  const at = (e) => { const r = e.currentTarget.getBoundingClientRect(), px = e.clientX - r.left + f.L; let k = 0; xs.forEach((v, i) => { if (Math.abs(f.x(v) - px) < Math.abs(f.x(xs[k]) - px)) k = i; });
    cross.setAttribute('x1', f.x(xs[k])); cross.setAttribute('x2', f.x(xs[k])); cross.setAttribute('visibility', 'visible'); showTip(e, `${xlab}: ${fmt(xs[k])}`, series.map((q) => `${fmt(q.y[k])}  ${q.name}`)); };
  return [series.length > 1 && h('div', { class: 'legend' }, series.map((q, i) => h('span', {}, h('i', { style: `border-color:var(--series-${i + 1})` }), q.name))),
    s('svg', { width: W, height: H, role: 'img', 'aria-label': `Line chart: ${name}` }, f.g, cross,
      series.map((q, i) => [s('polyline', { fill: 'none', stroke: `var(--series-${i + 1})`, 'stroke-width': 2, 'stroke-linejoin': 'round', points: q.y.map((v, k) => `${f.x(xs[k])},${f.y(v)}`).join(' ') }),
        xs.length <= 12 && q.y.map((v, k) => s('circle', { cx: f.x(xs[k]), cy: f.y(v), r: 4.5, fill: `var(--series-${i + 1})`, stroke: 'var(--panel)', 'stroke-width': 2 }))]),
      s('rect', { x: f.L, y: 0, width: W - f.L - 24, height: H - f.B, fill: 'transparent', onpointermove: at, onpointerleave: () => { hideTip(); cross.setAttribute('visibility', 'hidden'); } }))];
}

function scatter({ x: xs, y: ys, labels, xlab, ylab, means, step, line, name }) {
  const W = 720, H = 460, f = frame(xs, ys, W, H, xlab, ylab), avg = (v) => v.reduce((a, b) => a + b, 0) / v.length, dash = { stroke: 'var(--text-2)', 'stroke-width': 1.5, 'stroke-dasharray': '6 4' };
  const y2 = f.ty.at(-1), ceil = line && ((v) => line.a + line.b * v), xa = line && Math.max(f.tx[0], (f.ty[0] - line.a) / line.b), xb = line && Math.min(f.tx.at(-1), (y2 - line.a) / line.b);
  return [(step || line) && h('div', { class: 'legend' }, step && h('span', {}, h('i', { style: 'border-color:var(--series-2)' }), 'CE-FDH ceiling'), line && h('span', {}, h('i', { style: 'border-color:var(--series-3)' }), 'CR-FDH ceiling')),
    s('svg', { width: W, height: H, role: 'img', 'aria-label': `Scatter plot: ${name}` }, f.g,
      means && [s('line', { ...dash, x1: f.x(avg(xs)), x2: f.x(avg(xs)), y1: 14, y2: H - f.B }), s('line', { ...dash, x1: f.L, x2: W - 24, y1: f.y(avg(ys)), y2: f.y(avg(ys)) }), s('text', { x: W - 26, y: f.y(avg(ys)) - 5, 'text-anchor': 'end' }, `Mean ${fmt(avg(ys))}`)],
      xs.map((v, i) => s('g', labels ? hover(labels[i], [`${xlab}: ${fmt(v)}`, `${ylab}: ${fmt(ys[i])}`]) : { onpointermove: (e) => showTip(e, `Case ${i + 1}`, [`${xlab}: ${fmt(v)}`, `${ylab}: ${fmt(ys[i])}`]), onpointerleave: hideTip },
        s('circle', { cx: f.x(v), cy: f.y(ys[i]), r: labels ? 12 : 6, fill: 'transparent' }), s('circle', { cx: f.x(v), cy: f.y(ys[i]), r: labels ? 5 : 3.5, fill: 'var(--series-1)', 'fill-opacity': labels ? 1 : .55, stroke: 'var(--panel)', 'stroke-width': labels ? 2 : .5 }),
        labels && labels.length <= 15 && s('text', { class: 'v', x: f.x(v) + (f.x(v) > W - 130 ? -10 : 10), y: f.y(ys[i]) + 4, 'text-anchor': f.x(v) > W - 130 ? 'end' : 'start' }, short(labels[i], 20)))),
      step && s('path', { fill: 'none', stroke: 'var(--series-2)', 'stroke-width': 2, d: step.x.map((v, i) => (i ? `H${f.x(v)}V${f.y(step.y[i])}` : `M${f.x(v)} ${f.y(step.y[i])}`)).join('') }),
      line && xb > xa && s('line', { stroke: 'var(--series-3)', 'stroke-width': 2, x1: f.x(xa), x2: f.x(xb), y1: f.y(ceil(xa)), y2: f.y(ceil(xb)) }))];
}

function hist({ items, name }) {
  const box = h('div'), pick = h('select', { 'aria-label': 'Parameter', onchange: () => draw(items[pick.selectedIndex]) }, items.map((i) => h('option', {}, i.name)));
  function draw({ name: n, mids, counts }) {
    const W = 680, H = 360, w = mids.length > 1 ? mids[1] - mids[0] : .1, f = frame([mids[0] - w / 2, mids.at(-1) + w / 2], [0, ...counts], W, H, n, 'Frequency');
    box.replaceChildren(s('svg', { width: W, height: H, role: 'img', 'aria-label': `Histogram: ${n}` }, f.g, mids.map((m, i) => { const a = f.x(m - w / 2) + 1, b = f.x(m + w / 2) - 1, t = f.y(counts[i]);
      return s('g', { onpointermove: (e) => showTip(e, String(counts[i]), [`${tick(m - w / 2)} to ${tick(m + w / 2)}`]), onpointerleave: hideTip }, s('rect', { x: a, y: 14, width: Math.max(b - a, 1), height: H - f.B - 14, fill: 'transparent' }), s('rect', { x: a, y: t, width: Math.max(b - a, 1), height: Math.max(H - f.B - t, 0), rx: 2, fill: 'var(--series-1)' })); })));
  }
  draw(items[0]); return [h('div', { class: 'row', style: 'margin-bottom:8px' }, pick), box];
}

export const drawChart = (c) => h('div', { class: 'chart' }, { bar: (q) => bar(q), line: lines, scatter, hist }[c.type](c));
