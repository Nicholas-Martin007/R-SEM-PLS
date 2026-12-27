// Small helpers shared by all views. Text always goes through textContent, never innerHTML.
const TOKEN = document.querySelector('meta[name=token]').content;

function build(el, attrs, kids) {
  for (const [k, v] of Object.entries(attrs || {})) {
    if (v === null || v === undefined || v === false) continue;
    if (k.startsWith('on')) el.addEventListener(k.slice(2), v);
    else if (k === 'value' || k === 'checked' || k === 'selected') el[k] = v;
    else el.setAttribute(k, v === true ? '' : v);
  }
  el.append(...kids.flat(9).filter((c) => c !== null && c !== undefined && c !== false));
  return el;
}
export const h = (tag, attrs, ...kids) => build(document.createElement(tag), attrs, kids);
export const s = (tag, attrs, ...kids) => build(document.createElementNS('http://www.w3.org/2000/svg', tag), attrs, kids);
export const $ = (q) => document.querySelector(q);

export async function api(name, body, raw) {
  const r = await fetch(`/api/${name}`, { method: 'POST', headers: { 'x-token': TOKEN }, body: raw || JSON.stringify(body || {}) })
    .catch(() => { throw new Error('The application server is not responding. Please restart PLS Studio.'); });
  if (name === 'xlsx' && r.ok) return r.blob();
  const v = await r.json();
  if (!r.ok) throw new Error(v.error || 'Request failed.');
  return v;
}

export function toast(text, error) {
  document.querySelectorAll('.toast:not(.error)').forEach((o) => o.remove());
  const t = h('div', { class: `toast${error ? ' error' : ''}` }, text);
  $('#toasts').append(t); setTimeout(() => t.remove(), error ? 9000 : 3500);
}
// Wraps an async action so that failures always reach the user.
export const guard = (fn) => async (...a) => { try { return await fn(...a); } catch (e) { console.error(e); toast(e.message, true); } };

export function dialog(title, body, buttons) {
  return new Promise((resolve) => {
    const d = h('dialog', { 'aria-label': title });
    const close = (v) => { d.close(); d.remove(); resolve(v); };
    const form = h('form', { method: 'dialog', style: 'display:contents', onsubmit: (e) => { e.preventDefault(); const b = buttons.find((x) => x.primary); run(b); } },
      h('header', {}, h('h2', {}, title)), h('div', { class: 'body' }, typeof body === 'function' ? body(close) : body),
      h('footer', {}, buttons.map((b) => h('button', { type: b.primary ? 'submit' : 'button', class: `btn${b.primary ? ' primary' : ''}`, onclick: b.primary ? null : () => run(b) }, b.label))));
    const run = async (b) => { try { const v = b.action ? await b.action() : b.value; if (v !== undefined) close(v); } catch (e) { toast(e.message, true); } };
    d.append(form); d.addEventListener('cancel', (e) => { e.preventDefault(); close(null); });
    document.body.append(d); d.showModal(); d.querySelector('input:not([type=checkbox]),select')?.focus();
  });
}
export function ask(title, label, value = '') {
  const i = h('input', { type: 'text', value, id: 'ask', style: 'width:100%' }); setTimeout(() => i.select());
  return dialog(title, h('div', {}, h('label', { for: 'ask' }, label), i), [{ label: 'Cancel', value: null }, { label: 'OK', primary: true, action: () => i.value.trim() || undefined }]);
}
export const confirmBox = (title, text, yes) => dialog(title, h('p', {}, text), [{ label: 'Cancel', value: false }, { label: yes, primary: true, value: true }]);

let openMenu;
export function closeMenu() { openMenu?.remove(); openMenu = null; document.querySelectorAll('#menubar [aria-expanded]').forEach((b) => b.setAttribute('aria-expanded', false)); }
// entries: { label, key, action, disabled } | 'sep' | { head }
export function menu(x, y, entries) {
  const back = document.activeElement; closeMenu();
  const m = h('div', { class: 'menu', role: 'menu' }, entries.filter(Boolean).map((e) => e === 'sep' ? h('div', { class: 'sep' }) : e.head ? h('div', { class: 'head' }, e.head)
    : h('button', { role: 'menuitem', disabled: e.disabled, title: e.title, onclick: () => { closeMenu(); guard(e.action)(); } }, h('span', {}, e.label), e.key && h('kbd', {}, e.key))));
  document.body.append(m); openMenu = m;
  m.style.left = `${Math.max(4, Math.min(x, innerWidth - m.offsetWidth - 8))}px`; m.style.top = `${Math.max(4, Math.min(y, innerHeight - m.offsetHeight - 8))}px`;
  const list = [...m.querySelectorAll('button:not(:disabled)')]; list[0]?.focus();
  m.addEventListener('keydown', (e) => {
    const i = list.indexOf(document.activeElement);
    if (e.key === 'ArrowDown' || e.key === 'ArrowUp') { e.preventDefault(); list.at((i + (e.key === 'ArrowDown' ? 1 : -1)) % list.length)?.focus(); }
    if (e.key === 'Escape') { closeMenu(); back?.focus(); }
    e.stopPropagation();
  });
}
addEventListener('pointerdown', (e) => { if (openMenu && !openMenu.contains(e.target) && !e.target.closest('#menubar')) closeMenu(); });

export const settings = new Proxy({}, {
  get: (_, k) => { try { return JSON.parse(localStorage.getItem(`pls.${k}`)); } catch { return null; } },
  set: (_, k, v) => { localStorage.setItem(`pls.${k}`, JSON.stringify(v)); return true; },
});
export const fmt = (v, d = settings.decimals ?? 3) => (typeof v !== 'number' ? v ?? '' : v.toFixed(d).replace(/^-(0\.?0*)$/, '$1'));
// One format per column: counts stay whole numbers, everything else gets the same decimals.
export const columnFormat = (vals) => { const n = vals.filter((v) => typeof v === 'number'), whole = n.length && n.every(Number.isInteger) && n.some((v) => Math.abs(v) >= 2); return (v) => (whole && typeof v === 'number' ? String(v) : fmt(v)); };

export function download(name, blob) {
  const a = h('a', { href: URL.createObjectURL(blob), download: name.replace(/[\\/:*?"<>|]/g, '_') });
  document.body.append(a); a.click(); a.remove(); setTimeout(() => URL.revokeObjectURL(a.href), 20000);
}

const P = {
  folder: 'M3 6h6l2 2h10v11H3z', data: 'M4 5h16v14H4zM4 10h16M4 14.5h16M10 5v14', model: 'M10 12 17 6M10 12l7 6|c7,12,3.4|c18.5,5.5,2.7|c18.5,18.5,2.7', report: 'M5 3h10l4 4v14H5zM9 17v-4M12 17V9M15 17v-6',
  plus: 'M12 5v14M5 12h14', back: 'M19 12H5M11 6l-6 6 6 6', save: 'M4 4h13l3 3v13H4zM8 4v5h8V4M8 20v-6h8v6', select: 'M6 3l12 9-5.5 1L9.5 19z', lv: '|c12,12,8', connect: 'M4 20 18 6M11 6h7v7', quad: 'M4 5c3 18 13 18 16 0', gc: 'M17 8.5A6 6 0 1 0 17 15.5M17 15.5V12h-4',
  play: 'M7 4l13 8-13 8z', excel: 'M4 4h16v16H4zM8 8l8 8M16 8l-8 8', html: 'M8 7l-5 5 5 5M16 7l5 5-5 5', compare: 'M4 4h7v16H4zM13 4h7v16h-7z', edit: 'M4 20l1-5L16 4l4 4L9 19z', tag: 'M4 4h8l8 8-8 8-8-8zM8 8h.01', func: 'M14 5c-4-1-4 3-4 6s0 8-4 8M7 11h7', image: 'M4 5h16v14H4zM4 16l5-5 4 4 3-3 4 4', undo: 'M8 6 4 10l4 4M4 10h10a5 5 0 0 1 0 10h-3', redo: 'M16 6l4 4-4 4M20 10H10a5 5 0 0 0 0 10h3', trash: 'M5 7h14M9 7V4h6v3M7 7l1 13h8l1-13', copy: 'M8 8h12v12H8zM4 16V4h12',
};
export const icon = (n) => { const [d, ...c] = P[n].split('|'); return s('svg', { viewBox: '0 0 24 24', fill: 'none', stroke: 'currentColor', 'stroke-width': 1.7, 'stroke-linecap': 'round', 'stroke-linejoin': 'round', 'aria-hidden': 'true' }, d && s('path', { d }), c.map((q) => { const [cx, cy, r] = q.slice(1).split(','); return s('circle', { cx, cy, r }); })); };
