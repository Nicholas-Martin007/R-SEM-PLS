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

// A button with link: true sits on the left as a text link. intro is a sentence under the title.
export function dialog(title, body, buttons, intro) {
  return new Promise((resolve) => {
    const d = h('dialog', { 'aria-label': title });
    const close = (v) => { d.close(); d.remove(); resolve(v); };
    const form = h('form', { method: 'dialog', style: 'display:contents', onsubmit: (e) => { e.preventDefault(); const b = buttons.find((x) => x.primary); run(b); } },
      h('header', {}, h('h2', {}, title), intro && h('p', {}, intro)), h('div', { class: 'body' }, typeof body === 'function' ? body(close) : body),
      h('footer', {}, buttons.map((b) => h('button', { type: b.primary ? 'submit' : 'button', class: b.link ? 'link' : `btn${b.primary ? ' primary' : ''}`, onclick: b.primary ? null : () => run(b) }, b.label))));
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
    : h('button', { role: e.on === undefined ? 'menuitem' : 'menuitemradio', 'aria-checked': e.on === undefined ? null : String(e.on), disabled: e.disabled, title: e.title, onclick: () => { closeMenu(); guard(e.action)(); } }, h('span', {}, `${e.on === undefined ? '' : e.on ? '✓ ' : '\u2003 '}${e.label}`), e.key && h('kbd', {}, e.key))));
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
  plus: 'M12 5v14M5 12h14', back: 'M19 12H5M11 6l-6 6 6 6', save: 'M4 4h13l3 3v13H4zM8 4v5h8V4M8 20v-6h8v6', select: 'M6 3l12 9-5.5 1L9.5 19z', lv: '|c12,12,7', connect: 'M4 20 18 6M11 6h7v7', quad: 'M4 5c3 18 13 18 16 0', gc: 'M17 8.5A6 6 0 1 0 17 15.5M17 15.5V12h-4',
  play: 'M7 4l13 8-13 8z', excel: 'M4 4h16v16H4zM8 8l8 8M16 8l-8 8', html: 'M8 7l-5 5 5 5M16 7l5 5-5 5', compare: 'M4 4h7v16H4zM13 4h7v16h-7z', edit: 'M4 20l1-5L16 4l4 4L9 19z', tag: 'M4 4h8l8 8-8 8-8-8zM8 8h.01', func: 'M14 5c-4-1-4 3-4 6s0 8-4 8M7 11h7', image: 'M4 5h16v14H4zM4 16l5-5 4 4 3-3 4 4', undo: 'M8 6 4 10l4 4M4 10h10a5 5 0 0 1 0 10h-3', redo: 'M16 6l4 4-4 4M20 10H10a5 5 0 0 0 0 10h3', note: 'M4 5h16v11H11l-5 4v-4H4zM8 9.5h8M8 12.5h5', corr: 'M3 12h18M7 8l-4 4 4 4M17 8l4 4-4 4', mod: 'M3 18h14M14 15l4 3-4 3M9 4v10M6 11l3 3 3-3', convert: 'M6 3h8l5 5v13H6zM14 3v5h5', gear: 'M12 2.8v3M12 18.2v3M2.8 12h3M18.2 12h3M5.5 5.5l2.1 2.1M16.4 16.4l2.1 2.1M5.5 18.5l2.1-2.1M16.4 7.6l2.1-2.1|c12,12,5.6|c12,12,2', db: 'M5 6c0-1.7 3-3 7-3s7 1.3 7 3-3 3-7 3-7-1.3-7-3zM5 6v12c0 1.7 3 3 7 3s7-1.3 7-3V6M5 10c0 1.7 3 3 7 3s7-1.3 7-3M5 14c0 1.7 3 3 7 3s7-1.3 7-3',
  drop: 'M12 3c4 5 6 8 6 11a6 6 0 0 1-12 0c0-3 2-6 6-11zM9 14a3 3 0 0 0 3 3', ink: 'M12 3c4 5 6 8 6 11a6 6 0 0 1-12 0c0-3 2-6 6-11zM12 3v17M14 8v11M16 11v7', wand: 'M4 20 15 9M13 7l4 4M18 3v4M16 5h4M7 4v3M5.5 5.5h3M19 14v3M17.5 15.5h3', invert: 'M4 8h13M14 5l3 3-3 3M20 16H7M10 13l-3 3 3 3', marquee: 'M4 7V4h3M10 4h4M17 4h3v3M20 10v4M20 17v3h-3M14 20h-4M7 20H4v-3M4 14v-4', fit: 'M9 4H4v5M15 4h5v5M9 20H4v-5M15 20h5v-5M4 4l6 6M20 4l-6 6M4 20l6-6M20 20l-6-6',
  'i-left': 'M3 5h6v3H3zM3 10.5h6v3H3zM3 16h6v3H3zM14 12H9|c17,12,3.5', 'i-right': 'M15 5h6v3h-6zM15 10.5h6v3h-6zM15 16h6v3h-6zM10 12h5|c7,12,3.5', 'i-top': 'M3 4h5v3H3zM9.5 4h5v3h-5zM16 4h5v3h-5zM12 13V7|c12,17,3.5', 'i-bottom': 'M3 17h5v3H3zM9.5 17h5v3h-5zM16 17h5v3h-5zM12 11v6|c12,7,3.5', row: 'M2 12h20|c6,12,3|c18,12,3', col: 'M12 2v20|c12,6,3|c12,18,3', spreadh: 'M3 4v16M21 4v16|c12,12,3.5', spreadv: 'M4 3h16M4 21h16|c12,12,3.5',
  magnet: 'M5 4h4v8a3 3 0 0 0 6 0V4h4v8a7 7 0 0 1-14 0zM5 8h4M15 8h4', marker: 'M14 4l6 6-8 7-5-5zM7 12l-2 5 2 2 5-2M4 21h7', trash: 'M5 7h14M9 7V4h6v3M7 7l1 13h8l1-13', copy: 'M8 8h12v12H8zM4 16V4h12',
};
export const icon = (n) => { const [d, ...c] = P[n].split('|'); return s('svg', { viewBox: '0 0 24 24', fill: 'none', stroke: 'currentColor', 'stroke-width': 1.7, 'stroke-linecap': 'round', 'stroke-linejoin': 'round', 'aria-hidden': 'true' }, d && s('path', { d }), c.map((q) => { const [cx, cy, r] = q.slice(1).split(','); return s('circle', { cx, cy, r }); })); };
