const test = require('node:test');
const assert = require('node:assert');
const fs = require('fs');
const os = require('os');
const path = require('path');
const { readXlsx, writeXlsx } = require('../server/xlsx');
const { importFile } = require('../server/importer');
const { createApp } = require('../server/server');

test('xlsx round trip keeps numbers, text and special characters', () => {
  const rows = [['Nama & "x"', 'v'], ['a<b', 1.5], ['Q²', -3]];
  const s = readXlsx(writeXlsx([{ name: 'A/B', rows }, { name: 'A/B', rows }]));
  assert.deepEqual(s[0].rows, [['Nama & "x"', 'v'], ['a<b', '1.5'], ['Q²', '-3']]);
  assert.notEqual(s[0].name, s[1].name);
});

test('import handles semicolons, decimal commas, missing markers and categories', () => {
  const t = importFile('d.csv', Buffer.from('\uFEFFa;b;g\n1,5;-99;Pria\n2;3;Wanita\n;4;Pria\n'), { missing: '-99' });
  assert.deepEqual(t.values, [[1.5, 2, null], [null, 3, 4], [1, 2, 1]]);
  assert.deepEqual(t.columns[2].labels, { 1: 'Pria', 2: 'Wanita' });
});

test('import reads quoted line breaks and duplicate headers', () => {
  const t = importFile('d.csv', Buffer.from('"x\ny",x,x\n1,2,3\n'));
  assert.deepEqual(t.columns.map((c) => c.name), ['x\ny', 'x', 'x (2)']);
});

test('server: access control, projects, calculation and results', async (t) => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'plstest-'));
  const app = createApp({ workspace: dir });
  const base = `http://127.0.0.1:${await app.listen()}`;
  t.after(() => { app.close(); fs.rmSync(dir, { recursive: true, force: true }); });
  assert.equal((await fetch(`${base}/api/projects`, { method: 'POST' })).status, 403);
  assert.equal((await fetch(`${base}/..%2fserver%2fserver.js`)).status, 404);
  const html = await (await fetch(base)).text();
  const token = /content="([a-f0-9]{48})"/.exec(html)[1];
  const call = async (n, b = {}) => { const r = await fetch(`${base}/api/${n}`, { method: 'POST', headers: { 'x-token': token }, body: JSON.stringify(b) }); return { status: r.status, v: await r.json() }; };
  assert.equal((await call('item/get', { project: '../../etc', kind: 'data', id: 'x' })).status, 400);
  await call('sample', { file: 'corporate_reputation.json' });
  const [p] = (await call('projects')).v;
  assert.equal(p.models.length, 2);
  for (const head of p.models) {
    const model = (await call('item/get', { project: p.id, kind: 'models', id: head.id })).v;
    const { id } = (await call('calc/start', { project: p.id, data: model.data, calc: 'pls', model, settings: {} })).v;
    while (!(await call('calc/status', { id })).v.done) await new Promise((r) => setTimeout(r, 200));
    const r = (await call('calc/result', { id })).v;
    assert.equal(r.ok, true, r.error);
    if (head.name === 'Simple model') assert.ok(Math.abs(r.canvas.paths.find((x) => x.from === 'CUSA').coef - 0.504466) < 1e-5);
  }
  const lib = path.dirname(path.dirname((await call('info')).v.r));
  const sav = path.join(lib, 'library', 'foreign', 'files', 'electric.sav');
  if (fs.existsSync(sav)) {
    const r = await fetch(`${base}/api/import?name=electric.sav`, { method: 'POST', headers: { 'x-token': token }, body: fs.readFileSync(sav) });
    const d = await r.json();
    assert.equal(r.status, 200, d.error);
    assert.equal(d.n, 240);
  } else t.diagnostic('SPSS sample file not found, import not tested');
  await call('item/delete', { project: p.id, kind: 'models', id: p.models[0].id });
  assert.equal((await call('projects')).v[0].models.length, 1);
});
