// Local application server: serves the interface, stores projects and runs the R engine.
// It listens on 127.0.0.1 only and every API call needs the token embedded in the page.
const http = require('http');
const fs = require('fs');
const os = require('os');
const path = require('path');
const crypto = require('crypto');
const { spawn } = require('child_process');
const { importFile, buildTable } = require('./importer');
const { writeXlsx } = require('./xlsx');
const { Store } = require('./store');

const ROOT = path.join(__dirname, '..');
const UI = path.join(ROOT, 'ui');
const MIME = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.svg': 'image/svg+xml' };
const MAX_BODY = 200 * 1024 * 1024;

function findRscript() {
  if (process.env.PLS_RSCRIPT) return process.env.PLS_RSCRIPT;
  const roots = [path.join(process.env.LOCALAPPDATA || '', 'Programs', 'R'), path.join(process.env.ProgramFiles || '', 'R')];
  for (const r of roots) {
    if (!fs.existsSync(r)) continue;
    const v = fs.readdirSync(r).filter((d) => /^R-\d/.test(d)).sort((a, b) => b.localeCompare(a, undefined, { numeric: true }));
    for (const d of v) { const f = path.join(r, d, 'bin', 'Rscript.exe'); if (fs.existsSync(f)) return f; }
  }
  return process.platform === 'win32' ? null : 'Rscript';
}

function createApp({ workspace = path.join(os.homedir(), 'PLS-Studio-Workspace') } = {}) {
  const store = new Store(workspace);
  const token = crypto.randomBytes(24).toString('hex');
  const rscript = findRscript();
  const jobs = new Map();

  function stop(job) {
    if (!job.child || job.child.exitCode !== null) return;
    // R starts worker processes for parallel runs; end the whole tree that this job started.
    if (process.platform === 'win32') spawn('taskkill', ['/pid', String(job.child.pid), '/T', '/F'], { windowsHide: true });
    else job.child.kill();
  }

  function runR(args, onLine) {
    if (!rscript) throw new Error('R was not found. Install R 4.1 or newer, then start the app again.');
    const child = spawn(rscript, ['--no-save', '--no-restore', ...args], { windowsHide: true });
    let tail = '', rest = '';
    child.stdout.resume();
    child.stderr.setEncoding('utf8').on('data', (d) => {
      tail = (tail + d).slice(-2000);
      const lines = (rest + d).split(/\r?\n/); rest = lines.pop();
      for (const l of lines) onLine?.(l);
    });
    const done = new Promise((resolve, reject) => { child.on('error', reject); child.on('close', (code) => resolve({ code, tail })); });
    return { child, done };
  }

  function startJob({ project, data, calc, model, settings }) {
    const d = store.get(project, 'data', data);
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'plsstudio-'));
    const f = (n) => path.join(dir, n).replace(/\\/g, '/');
    const use = d.columns.map((c, j) => [c, d.values[j]]).filter(([c]) => c.kind !== 'text');
    const lines = [];
    for (let i = 0; i < d.n; i++) lines.push(use.map(([, v]) => v[i] ?? '').join(','));
    fs.writeFileSync(f('data.csv'), lines.join('\n') + '\n');
    fs.writeFileSync(f('request.json'), JSON.stringify({ calc, model, settings, columns: use.map(([c]) => c.name), csv: f('data.csv') }));
    const engine = path.join(ROOT, 'engine').replace(/\\/g, '/');
    const job = { id: crypto.randomBytes(6).toString('hex'), share: 0, text: 'Starting R' };
    const { child, done } = runR([`${engine}/worker.R`, engine, f('request.json'), f('response.json')], (l) => {
      const m = /^PROGRESS ([\d.]+) (.*)$/.exec(l);
      if (m) { job.share = +m[1]; job.text = m[2]; }
    });
    job.child = child;
    jobs.set(job.id, job);
    done.then(({ tail }) => {
      job.result = fs.existsSync(f('response.json')) ? fs.readFileSync(f('response.json'), 'utf8')
        : JSON.stringify({ ok: false, error: job.cancelled ? 'Calculation cancelled.' : `The R engine stopped unexpectedly. ${tail.slice(-400)}` });
    }, (e) => { job.result = JSON.stringify({ ok: false, error: `R could not be started: ${e.message}` }); })
      .finally(() => { fs.rm(dir, { recursive: true, force: true }, () => {}); setTimeout(() => jobs.delete(job.id), 10 * 60 * 1000).unref(); });
    return job.id;
  }

  async function importSav(buf) {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'plsstudio-'));
    const f = (n) => path.join(dir, n).replace(/\\/g, '/');
    try {
      fs.writeFileSync(f('in.sav'), buf);
      fs.writeFileSync(f('sav.R'), 'a <- commandArgs(TRUE); d <- foreign::read.spss(a[1], to.data.frame = TRUE, use.value.labels = FALSE, reencode = "UTF-8"); write.csv(d, a[2], row.names = FALSE, na = "", fileEncoding = "UTF-8")');
      const { done } = runR([f('sav.R'), f('in.sav'), f('out.csv')]);
      await done;
      if (!fs.existsSync(f('out.csv'))) throw new Error('The SPSS file could not be read.');
      return importFile('out.csv', fs.readFileSync(f('out.csv')));
    } finally { fs.rmSync(dir, { recursive: true, force: true }); }
  }

  const api = {
    info: () => ({ workspace, r: rscript, samples: fs.readdirSync(path.join(ROOT, 'samples')).filter((x) => x.endsWith('.json')).map((x) => ({ file: x, ...store.read(path.join(ROOT, 'samples', x)).about })) }),
    projects: () => store.list(),
    'project/create': (b) => ({ id: store.createProject(b.name) }),
    'project/rename': (b) => store.renameProject(b.project, b.name),
    'item/get': (b) => store.get(b.project, b.kind, b.id),
    'item/save': (b) => ({ id: store.put(b.project, b.kind, b.value, b.id) }),
    'item/delete': (b) => store.remove(b.project, b.kind, b.id),
    'item/duplicate': (b) => { const v = store.get(b.project, b.kind, b.id); return { id: store.put(b.project, b.kind, { ...v, name: `${v.name} (copy)`, created: undefined }) }; },
    sample: (b) => {
      const file = path.basename(String(b.file)), s = store.read(path.join(ROOT, 'samples', file));
      const id = store.createProject(s.about.name);
      const t = importFile(s.csv, fs.readFileSync(path.join(ROOT, 'samples', path.basename(s.csv))), { missing: s.missing });
      for (const c of t.columns) if (s.scales?.[c.name]) c.scale = s.scales[c.name];
      const data = store.put(id, 'data', { ...t, name: s.about.name });
      for (const m of s.models) store.put(id, 'models', { ...m, data });
      return { id };
    },
    'calc/start': (b) => ({ id: startJob(b) }),
    'calc/status': (b) => { const j = jobs.get(b.id); if (!j) throw new Error('This calculation is no longer available.'); return { share: j.share, text: j.text, done: !!j.result }; },
    'calc/cancel': (b) => { const j = jobs.get(b.id); if (j) { j.cancelled = true; stop(j); } },
    'data/table': (b) => buildTable(b.rows, b.options),
  };

  function body(req) {
    return new Promise((resolve, reject) => {
      const parts = []; let size = 0;
      req.on('data', (c) => { size += c.length; if (size > MAX_BODY) { reject(new Error('The file is too large (limit 200 MB).')); req.destroy(); } else parts.push(c); });
      req.on('end', () => resolve(Buffer.concat(parts))); req.on('error', reject);
    });
  }

  const server = http.createServer(async (req, res) => {
    const url = new URL(req.url, 'http://127.0.0.1');
    const send = (code, type, data, extra = {}) => { res.writeHead(code, { 'Content-Type': type, 'Cache-Control': 'no-store', 'X-Content-Type-Options': 'nosniff', ...extra }); res.end(data); };
    const json = (code, v) => send(code, 'application/json; charset=utf-8', JSON.stringify(v ?? null));
    try {
      // Refuse foreign host names, which blocks DNS rebinding from web pages.
      if (!/^(127\.0\.0\.1|localhost):\d+$/.test(req.headers.host || '')) return send(403, 'text/plain', 'Forbidden');
      if (url.pathname.startsWith('/api/')) {
        if (req.method !== 'POST' || req.headers['x-token'] !== token) return json(403, { error: 'Forbidden' });
        const name = url.pathname.slice(5), raw = await body(req);
        if (name === 'import') {
          const file = url.searchParams.get('name') || '', o = { missing: url.searchParams.get('missing') || '', sheet: url.searchParams.get('sheet') || undefined };
          return json(200, /\.sav$/i.test(file) ? await importSav(raw) : importFile(file, raw, o));
        }
        const b = raw.length ? JSON.parse(raw.toString('utf8')) : {};
        if (name === 'calc/result') { const j = jobs.get(b.id); if (!j?.result) throw new Error('No result yet.'); return send(200, 'application/json; charset=utf-8', j.result); }
        if (name === 'xlsx') return send(200, 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet', writeXlsx(b.sheets));
        if (!Object.hasOwn(api, name)) return json(404, { error: 'Unknown request.' });
        return json(200, await api[name](b));
      }
      const file = path.normalize(path.join(UI, url.pathname === '/' ? 'index.html' : decodeURIComponent(url.pathname)));
      if (!file.startsWith(UI + path.sep) || !fs.existsSync(file) || !fs.statSync(file).isFile()) return send(404, 'text/plain', 'Not found');
      const type = MIME[path.extname(file)] || 'application/octet-stream';
      if (!file.endsWith('index.html')) return send(200, type, fs.readFileSync(file));
      return send(200, type, fs.readFileSync(file, 'utf8').replace('__TOKEN__', token), { 'Content-Security-Policy': "default-src 'self'; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob:; frame-ancestors 'none'" });
    } catch (e) { json(400, { error: e.message }); }
  });
  const close = () => { for (const j of jobs.values()) stop(j); server.close(); };
  return { server, close, listen: (port = 0) => new Promise((ok, no) => server.once('error', no).listen(port, '127.0.0.1', () => ok(server.address().port))) };
}

module.exports = { createApp };
