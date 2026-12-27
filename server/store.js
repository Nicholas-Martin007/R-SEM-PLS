// Projects are plain folders with JSON files. Deleting moves items to a .trash folder.
const fs = require('fs');
const path = require('path');
const crypto = require('crypto');
const KINDS = ['data', 'models', 'reports'];

class Store {
  constructor(root) { this.root = root; fs.mkdirSync(root, { recursive: true }); }
  check(id) { if (!/^[a-f0-9]{12}$/.test(id || '')) throw new Error('Invalid item id.'); return id; }
  dir(project, kind) {
    if (kind && !KINDS.includes(kind)) throw new Error('Invalid item type.');
    return path.join(this.root, this.check(project), kind || '');
  }
  file(project, kind, id) { return path.join(this.dir(project, kind), `${this.check(id)}.json`); }
  read(f) { return JSON.parse(fs.readFileSync(f, 'utf8')); }
  // Write to a temporary file first so a crash never leaves a half-written project.
  write(f, v) { const t = `${f}.${crypto.randomBytes(3).toString('hex')}.tmp`; fs.writeFileSync(t, JSON.stringify(v)); fs.renameSync(t, f); }
  list() {
    return fs.readdirSync(this.root).filter((d) => /^[a-f0-9]{12}$/.test(d)).flatMap((id) => {
      try {
        const p = { id, ...this.read(path.join(this.root, id, 'project.json')) };
        for (const k of KINDS) {
          p[k] = fs.readdirSync(this.dir(id, k)).filter((f) => f.endsWith('.json')).map((f) => {
            const head = this.head(id, k, f.slice(0, -5));
            return head;
          }).sort((a, b) => a.name.localeCompare(b.name));
        }
        return [p];
      } catch { return []; }
    }).sort((a, b) => a.name.localeCompare(b.name));
  }
  head(project, kind, id) {
    const v = this.read(this.file(project, kind, id));
    return { id, name: v.name, type: v.type, n: v.n, columns: kind === 'data' ? v.columns.length : undefined, calc: v.calc, calcName: v.calcName, modelId: v.modelId, created: v.created };
  }
  createProject(name) {
    const id = crypto.randomBytes(6).toString('hex');
    for (const k of KINDS) fs.mkdirSync(path.join(this.root, id, k), { recursive: true });
    this.write(path.join(this.root, id, 'project.json'), { name: clean(name), created: new Date().toISOString() });
    return id;
  }
  renameProject(id, name) { const f = path.join(this.dir(id), 'project.json'); this.write(f, { ...this.read(f), name: clean(name) }); }
  get(project, kind, id) { return { ...this.read(this.file(project, kind, id)), id }; }
  put(project, kind, value, id) {
    if (!fs.existsSync(this.dir(project, kind))) throw new Error('The project no longer exists.');
    id = id ? this.check(id) : crypto.randomBytes(6).toString('hex');
    this.write(this.file(project, kind, id), { created: new Date().toISOString(), ...value, name: clean(value.name), id });
    return id;
  }
  remove(project, kind, id) {
    const trash = path.join(this.root, '.trash'); fs.mkdirSync(trash, { recursive: true });
    const from = kind ? this.file(project, kind, id) : this.dir(project);
    fs.renameSync(from, path.join(trash, `${Date.now()}-${path.basename(from)}`));
  }
}
function clean(n) { n = String(n || '').trim().slice(0, 200); if (!n) throw new Error('Please enter a name.'); return n; }

module.exports = { Store };
