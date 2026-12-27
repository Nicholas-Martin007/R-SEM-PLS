// Drives the real interface in headless Chrome or Edge and fails on any script error.
// Usage: node tests/ui_smoke.mjs [folder for screenshots]
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import assert from 'node:assert';
import { createRequire } from 'node:module';
const { createApp } = createRequire(import.meta.url)('../server/server.js');

const shots = process.argv[2], tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'plsui-'));
const app = createApp({ workspace: path.join(tmp, 'ws') }), port = await app.listen();
const exe = ['C:/Program Files/Google/Chrome/Application/chrome.exe', 'C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe', '/usr/bin/google-chrome'].find((f) => fs.existsSync(f));
const chrome = spawn(exe, ['--headless=new', '--remote-debugging-port=0', `--user-data-dir=${tmp}/profile`, '--window-size=1440,900', '--no-first-run', 'about:blank'], { stdio: ['ignore', 'ignore', 'pipe'] });
const wsUrl = await new Promise((ok) => chrome.stderr.on('data', (d) => { const m = /ws:\/\/\S+/.exec(d); if (m) ok(m[0]); }));
const page = (await (await fetch(`http://${new URL(wsUrl).host}/json`)).json()).find((t) => t.type === 'page');
const ws = new WebSocket(page.webSocketDebuggerUrl); await new Promise((ok) => { ws.onopen = ok; });
let n = 0; const wait = new Map(), errors = [];
ws.onmessage = ({ data }) => { const m = JSON.parse(data); if (m.id) { wait.get(m.id)(m); wait.delete(m.id); } else if (m.method === 'Runtime.exceptionThrown') errors.push(m.params.exceptionDetails.exception?.description || m.params.exceptionDetails.text); else if (m.method === 'Runtime.consoleAPICalled' && m.params.type === 'error') errors.push(m.params.args.map((a) => a.description || a.value).join(' ')); };
const cdp = (method, params = {}) => new Promise((ok) => { wait.set(++n, ok); ws.send(JSON.stringify({ id: n, method, params })); });
const js = async (code) => { const r = (await cdp('Runtime.evaluate', { expression: `(async()=>{${code}})()`, awaitPromise: true, returnByValue: true })).result; if (r.exceptionDetails) throw new Error(r.exceptionDetails.exception?.description); return r.result.value; };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const until = async (code, what, ms = 60000) => { const t = Date.now(); while (!(await js(`return !!(${code})`))) { if (Date.now() - t > ms) throw new Error(`Timeout: ${what}. Errors: ${errors.join(' | ')} Toast: ${await js(`return document.querySelector('#toasts').textContent`)}`); await sleep(100); } };
const shot = async (name) => { if (!shots) return; await sleep(250); fs.mkdirSync(shots, { recursive: true }); fs.writeFileSync(path.join(shots, `${name}.png`), Buffer.from((await cdp('Page.captureScreenshot')).result.data, 'base64')); };
const mouse = (type, x, y, o = {}) => cdp('Input.dispatchMouseEvent', { type, x, y, button: 'left', buttons: type === 'mouseReleased' ? 0 : 1, clickCount: 1, ...o });
const drag = async (a, b) => { await mouse('mousePressed', ...a); await mouse('mouseMoved', (a[0] + b[0]) / 2, (a[1] + b[1]) / 2); await mouse('mouseMoved', ...b); await mouse('mouseReleased', ...b); await sleep(80); };
const at = (sel) => js(`const r=[...document.querySelectorAll('.board [data-id]')].find(e=>e.dataset.id===${JSON.stringify(sel)}).querySelector('circle').getBoundingClientRect();return [r.x+r.width/2,r.y+r.height/2]`);
const click = (text, scope = 'body') => js(`const b=[...document.querySelectorAll('${scope} button')].filter(b=>!b.disabled&&b.textContent.trim().startsWith(${JSON.stringify(text)}));if(!b.length)throw new Error('No button: '+${JSON.stringify(text)});b[0].click()`);
const type = async (text) => { await js(`const i=document.querySelector('dialog[open] input');i.select()`); await cdp('Input.insertText', { text }); };
const step = (t) => console.log('ok  ', t);

try {
  await cdp('Runtime.enable'); await cdp('Page.enable'); await cdp('Emulation.setDeviceMetricsOverride', { width: 1440, height: 900, deviceScaleFactor: 1, mobile: false });
  await cdp('Page.navigate', { url: `http://127.0.0.1:${port}/` });
  await until(`document.querySelector('.card')`, 'start page'); await shot('01-start'); step('start page');
  await click('Add to workspace'); await until(`document.querySelectorAll('.tree .l1').length===3`, 'sample'); await shot('02-project'); step('sample project');

  await js(`[...document.querySelectorAll('.tree .l1')].find(b=>b.textContent==='Simple model').dispatchEvent(new MouseEvent('dblclick',{bubbles:true}))`);
  await until(`document.querySelectorAll('.board .lv').length===4`, 'model'); await sleep(300); step('open model');
  const calc = async (name, set = '') => { await click('Calculate', '#toolbar'); await click(name, '.menu'); await until(`document.querySelector('dialog[open] .form')`, 'settings'); if (set) await js(set); await shot(`dlg-${name.slice(0, 12).replace(/\W/g, '')}`); await click('Start calculation', 'dialog'); await until(`plsStudio.view==='report'`, name, 120000); await sleep(150); };
  await calc('PLS-SEM algorithm'); await shot('03-graphical'); step('PLS-SEM algorithm');
  const sections = await js(`return document.querySelectorAll('#side .tree button').length`); assert.ok(sections > 15);
  for (let i = 0; i < sections; i++) { await js(`document.querySelectorAll('#side .tree button')[${i}].click()`); const tabs = await js(`return document.querySelectorAll('#detail [role=tab]').length`); for (let k = 0; k < tabs; k++) await js(`document.querySelectorAll('#detail [role=tab]')[${k}].click()`); }
  step('every report page and tab opens');
  await click('Construct reliability', '#side'); await shot('04-reliability'); await click('AVE', '#detail'); await shot('05-chart');
  const htmlLen = await js(`const m=await import('/js/report.js');return m.toHtml(plsStudio.report).length`); assert.ok(htmlLen > 20000);
  const xl = await js(`const m=await import('/js/report.js'),u=await import('/js/util.js');const b=await u.api('xlsx',{sheets:m.toSheets(plsStudio.report)});return [b.size, btoa(String.fromCharCode(...new Uint8Array(await b.arrayBuffer()).slice(0,2)))]`); assert.ok(xl[0] > 20000 && xl[1] === 'UEs='); step('Excel and HTML export');
  await click('Save report', '#toolbar'); await until(`document.querySelector('dialog[open]')`, 'save'); await click('OK', 'dialog'); await until(`plsStudio.saved`, 'saved');

  await click('Edit', '#toolbar'); await until(`plsStudio.view==='model'`, 'edit');
  await calc('Bootstrapping', `document.querySelector('#f-subsamples').value=500`); await shot('06-bootstrap-graph'); await click('Specific indirect', '#side'); await shot('07-indirect'); step('bootstrapping');
  await click('Compare', '#toolbar'); await until(`document.querySelector('dialog[open]')`, 'compare'); await click('Compare', 'dialog'); await until(`plsStudio.view==='compare'`, 'compare'); await click('Path coefficients', '#side'); await shot('08-compare'); step('compare reports'); await click('Back', '#toolbar'); await until(`plsStudio.view==='report'`, 'back');
  await click('Edit', '#toolbar'); await until(`plsStudio.view==='model'`, 'edit');
  await calc('Importance-performance'); await shot('09-ipma'); step('IPMA'); await click('Edit', '#toolbar'); await until(`plsStudio.view==='model'`, 'edit');
  await calc('Permutation multigroup', `document.querySelector('#f-permutations').value=200;const g=document.querySelector('#f-group');g.value='servicetype';g.dispatchEvent(new Event('change'))`); await click('MICOM', '#side'); await shot('10-micom'); step('permutation and MICOM');

  // Build a model from nothing with real mouse input
  await click('Back', '#toolbar'); await until(`plsStudio.view==='project'`, 'project'); await click('PLS-SEM', '#toolbar'); await until(`document.querySelector('dialog[open]')`, 'new model'); await click('Save', 'dialog'); await until(`plsStudio.view==='model'&&!plsStudio.model.constructs.length`, 'empty model'); await shot('11-empty');
  const make = async (items, x, y, name) => { await js(`const dt=new DataTransfer();dt.setData('application/x-indicators',${JSON.stringify(JSON.stringify(items))});const b=document.querySelector('.board'),r=b.getBoundingClientRect();b.dispatchEvent(new DragEvent('drop',{bubbles:true,cancelable:true,dataTransfer:dt,clientX:r.x+${x},clientY:r.y+${y}}))`); await until(`document.querySelector('dialog[open] input')`, 'name'); await type(name); await click('OK', 'dialog'); await until(`!document.querySelector('dialog[open]')`, 'named'); };
  await make(['comp_1', 'comp_2', 'comp_3'], 260, 180, 'COMP'); await make(['cusa'], 520, 180, 'CUSA'); await make(['cusl_1', 'cusl_2', 'cusl_3'], 780, 180, 'CUSL'); await make(['switch_1', 'switch_2', 'switch_3', 'switch_4'], 640, 480, 'SC');
  await click('Connect', '#toolbar'); await drag(await at('c:COMP'), await at('c:CUSA')); await drag(await at('c:CUSA'), await at('c:CUSL'));
  assert.deepEqual(await js(`return plsStudio.model.paths`), [['COMP', 'CUSA'], ['CUSA', 'CUSL']]);
  await drag(await at('c:CUSL'), await at('c:COMP')); assert.equal(await js(`return plsStudio.model.paths.length`), 2, 'loop refused');
  const a = await at('c:CUSA'), b = await at('c:CUSL'); await drag(await at('c:SC'), [(a[0] + b[0]) / 2, a[1]]);
  assert.deepEqual(await js(`return plsStudio.model.interactions.map(i=>[i.factors,i.target])`), [[['CUSA', 'SC'], 'CUSL']]); step('draw model with moderation by mouse');
  await click('Select', '#toolbar'); const p = await at('c:SC'); await drag(p, [p[0] - 60, p[1] + 30]); await cdp('Input.dispatchKeyEvent', { type: 'keyDown', key: 'z', code: 'KeyZ', modifiers: 2 }); await sleep(100); const q = await at('c:SC'); assert.ok(Math.abs(q[0] - p[0]) < 1 && Math.abs(q[1] - p[1]) < 1); step('move and undo');
  await calc('PLS-SEM algorithm'); await shot('12-moderation'); await click('Simple slope', '#side'); await shot('13-slopes'); step('moderation result and simple slopes');

  // Import a questionnaire with long headers and give it short codes
  await click('Back', '#toolbar'); await until(`plsStudio.view==='project'`, 'project');
  await js(`const rows=['Gender;"1. Saya suka A";2. Saya suka B;1. Saya pakai C;2. Saya pakai D'];for(let i=0;i<60;i++)rows.push((i%2?'Pria':'Wanita')+';'+[1,2,3,4].map(k=>1+(i*k+k)%5).join(';'));const dt=new DataTransfer();dt.items.add(new File([rows.join('\\n')],'survey.csv'));window.dispatchEvent(new DragEvent('drop',{bubbles:true,cancelable:true,dataTransfer:dt}))`);
  await until(`document.querySelector('dialog[open] table')`, 'preview'); await shot('14-import'); await click('Import', 'dialog'); await until(`plsStudio.view==='data'`, 'data view'); await click('Short codes', '#toolbar'); await until(`document.querySelector('#g1')`, 'codes'); await js(`document.querySelector('#g0').value='FOMO';document.querySelector('#g1').value='HER'`); await click('Apply', 'dialog'); await until(`plsStudio.data.columns[1].name==='FOMO1'`, 'renamed'); await until(`document.querySelector('#toasts').textContent.includes('names updated')`, 'rename finished'); await js(`document.querySelectorAll('#detail tbody tr')[0].click()`); assert.equal(await js(`return document.querySelectorAll('#detail .chart svg').length`), 1, 'distribution chart'); await shot('15-data'); await click('Raw data', '#side'); step('import, short codes and data view');
  await js(`document.documentElement.dataset.theme='dark'`); await click('Back', '#toolbar'); await until(`plsStudio.view==='project'`, 'project'); await js(`[...document.querySelectorAll('.tree .l1')].find(b=>b.textContent.startsWith('Extended')).dispatchEvent(new MouseEvent('dblclick',{bubbles:true}))`); await until(`document.querySelectorAll('.board .lv').length===9`, 'extended'); await calc('PLS-SEM algorithm'); await shot('16-dark'); step('dark theme, extended model');
  await js(`document.documentElement.dataset.theme='light'`);

  // Every calculation of every model type, started from its own dialog
  const list = await js(`const m=await import('/js/calc.js');return Object.entries(m.CALCS).flatMap(([t,l])=>l.map(c=>[t,c.key,c.name]))`);
  const small = `for(const [k,v] of [['subsamples',200],['permutations',100],['reps',1],['starts',2],['upto',2],['posStarts',1],['posIter',10]]){const i=document.querySelector('#f-'+k);if(i)i.value=v}const g=document.querySelector('#f-group');if(g){g.value='servicetype';g.dispatchEvent(new Event('change'))}`;
  const model = (t) => { const one = t === 'regression', c = (name, indicators) => ({ name, mode: 'A', x: 0, y: 0, side: 'left', indicators }); return { type: t, constructs: one ? [c('X1', ['comp_1']), c('X2', ['like_1']), c('Y', ['cusl_1'])] : [c('COMP', ['comp_1', 'comp_2', 'comp_3']), c('SC', ['switch_1', 'switch_2', 'switch_3', 'switch_4']), c('CUSA', ['cusa']), c('CUSL', ['cusl_1', 'cusl_2', 'cusl_3'])], paths: one ? [['X1', 'Y'], ['X2', 'Y']] : [['COMP', 'CUSA'], ['SC', 'CUSL'], ['CUSA', 'CUSL']], interactions: [], copulas: one ? [] : [['CUSA', 'CUSL']] }; };
  for (const [t, key, name] of list) {
    await js(`Object.assign(plsStudio.model,${JSON.stringify(model(t))});plsStudio.canvas.sel.clear();plsStudio.canvas.render()`); if (await js(`return plsStudio.view!=='model'`)) await click('Edit', '#toolbar'); await until(`plsStudio.view==='model'`, 'model'); await js(`plsStudio.report=null`);
    await js(`const m=await import('/js/util.js');const c=(await import('/js/calc.js')).CALCS['${t}'].find(c=>c.key==='${key}');[...document.querySelectorAll('#menubar button')].find(b=>b.textContent==='Calculate').click();[...document.querySelectorAll('.menu button')].find(b=>b.textContent===c.name).click()`);
    await until(`document.querySelector('dialog[open] .form')`, `${name} dialog`); await js(small); if (key === 'logistic') { await click('Cancel', 'dialog'); await sleep(50); continue; }
    await click('Start calculation', 'dialog'); await until(`plsStudio.view==='report'&&plsStudio.report`, `${t} / ${name}`, 120000); const k = await js(`return document.querySelectorAll('#side .tree button').length`); for (let i = 0; i < k; i++) await js(`document.querySelectorAll('#side .tree button')[${i}].click();const n=document.querySelectorAll('#detail [role=tab]').length;for(let k=0;k<n;k++)document.querySelectorAll('#detail [role=tab]')[k].click()`);
    if (key === 'nca' && t === 'pls') { await click('Ceiling', '#side'); await shot('17-nca'); } if (key === 'cbsem') { await click('Model fit', '#side'); await shot('18-cbsem'); } if (key === 'predict') { await click('MV prediction', '#side'); await shot('19-predict'); }
    step(`${t}: ${name}`);
  }
  // Cancelling must stop the calculation
  await click('Edit', '#toolbar'); await until(`plsStudio.view==='model'`, 'edit'); await js(`Object.assign(plsStudio.model,${JSON.stringify(model('pls'))});plsStudio.canvas.render();plsStudio.report=null`); await click('Calculate', '#toolbar'); await click('Bootstrapping', '.menu'); await until(`document.querySelector('dialog[open] .form')`, 'dialog'); await js(`document.querySelector('#f-subsamples').value=100000`); await click('Start calculation', 'dialog'); await until(`document.querySelector('dialog[open] progress')`, 'progress'); await sleep(2500); await click('Cancel calculation', 'dialog'); await until(`!document.querySelector('dialog[open]')&&document.querySelector('#toasts').textContent.includes('cancelled')`, 'cancel'); step('cancel a running calculation');
  assert.deepEqual(errors, []); console.log('\nAll interface checks passed');
} catch (e) { console.error('FAIL', e.message); await shot('99-failure').catch(() => {}); process.exitCode = 1; } finally {
  ws.close(); chrome.kill(); app.close(); setTimeout(() => { fs.rmSync(tmp, { recursive: true, force: true, maxRetries: 5 }); process.exit(); }, 800);
}
