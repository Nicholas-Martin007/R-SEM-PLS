// Opens the app in its own window with Edge or Chrome in app mode (no browser tabs or address bar).
const { spawn } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');
const { createApp } = require('../server/server');

const browsers = ['ProgramFiles', 'ProgramFiles(x86)', 'LOCALAPPDATA'].flatMap((v) => process.env[v] ? [
  path.join(process.env[v], 'Google/Chrome/Application/chrome.exe'), path.join(process.env[v], 'Microsoft/Edge/Application/msedge.exe')] : []);

(async () => {
  const app = createApp({ workspace: process.env.PLS_WORKSPACE || undefined });
  const port = await app.listen(+process.env.PORT || 0);
  const url = `http://127.0.0.1:${port}/`;
  console.log(`PLS Studio is running at ${url}`);
  if (process.argv.includes('--no-window')) return;
  const exe = browsers.find((f) => fs.existsSync(f));
  if (!exe) { console.log('No Edge or Chrome found. Open the address above in a browser.'); return; }
  // A separate profile keeps this window independent, so closing it ends the app.
  const win = spawn(exe, [`--app=${url}`, `--user-data-dir=${path.join(os.homedir(), '.pls-studio-window')}`, '--start-maximized', '--no-first-run', '--no-default-browser-check'], { stdio: 'ignore' });
  win.on('exit', () => { app.close(); process.exit(0); });
})().catch((e) => { console.error(e.message); process.exit(1); });
