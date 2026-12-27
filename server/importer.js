// Turns an uploaded CSV, Excel or text file into { columns: [{ name, kind, labels?, missing }], values: [[...], ...] }.
// values is column-wise. Text answers with few distinct values become numeric codes so they can define groups.
const { readXlsx } = require('./xlsx');
const MAX_CATEGORIES = 30;

function parseDelimited(text) {
  text = text.replace(/^\uFEFF/, '');
  // The header row ends at the first line break outside quotes.
  const first = /^(?:"(?:[^"]|"")*"|[^"\n])*/.exec(text)[0].replace(/"(?:[^"]|"")*"/g, '');
  const delim = [';', '\t', ',', '|'].map((d) => [d, first.split(d).length]).sort((a, b) => b[1] - a[1])[0][0];
  const rows = [];
  let row = [], cell = '', quoted = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (quoted) { if (c !== '"') cell += c; else if (text[i + 1] === '"') { cell += '"'; i++; } else quoted = false; }
    else if (c === '"' && cell === '') quoted = true;
    else if (c === delim) { row.push(cell); cell = ''; }
    else if (c === '\n') { row.push(cell.replace(/\r$/, '')); rows.push(row); row = []; cell = ''; }
    else cell += c;
  }
  if (cell || row.length) { row.push(cell.replace(/\r$/, '')); rows.push(row); }
  return { rows, decimalComma: delim !== ',' };
}

function buildTable(rows, { missing = '', decimalComma = false } = {}) {
  const width = Math.max(0, ...rows.slice(0, 50).map((r) => r.length));
  rows = rows.filter((r) => r.some((c) => String(c).trim() !== ''));
  if (rows.length < 2) throw new Error('The file needs a header row and at least one data row.');
  const seen = new Set();
  const [head, ...body] = rows;
  const marker = String(missing).trim();
  const isGap = (s) => s === '' || s === 'NA' || s === 'N/A' || s === '#N/A' || (marker !== '' && s === marker);
  const num = (s) => { const t = decimalComma ? s.replace(',', '.') : s; return /^[-+]?(\d+\.?\d*|\.\d+)(e[-+]?\d+)?$/i.test(t) ? Number(t) : NaN; };
  const columns = [], values = [];
  for (let j = 0; j < width; j++) {
    const raw = body.map((r) => String(r[j] ?? '').trim());
    const title = String(head[j] ?? '').trim();
    if (!title && raw.every(isGap)) continue;
    let name = title || `Column ${j + 1}`, k = 2;
    while (seen.has(name)) name = `${title || 'Column'} (${k++})`;
    seen.add(name);
    const nums = raw.map((s) => (isGap(s) ? null : num(s)));
    const gaps = nums.filter((v) => v === null).length;
    if (!nums.some(Number.isNaN)) { columns.push({ name, kind: 'number', missing: gaps }); values.push(nums); continue; }
    const cats = [...new Set(raw.filter((s) => !isGap(s)))].sort();
    if (cats.length <= MAX_CATEGORIES) {
      columns.push({ name, kind: 'category', labels: Object.fromEntries(cats.map((c, i) => [i + 1, c])), missing: gaps });
      values.push(raw.map((s) => (isGap(s) ? null : cats.indexOf(s) + 1)));
    } else {
      columns.push({ name, kind: 'text', missing: gaps });
      values.push(raw.map((s) => (isGap(s) ? null : s)));
    }
  }
  return { columns, values, n: body.length };
}

function importFile(name, buf, options = {}) {
  const ext = (/\.(\w+)$/.exec(name) || [])[1]?.toLowerCase();
  if (ext === 'xlsx' || ext === 'xlsm') {
    const sheets = readXlsx(buf).filter((s) => s.rows.length > 1);
    if (!sheets.length) throw new Error('The Excel file has no sheet with data.');
    const sheet = sheets.find((s) => s.name === options.sheet) || sheets[0];
    return { ...buildTable(sheet.rows, options), sheets: sheets.map((s) => s.name), sheet: sheet.name };
  }
  if (ext === 'csv' || ext === 'txt' || ext === 'tsv') {
    const p = parseDelimited(buf.toString('utf8'));
    return buildTable(p.rows, { ...options, decimalComma: p.decimalComma });
  }
  throw new Error(ext === 'xls' ? 'Old .xls files are not supported. Save the file as .xlsx or .csv first.' : 'Supported files: .xlsx, .csv, .txt, .tsv and .sav.');
}

module.exports = { importFile, buildTable, parseDelimited };
