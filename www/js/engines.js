// One engine is alive at a time, so the phone never holds Python and R in memory together.
const here = new URL('../engines/', import.meta.url).href;
class WorkerEngine {
  constructor(file, module, onStep) {
    this.w = new Worker(here + file, module ? { type: 'module' } : undefined); this.n = 0; this.wait = new Map();
    this.w.onmessage = ({ data: d }) => { if (d.step) return onStep(d.step); const p = this.wait.get(d.id); this.wait.delete(d.id); d.ok ? p.res(d.res) : p.rej(new Error(d.error)); };
    this.w.onerror = e => { for (const p of this.wait.values()) p.rej(new Error(e.message || 'The engine could not start')); this.wait.clear(); };
  }
  send(op, x = {}) { return new Promise((res, rej) => { const id = ++this.n; this.wait.set(id, { res, rej }); this.w.postMessage({ id, op, ...x }); }); }
  init() { return this.send('init'); }
  load(tables) { return this.send('load', { tables }); }
  run(code) { return this.send('run', { code }); }
  stop() { this.w.terminate(); for (const p of this.wait.values()) p.rej(new Error('stopped')); }
}
const js = v => v == null || typeof v !== 'object' ? v : Array.isArray(v) ? v.map(js) : 'values' in v ? (v.type === 'list' ? (v.names ? Object.fromEntries(v.names.map((n, i) => [n, js(v.values[i])])) : v.values.map(js)) : v.values) : v;
class REngine {
  constructor(onStep) { this.step = onStep; }
  async init() {
    this.step('Starting R');
    const { WebR, ChannelType } = await import(here + 'webr/webr.js');
    this.r = new WebR({ baseUrl: here + 'webr/', channelType: ChannelType.PostMessage, interactive: false });
    await this.r.init(); this.step('Loading tidyverse verbs');
    for (const [src, to] of [['webr/poorman.R', '/tmp/poorman.R'], ['prelude.R', '/tmp/prelude.R']]) await this.file(to, await (await fetch(here + src)).text());
    await this.r.evalRVoid('source("/tmp/prelude.R", keep.source = FALSE)');
  }
  file(path, text) { return this.r.FS.writeFile(path, new TextEncoder().encode(text)); }
  async load(tables) {
    const cell = v => v == null ? '\u0001NA' : typeof v === 'number' ? String(v) : '"' + String(v).replace(/"/g, '""') + '"';
    for (const [name, t] of Object.entries(tables)) {
      await this.file('/tmp/t.csv', [t.cols.map(cell).join(','), ...t.rows.map(r => r.map(cell).join(','))].join('\n') + '\n');
      const s = JSON.stringify;
      await this.r.evalRVoid(`.load(${s(name)}, "/tmp/t.csv", c(${t.types.map(k => k === 'num' ? '"numeric"' : '"character"').join(',')}))`);
    }
  }
  async run(code) {
    await this.file('/tmp/code.R', code);
    const o = await this.r.evalR('.run(readLines("/tmp/code.R", warn = FALSE, encoding = "UTF-8"))');
    const d = js(await o.toJs()); await this.r.destroy(o);
    const one = v => Array.isArray(v) ? v[0] : v;
    if (d.error) return { out: one(d.out) || '', table: null, error: { type: 'R error', msg: one(d.error), line: one(d.line) } };
    const cols = d.names || null, n = one(d.n) || 0;
    return { out: one(d.out) || '', notes: one(d.notes) || '', noshow: !!one(d.noshow), error: null, table: cols ? { cols, rows: Array.from({ length: n }, (_, i) => d.cols.map(c => c[i] ?? null)) } : null };
  }
  stop() { try { this.r?.close(); } catch { } }
}
export const makeEngine = (lang, onStep) => lang === 'py' ? new WorkerEngine('py-worker.js', true, onStep) : lang === 'sql' ? new WorkerEngine('sql-worker.js', false, onStep) : new REngine(onStep);
