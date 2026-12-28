"""Runs every step of the lessons in the app's own Python, R and SQL and saves the real results in www/js/teach/results.js."""
import functools, http.server, json, shutil, sys, threading
from playwright.sync_api import sync_playwright
class H(http.server.SimpleHTTPRequestHandler):
    extensions_map = {**http.server.SimpleHTTPRequestHandler.extensions_map, '.mjs': 'text/javascript', '.js': 'text/javascript', '.wasm': 'application/wasm'}
    def log_message(self, *a): pass
srv = http.server.ThreadingHTTPServer(('127.0.0.1', 8126), functools.partial(H, directory='www')); threading.Thread(target=srv.serve_forever, daemon=True).start()
RUN = '''
import json as J, ast, warnings
L = J.loads(LESSON)
warnings.simplefilter("ignore")
def val(x):
    if isinstance(x, (bool, np.bool_)): return "True" if x else "False"
    if not isinstance(x, (list, tuple)) and pd.isna(x): return None
    if isinstance(x, (int, float, np.number)): return int(x) if float(x).is_integer() else round(float(x), 3)
    if hasattr(x, "strftime"): return x.strftime("%Y-%m-%d")
    return str(x)
def pack(v):
    if isinstance(v, pd.Series): v = v.to_frame("" if v.name is None else v.name)
    if isinstance(v, pd.DataFrame):
        named = v.index.name is not None; n = 0
        if named: v = v.reset_index(); n = 1
        return {"cols": [str(c) for c in v.columns], "rows": [[val(x) for x in r] for r in v.astype(object).itertuples(index=False, name=None)], "label": n}
    return {"text": str(val(v)) if not isinstance(v, np.ndarray) else str(v)}
def go(code, env):
    t = ast.parse(code); last = t.body.pop()
    exec(compile(t, "x", "exec"), env)
    return pack(eval(compile(ast.Expression(last.value), "x", "eval"), env))
env = {"pd": pd, "np": np}
exec(L["data"], env)
out = {"tables": {n: {**{k: v for k, v in pack(env[n]).items() if k != "label"}, "types": ["num" if pd.api.types.is_numeric_dtype(env[n][c]) else "text" for c in env[n]]} for n in L["show"]}, "steps": [go(c, env) for _, c in L["steps"]]}
if L["trap"][1]:
    try: out["trap"] = go(L["trap"][1], env)
    except Exception as e: out["trap"] = {"error": type(e).__name__ + ": " + str(e).strip().split("\\n")[0][:110]}
pd.DataFrame({"j": [J.dumps(out)]})
'''
JS = """async (run) => { const [{PY}, {R}, {SQL}, {makeEngine}] = await Promise.all([import('/js/teach/py.js'), import('/js/teach/r.js'), import('/js/teach/sql.js'), import('/js/engines.js')]);
  let e = makeEngine('py', () => {}); await e.init(); const o = {};
  for (const [k, l] of Object.entries(PY)) { const r = await e.run('LESSON = ' + JSON.stringify(JSON.stringify(l)) + run); if (!r.table) throw new Error(k + ': ' + JSON.stringify(r)); const {tables, ...py} = JSON.parse(r.table.rows[0][0]); o[k] = {tables, py}; }
  e.stop();
  const tidy = v => typeof v === 'number' && !Number.isInteger(v) ? Math.round(v * 1000) / 1000 : v;
  const pack = (r, lang) => r.error ? {error: (lang === 'sql' ? 'Error: ' : '') + r.error.msg.trim().split('\\n')[0].slice(0, 110)} : r.table ? {cols: r.table.cols, rows: r.table.rows.map(x => x.map(v => typeof v === 'boolean' ? String(v).toUpperCase() : tidy(v))), label: 0} : {text: r.out.trim()};
  for (const [lang, T] of [['r', R], ['sql', SQL]]) {
    e = makeEngine(lang, () => {}); await e.init();
    for (const k of Object.keys(PY)) { const l = T[k]; if (!l) throw new Error('no ' + lang + ' lesson for ' + k);
      await e.load(o[k].tables); const so = lang === 'r' ? l.steps.map(s => s[1]).filter(c => /<-/.test(c)) : [], out = {steps: []};
      const before = i => lang === 'r' ? l.steps.slice(0, i).map(s => s[1]).filter(c => /<-/.test(c)).map(c => 'invisible({' + c + '})').join('\\n').replace(/invisible\\(\\{([\\s\\S]*?)\\}\\)/g, '$1') + '\\n' : '';
      for (let i = 0; i < l.steps.length; i++) { const r = await e.run(before(i) + l.steps[i][1]); out.steps.push(pack(await keep(e, r, before(i), l.steps[i][1], lang), lang)); }
      if (l.trap[1]) out.trap = pack(await keep(e, await e.run(before(l.steps.length) + l.trap[1]), before(l.steps.length), l.trap[1], lang), lang);
      o[k][lang] = out; }
    e.stop(); }
  // R prints saved steps' output too, so take away what the earlier lines printed
  async function keep(e, r, pre, code, lang) { if (lang !== 'r' || !pre.trim() || !r.out) return r; const p = await e.run(pre + 'invisible(1)'); return {...r, out: r.out.startsWith(p.out) ? r.out.slice(p.out.length) : r.out}; }
  return o; }"""
with sync_playwright() as p:
    exe = shutil.which('google-chrome') or shutil.which('chromium')
    b = p.chromium.launch(executable_path=exe, args=['--no-sandbox']); pg = b.new_page(); pg.set_default_timeout(90000); pg.goto('http://127.0.0.1:8126/icons/'); out = pg.evaluate(JS, RUN); b.close()
open('www/js/teach/results.js', 'w').write('// Made by tools/make-lessons.py. These are the real results of every lesson step.\nexport const RESULTS = ' + json.dumps(out, separators=(',', ':')) + ';\n')
bad = [f'{k}.{lang} step {i+1}: {st["error"]}' for k, v in out.items() for lang in ('py', 'r', 'sql') for i, st in enumerate(v[lang]['steps']) if 'error' in st]
if '-v' in sys.argv:
    for k, v in out.items():
        for lang in sys.argv[sys.argv.index('-v') + 1:] or ('py', 'r', 'sql'):
            for n, r in [(f's{i+1}', s) for i, s in enumerate(v[lang]['steps'])] + [('trap', v[lang].get('trap'))]:
                print(k, lang, n, r and (r.get('text') or r.get('error') or f"{r.get('cols')} {r.get('rows')}"))
print(len(out), 'lessons in 3 languages'); print('\n'.join(bad)); sys.exit(bool(bad))
