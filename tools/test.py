"""Runs every sample answer in all three languages, in a real browser, and writes www/js/answers.js from the SQL results."""
import json, sys, threading, http.server, functools, shutil
from playwright.sync_api import sync_playwright
class H(http.server.SimpleHTTPRequestHandler):
    extensions_map = {**http.server.SimpleHTTPRequestHandler.extensions_map, '.mjs': 'text/javascript', '.js': 'text/javascript', '.wasm': 'application/wasm'}
    def log_message(self, *a): pass
srv = http.server.ThreadingHTTPServer(('127.0.0.1', 8123), functools.partial(H, directory='www')); threading.Thread(target=srv.serve_forever, daemon=True).start()
JS = """async (lang) => {
  const [{LEVELS}, {DATA}, {makeEngine}] = await Promise.all([import('/js/lessons.js'), import('/js/data.js'), import('/js/engines.js')]);
  const t0 = performance.now(), e = makeEngine(lang, () => {}); await e.init(); await e.load(DATA);
  const boot = performance.now() - t0, res = {};
  for (const l of LEVELS) res[l.id] = await e.run(l[lang].sol);
  const t1 = performance.now(); await e.run(LEVELS[0][lang].sol);
  const last = performance.now() - t1; e.stop(); return { boot, last, res }; }"""
CHECK = """async ([a, b]) => { const [{check}, {LEVELS}] = await Promise.all([import('/js/check.js'), import('/js/lessons.js')]);
  return LEVELS.map(l => [l.id, b[l.id].error ? {win: false, msg: JSON.stringify(b[l.id].error)} : !b[l.id].table ? {win: false, msg: 'no table ' + JSON.stringify(b[l.id]).slice(0, 300)} : check(a[l.id].table, b[l.id].table, l.ordered)]); }"""
bad = 0
with sync_playwright() as p:
    b = p.chromium.launch(executable_path=shutil.which('google-chrome') or shutil.which('chromium'), args=['--no-sandbox']) if (shutil.which('google-chrome') or shutil.which('chromium')) else p.chromium.launch()
    pg = b.new_page(); pg.set_default_timeout(180000); pg.goto('http://127.0.0.1:8123/fonts/'); pg.on('console', lambda m: print('  browser:', m.text[:300]) if m.type == 'error' else None)
    out = {}
    for lang in ['sql', 'py', 'r']:
        try: r = pg.evaluate(JS, lang)
        except Exception as e: print(lang, 'FAILED', str(e)[:1500]); bad += 1; continue
        out[lang] = r['res']; print(f"{lang}: started in {r['boot']/1000:.1f}s, one run {r['last']:.0f}ms")
        for id, c in pg.evaluate(CHECK, [out['sql'], out[lang]]):
            if not c['win']: bad += 1; print('  MISMATCH', lang, id, c['msg'])
    b.close()
if not bad:
    ans = {k: {'cols': v['table']['cols'], 'rows': v['table']['rows']} for k, v in out['sql'].items()}
    open('www/js/answers.js', 'w').write('// Made by tools/test.py from the sample answers.\nexport const ANSWERS = ' + json.dumps(ans, separators=(',', ':')) + ';\n')
    print('All answers agree:', len(ans), 'levels x 3 languages', {k: len(v['rows']) for k, v in ans.items()})
sys.exit(bool(bad))
