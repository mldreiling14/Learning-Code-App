import { loadPyodide } from './pyodide/pyodide.mjs';
let py, run;
const base = new URL('./pyodide/', self.location.href).href;
const PRELUDE = `
import json, io, sys, ast, traceback, warnings
import numpy as np, pandas as pd
_store = {}
def _load(txt):
    for name, t in json.loads(txt).items():
        cols = list(zip(*t["rows"])) if t["rows"] else [[] for _ in t["cols"]]
        d = {}
        for c, k, v in zip(t["cols"], t["types"], cols):
            d[c] = pd.to_numeric(pd.Series(list(v), dtype="object"), errors="coerce") if k == "num" else pd.Series(list(v), dtype="str")
        _store[name] = pd.DataFrame(d, columns=t["cols"])
def _table(v):
    if isinstance(v, pd.Series): v = v.to_frame(v.name if v.name is not None else "value")
    if not isinstance(v, pd.DataFrame): return None
    if not (isinstance(v.index, pd.RangeIndex) or (v.index.nlevels == 1 and v.index.name is None)):
        v = v.reset_index(allow_duplicates=True)
    if v.columns.nlevels > 1: v = v.set_axis(["_".join(str(p) for p in c if p != "") for c in v.columns], axis=1)
    out = []
    for i in range(v.shape[1]):
        s = v.iloc[:, i]
        if pd.api.types.is_datetime64_any_dtype(s): col = [None if pd.isna(x) else x.strftime("%Y-%m-%d") for x in s]
        elif pd.api.types.is_bool_dtype(s): col = [None if pd.isna(x) else bool(x) for x in s]
        elif pd.api.types.is_numeric_dtype(s): col = [None if pd.isna(x) or np.isinf(x) else (int(x) if float(x).is_integer() else float(x)) for x in s]
        else: col = [None if (not isinstance(x, (list, dict, tuple, set, np.ndarray)) and pd.isna(x)) else (x if isinstance(x, (int, float, str, bool)) else (x.strftime("%Y-%m-%d") if hasattr(x, "strftime") else str(x))) for x in s]
        out.append(col)
    return {"cols": [str(c) for c in v.columns], "rows": [list(r) for r in zip(*out)] if out else []}
def _run(code):
    env = {"pd": pd, "np": np, "__name__": "__main__"}
    for k, d in _store.items(): env[k] = d.copy()
    buf, res, old = io.StringIO(), {"out": "", "table": None, "error": None}, sys.stdout
    sys.stdout = buf
    try:
        with warnings.catch_warnings(record=True):
            tree = ast.parse(code, "your code")
            last = tree.body.pop() if tree.body and isinstance(tree.body[-1], ast.Expr) else None
            exec(compile(tree, "your code", "exec"), env)
            if last is not None:
                v = eval(compile(ast.Expression(last.value), "your code", "eval"), env)
                res["table"] = _table(v)
                if res["table"] is None and v is not None: print(v if isinstance(v, (np.generic, np.ndarray)) else repr(v))
            elif tree.body: res["noshow"] = True
    except BaseException as e:
        line = getattr(e, "lineno", None) if isinstance(e, SyntaxError) else None
        if line is None:
            for f in traceback.extract_tb(e.__traceback__):
                if f.filename == "your code": line = f.lineno
        msg = e.msg if isinstance(e, SyntaxError) else (str(e).strip().split("\\n")[0] if not isinstance(e, KeyError) else "there is no column or name " + str(e))
        res["error"] = {"type": type(e).__name__, "msg": msg, "line": line}
    finally:
        sys.stdout = old
    res["out"] = buf.getvalue()[:4000]
    return json.dumps(res)
`;
self.onmessage = async ({ data: m }) => {
  try {
    if (m.op === 'init') {
      postMessage({ step: 'Starting Python' });
      py = await loadPyodide({ indexURL: base, packageBaseUrl: base });
      postMessage({ step: 'Loading pandas' });
      await py.loadPackage('pandas', { messageCallback() {}, errorCallback() {} });
      await py.runPythonAsync(PRELUDE);
      run = py.globals.get('_run');
      postMessage({ id: m.id, ok: true });
    } else if (m.op === 'load') { py.globals.get('_load')(JSON.stringify(m.tables)); postMessage({ id: m.id, ok: true }); }
    else postMessage({ id: m.id, ok: true, res: JSON.parse(run(m.code)) });
  } catch (e) { postMessage({ id: m.id, ok: false, error: String(e?.message || e) }); }
};
