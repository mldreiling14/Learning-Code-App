importScripts('./sql/sql-wasm.js');
let SQL, tables = {};
const q = s => '"' + s.replace(/"/g, '""') + '"';
self.onmessage = async ({ data: m }) => {
  try {
    if (m.op === 'init') { SQL = await initSqlJs({ locateFile: f => './sql/' + f }); postMessage({ id: m.id, ok: true }); }
    else if (m.op === 'load') { Object.assign(tables, m.tables); postMessage({ id: m.id, ok: true }); }
    else {
      const db = new SQL.Database(), res = { out: '', table: null, error: null };
      try {
        db.run('BEGIN');
        for (const [name, t] of Object.entries(tables)) {
          db.run(`CREATE TABLE ${q(name)} (${t.cols.map((c, i) => q(c) + (t.types[i] === 'num' ? ' NUMERIC' : ' TEXT')).join(', ')})`);
          const st = db.prepare(`INSERT INTO ${q(name)} VALUES (${t.cols.map(() => '?').join(',')})`);
          for (const r of t.rows) st.run(r);
          st.free();
        }
        db.run('COMMIT');
        for (const st of db.iterateStatements(m.code)) {
          const cols = st.getColumnNames(), rows = [];
          while (st.step()) rows.push(st.get());
          if (cols.length) res.table = { cols, rows };
        }
        if (!res.table) res.noshow = true;
      } catch (e) { res.error = { type: 'SQL error', msg: String(e.message || e), line: null }; }
      db.close(); postMessage({ id: m.id, ok: true, res });
    }
  } catch (e) { postMessage({ id: m.id, ok: false, error: String(e?.message || e) }); }
};
