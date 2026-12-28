// Compares a player's table with the answer. Row order and column order only matter where the level says so.
const plural = (n, w) => `${n.toLocaleString('en-US')} ${w}${n === 1 ? '' : 's'}`;
const show = v => v == null ? 'a missing value' : typeof v === 'string' ? `"${v}"` : String(Math.round(v * 1000) / 1000);
export function check(want, got, ordered) {
  const steps = [{ name: 'Columns', ok: false }, { name: 'Rows', ok: false }, { name: 'Values', ok: false }];
  const fail = msg => ({ win: false, steps, msg });
  const missing = want.cols.filter(c => !got.cols.includes(c)), extra = got.cols.filter(c => !want.cols.includes(c));
  if (missing.length) {
    const near = missing.map(c => [c, extra.find(e => e.trim().toLowerCase() === c.toLowerCase())]).find(p => p[1]);
    return fail(near ? `Column names must match exactly: you have ${near[1]}, the task asks for ${near[0]}.` : `Missing ${missing.length > 1 ? 'columns' : 'column'}: ${missing.join(', ')}.${extra.length ? ` You have ${extra.join(', ')} instead.` : ''}`);
  }
  if (extra.length) return fail(`Drop the extra ${extra.length > 1 ? 'columns' : 'column'}: ${extra.join(', ')}.`);
  if (got.cols.length !== want.cols.length) return fail('Two columns have the same name.');
  steps[0].ok = true;
  if (got.rows.length !== want.rows.length) return fail(`You have ${plural(got.rows.length, 'row')}. The answer has ${want.rows.length.toLocaleString('en-US')}.`);
  steps[1].ok = true;
  const pos = want.cols.map(c => got.cols.indexOf(c)), G = got.rows.map(r => pos.map(i => typeof r[i] === 'boolean' ? +r[i] : r[i]));
  const kind = want.cols.map((_, i) => { const v = want.rows.map(r => r[i]).filter(x => x != null); return v.every(x => typeof x === 'number') ? (v.every(Number.isInteger) ? 'int' : 'dec') : 'text'; });
  for (let i = 0; i < kind.length; i++) if (kind[i] !== 'text') { const t = G.find(r => typeof r[i] === 'string'); if (t) return fail(`${want.cols[i]} should be a number, but yours is still text, such as ${show(t[i])}.`); }
  const same = (a, b, k) => a == null || b == null ? a == b : k === 'dec' ? Math.abs(a - b) <= Math.max(1e-6, Math.abs(a) * .005) : a === b;
  const bad = (A, B) => { for (let r = 0; r < A.length; r++) for (let c = 0; c < kind.length; c++) if (!same(A[r][c], B[r][c], kind[c])) return [r, c]; return null; };
  // Line rows up by their exact columns first, then by decimals
  const order = kind.map((k, i) => i).sort((a, b) => (kind[a] === 'dec') - (kind[b] === 'dec'));
  const cmp = (a, b) => { for (const i of order) { const x = a[i], y = b[i]; if (x === y || (x == null && y == null)) continue; if (x == null) return -1; if (y == null) return 1; return x < y ? -1 : 1; } return 0; };
  const W = [...want.rows].sort(cmp), S = [...G].sort(cmp), b = bad(W, S);
  if (b) {
    const col = kind.map((k, c) => W.filter((r, i) => !same(r[c], S[i][c], k)).length).map((n, c) => [n, c]).filter(p => p[0]);
    if (col.length === 1) { const [n, c] = col[0], r = S.find((x, i) => !same(W[i][c], x[c], kind[c])), id = c ? 0 : -1; return fail(`${want.cols[c]} is off in ${plural(n, 'row')}. ${id === 0 && r[0] != null ? `For ${want.cols[0]} ${show(r[0])} you have ${show(r[c])}.` : `One of yours is ${show(r[c])}.`}`); }
    const seen = kind.map((_, c) => { const have = new Set(want.rows.map(r => r[c])); return kind[c] === 'dec' ? null : G.map(r => r[c]).find(v => !have.has(v)); }), c = seen.findIndex(v => v !== undefined && v !== null);
    return fail(c >= 0 ? `Some values are off. ${want.cols[c]} has ${show(seen[c])}, which is not in the answer.` : `The rows do not match the answer. Check ${col.map(p => want.cols[p[1]]).join(', ')}.`);
  }
  if (ordered && bad(want.rows, G)) return fail('Right rows, wrong order. Check your sort.');
  steps[2].ok = true;
  return { win: true, steps, msg: '' };
}
