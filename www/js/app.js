import { STATIONS, LEVELS } from './lessons.js';
import { DATA } from './data.js';
import { ANSWERS } from './answers.js';
import { check } from './check.js';
import { PY } from './teach/py.js';
import { R } from './teach/r.js';
import { SQL } from './teach/sql.js';
import { RESULTS } from './teach/results.js';
import { makeEngine } from './engines.js';
import * as off from './offline.js';
import { banner, rail, scene, sprite } from './art.js';

const app = document.getElementById('app'), $ = s => app.querySelector(s), $$ = s => [...app.querySelectorAll(s)];
const esc = s => String(s).replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]);
const LANG = { py: 'Python', r: 'R', sql: 'SQL' }, KEYS = Object.keys(LANG);
const YARD = { id: 'yard', title: 'Free play', yard: true, head: 'Your data, your code', text: 'Every table is here, and you can load a CSV of your own. It stays on this device until you close the app.' }, TEACH = { py: PY, r: R, sql: SQL };

/* ---------- saved progress ---------- */
const store = window.Capacitor?.Plugins?.Preferences;   // iOS storage in the installed app
let S = { lang: 'py', done: {}, code: {}, helped: {} };
const read = async () => { let t = null; try { t = store ? (await store.get({ key: 'nullline' })).value : null; } catch { } try { t ||= localStorage.getItem('nullline'); } catch { } try { if (t) S = { ...S, ...JSON.parse(t) }; } catch { } };
let timer; const write = () => { clearTimeout(timer); const t = JSON.stringify(S); try { localStorage.setItem('nullline', t); } catch { } store?.set({ key: 'nullline', value: t }).catch(() => { }); };
const save = () => { clearTimeout(timer); timer = setTimeout(write, 300); };
document.addEventListener('visibilitychange', () => { if (document.hidden) write(); });
const won = (id, l) => S.done[id]?.[l], count = (st, l) => st.levels.filter(v => won(v.id, l)).length;
const xp = () => Object.values(S.done).reduce((n, d) => n + Object.values(d).reduce((a, v) => a + (v === 'clean' ? 30 : 10), 0), 0);

/* ---------- running code ---------- */
let eng = null, engLang = null, ready = null, mine = {}, busy = false;
const status = t => { const b = $('#run'); if (b && !busy) { b.disabled = !!t; b.textContent = t || 'Run'; } };
function wake(lang) {
  if (engLang === lang && ready) return ready;
  eng?.stop(); engLang = lang; const e = eng = makeEngine(lang, t => e === eng && status(t));
  status('Starting ' + LANG[lang]);
  return ready = e.init().then(() => e.load({ ...DATA, ...mine })).then(() => { if (e === eng) status(''); }).catch(x => { if (e !== eng) return; ready = null; engLang = null; status('Try starting again'); $('#run') && ($('#run').disabled = false); console.error(x); throw x; });
}
const halt = () => { eng?.stop(); eng = null; engLang = null; ready = null; };

/* ---------- screens ---------- */
let cur = null;
const langs = () => `<div class="langs">${KEYS.map(k => `<button data-lang-pick="${k}" aria-pressed="${S.lang === k}" style="--c:var(--${k})">${LANG[k]}</button>`).join('')}</div>`;
const paint = () => document.body.dataset.lang = S.lang;
function map() {
  cur = null; paint();
  const next = STATIONS.find(s => count(s, S.lang) < s.levels.length), x = xp();
  app.innerHTML = `<div class="scroll"><header class="sky"><h1>Null Line</h1><div class="lv">Level ${Math.floor(x / 150) + 1}<br>${x} points</div>${banner()}</header>
  <div class="map">${offCard()}${langs()}${STATIONS.map((s, i) => { const n = count(s, S.lang); return `<button class="stop${s === next ? ' next' : ''}" data-station="${s.id}">${rail(i, i === STATIONS.length - 1, KEYS.map(k => count(s, k) === s.levels.length))}<span><h2>${s.name}</h2><p>${s.about}</p><b>${n === s.levels.length ? 'Cleared in ' + LANG[S.lang] : `${n} of ${s.levels.length}`}</b></span>${sprite(s.levels.at(-1).foe, 'who')}</button>`; }).join('')}
  <button class="alt yard" data-yard>Free play yard</button>
  <div class="save"><h2>Progress backup</h2><p id="bk">Your wins and code live only on this phone. Save a copy now and then, to Files or iCloud.</p><div class="two"><button class="alt" data-backup>Save a copy</button><button class="alt" data-restore>Load a copy</button></div><input type="file" id="bkfile" accept=".json,application/json" hidden></div></div></div>`;
}
function station(id) {
  const s = STATIONS.find(v => v.id === id); cur = null; paint();
  app.innerHTML = `<header class="bar"><button data-map>Map</button><h1>${s.name}</h1><span style="width:62px"></span></header><div class="scroll"><div class="hero">${sprite(s.levels.at(-1).foe)}</div>
  <div class="list">${langs()}<p style="margin-top:14px">${s.about}. The three squares show which languages you have won in.</p>${s.levels.map(l => `<button class="lvl" data-level="${l.id}"><h3>${l.title}</h3><span>vs ${l.foe}</span><div class="dots" aria-label="Won in: ${KEYS.filter(k => won(l.id, k)).map(k => LANG[k]).join(', ') || 'none yet'}">${KEYS.map(k => `<i class="${won(l.id, k) ? 'on' : ''}" style="--c:var(--${k})"></i>`).join('')}</div></button>`).join('')}</div></div>`;
}
const keyrow = {
  py: ['Tab', '"', '(', ')', '[', ']', '.', ',', '=', '_', '==', '>=', '&', '~', '{', '}', ':', 'lambda d: ', '#'],
  r: ['Tab', '|>', '<-', '"', '(', ')', ',', '=', '_', '==', '>=', '~', '!', '$', 'c(', 'TRUE', '#'],
  sql: ['Tab', 'SELECT ', 'FROM ', 'WHERE ', "'", '(', ')', ',', '=', '_', '*', '>=', 'AS ', 'GROUP BY ', 'ORDER BY ', 'JOIN ', 'ON ', 'WITH ', '--']
};
const placeholder = { py: 'Type your Python here.\nEnd with the table you want to show.', r: 'Type your R here.\nEnd with the table you want to show.', sql: 'Type your SQL here.' };
const tabs = l => l.extra ? Object.keys(l.extra) : l.yard ? [...Object.keys(DATA), ...Object.keys(mine)] : l.tables;
const tableOf = n => cur?.l.extra?.[n] || mine[n] || DATA[n];
const cell = (v, k) => v == null ? `<td class="na">${S.lang === 'r' ? 'NA' : S.lang === 'py' ? 'NaN' : 'NULL'}</td>` : v === '' ? '<td class="na">blank</td>' : `<td${typeof v === 'number' ? ' class="n"' : ''}>${esc(typeof v === 'number' && !Number.isInteger(v) ? +v.toPrecision(6) : v)}</td>`;
const grid = (cols, rows, max, tap) => `<div class="wrap" tabindex="0"><table><thead><tr>${cols.map(c => `<th>${tap ? `<button data-ins="${esc(c)}">${esc(c)}</button>` : `<span>${esc(c)}</span>`}</th>`).join('')}</tr></thead><tbody>${rows.slice(0, max).map(r => `<tr>${r.map(v => cell(v)).join('')}</tr>`).join('')}</tbody></table></div>`;
function peek(n) {
  cur.tab = n; const t = tableOf(n);
  $('#peek').innerHTML = `<div class="tabs">${tabs(cur.l).map(k => `<button data-tab="${esc(k)}" aria-pressed="${k === n}">${esc(k)}</button>`).join('')}</div><p class="meta">${t.rows.length.toLocaleString('en-US')} rows. ${t.rows.length > 60 ? 'Showing the first 60. ' : ''}Tap a column to type its name.</p>${grid(t.cols, t.rows, 60, true)}`;
}
function level(l) {
  cur = { l, tab: tabs(l)[0], open: null }; paint();
  const yard = l.yard, k = l.id + '.' + S.lang;
  app.innerHTML = `<header class="bar"><button data-back>Back</button><h1>${l.title}</h1><button data-clear>Clear</button></header>
  <div class="scroll" id="page">${yard ? `<div class="task"><h2>${l.head}</h2><p>${l.text}</p></div>` : `<div class="scene" id="scene">${scene(l.foe)}<div class="foe">${l.foe}<div><i id="hp"></i></div></div></div><div class="task"><h2>${LANG[S.lang]} task</h2><p>${l.task}</p></div>`}
  <div class="pad">${langs()}</div><div class="pad" id="peek"></div>${yard && !l.extra ? '<div class="pad"><button class="alt" data-csv>Load a CSV</button><input type="file" id="csv" accept=".csv,text/csv" hidden></div>' : ''}
  <div class="pad"><div class="edit"><textarea id="code" aria-label="${LANG[S.lang]} code" placeholder="${placeholder[S.lang]}" spellcheck="false" autocapitalize="off" autocorrect="off" autocomplete="off"></textarea><pre id="hl" aria-hidden="true"></pre></div>
  ${yard ? '<div style="height:16px"></div>' : `<div class="help"${S.lang === 'r' ? ' style="grid-template-columns:repeat(2,minmax(0,1fr))"' : ''}><button data-help="tools">Tools</button>${S.lang === 'r' ? '' : '<button data-help="twin">See it in R</button>'}<button data-help="answer">Answer</button></div><div id="help"></div>`}</div></div>
  <div class="foot"><div class="keys">${keyrow[S.lang].map(t => `<button data-key="${esc(t)}">${esc(t.trim())}</button>`).join('')}</div><button class="big" id="run">Run</button></div>`;
  peek(cur.tab);
  const ta = $('#code'); ta.value = S.code[k] || (l.extra ? starter(l.from.id) : ''); light();
  ta.addEventListener('input', () => { fix(ta); S.code[k] = ta.value; save(); light(); show(); });
  ta.addEventListener('keydown', e => {
    if (e.key === 'Tab') { e.preventDefault(); insert('Tab'); }
    if (e.key === 'Enter' && (e.metaKey || e.ctrlKey)) { e.preventDefault(); go(); }
    else if (e.key === 'Enter' && !e.isComposing) { const b = ta.value.slice(0, ta.selectionStart).split('\n').pop(), pad = b.match(/^ */)[0] + (/[([{]$|\|>$|%>%$|:$/.test(b.trimEnd()) && !/^ +/.test(b) | /[([{:]$/.test(b.trimEnd()) ? '  ' : ''); if (pad) { e.preventDefault(); insert('\n' + pad); } }
  });
  ta.addEventListener('focus', () => { app.classList.add('typing'); setTimeout(show, 350); }); ta.addEventListener('blur', () => app.classList.remove('typing'));
  wake(S.lang).catch(() => { });
}
// iPhone keyboards swap in curly quotes and long dashes, which break code
function fix(ta) {
  const f = s => s.replace(/[\u201c\u201d\u201e]/g, '"').replace(/[\u2018\u2019]/g, "'").replace(/\u2014/g, '--').replace(/\u2013/g, '-').replace(/\u2026/g, '...').replace(/\u00a0/g, ' ');
  const v = f(ta.value); if (v === ta.value) return; const at = f(ta.value.slice(0, ta.selectionStart)).length; ta.value = v; ta.setSelectionRange(at, at);
}
function insert(t) {
  const ta = $('#code'); if (!ta) return; ta.focus({ preventScroll: true });
  if (t === 'Tab') t = '  ';
  else if (t === '|>' || t === '<-') t = (/(^|\s)$/.test(ta.value.slice(0, ta.selectionStart)) ? '' : ' ') + t + ' ';
  if (!document.execCommand('insertText', false, t)) { ta.setRangeText(t, ta.selectionStart, ta.selectionEnd, 'end'); ta.dispatchEvent(new Event('input')); }
}
const WORDS = {
  py: 'and|as|def|else|False|for|from|if|import|in|is|lambda|None|not|or|return|True|with|while', r: 'if|else|for|function|in|TRUE|FALSE|NA|NULL|library|while|return',
  sql: 'select|from|where|group|by|order|having|limit|join|left|inner|on|as|and|or|not|in|is|null|case|when|then|else|end|with|union|all|distinct|over|partition|desc|asc|like|between|cast|real|integer|text'
};
function color(code, lang) {
  const re = new RegExp(`(${lang === 'sql' ? '--' : '#'}[^\\n]*)|("(?:[^"\\\\\\n]|\\\\.)*"?|'(?:[^'\\\\\\n]|\\\\.)*'?)|\\b(${WORDS[lang]})\\b|\\b(\\d+(?:\\.\\d+)?)\\b|([A-Za-z_][\\w.]*(?=\\())|(\\|>|<-|%>%)`, lang === 'sql' ? 'gi' : 'g');
  let out = '', at = 0;
  for (const m of code.matchAll(re)) { out += esc(code.slice(at, m.index)) + `<span class="${m[1] ? 'c' : m[2] ? 's' : m[3] || m[6] ? 'k' : m[4] ? 'd' : 'f'}">${esc(m[0])}</span>`; at = m.index + m[0].length; }
  return out + esc(code.slice(at));
}
// Scroll so the line being typed sits above the keyboard. The hidden colored copy has the same text, so it tells us where the cursor is.
function show() {
  const ta = $('#code'), pg = $('#page'); if (!ta || document.activeElement !== ta) return;
  const w = document.createTreeWalker($('#hl'), NodeFilter.SHOW_TEXT); let at = ta.selectionStart, n; while ((n = w.nextNode()) && at > n.length) at -= n.length;
  let y = $('.edit').getBoundingClientRect().top + 27; if (n) { const r = document.createRange(); r.setStart(n, at); y = r.getBoundingClientRect().bottom || y; }
  const box = pg.getBoundingClientRect(); if (y <= box.bottom - 20 && y >= box.top + 30) return;
  const was = pg.scrollTop; pg.scrollTop += y - box.top - Math.min(130, box.height / 2);
  // iPhones leave the cursor where it was after a scroll, until the selection is set again
  if (pg.scrollTop !== was && !typingWord) requestAnimationFrame(() => { if (document.activeElement === ta) ta.setSelectionRange(ta.selectionStart, ta.selectionEnd); });
}
let typingWord = false; app.addEventListener('compositionstart', () => typingWord = true); app.addEventListener('compositionend', () => typingWord = false);
const light = () => {
  const ta = $('#code'), pg = $('#page'), top = pg.scrollTop; $('#hl').innerHTML = color(ta.value, S.lang) + '\n';
  ta.style.height = 'auto'; ta.style.height = ta.scrollHeight + 'px'; pg.scrollTop = top;   // grow with the code
};
// A lesson: the idea, a small table, then one step at a time with its real result
const shown = r => r.error ? `<div class="err">${esc(r.error)}</div>` : r.text != null ? `<pre class="outp">${esc(r.text)}</pre>` : !r.rows.length ? '<p class="meta">No rows come back.</p>'
  : `<div class="wrap ex"><table><thead><tr>${r.cols.map((c, i) => `<th><span${i < r.label ? ' class="lab"' : ''}>${esc(c) || '&nbsp;'}</span></th>`).join('')}</tr></thead><tbody>${r.rows.map(v => `<tr>${v.map((x, i) => i < r.label ? `<td class="lab">${esc(x)}</td>` : cell(x)).join('')}</tr>`).join('')}</tbody></table></div>`;
function lesson(id, note) {
  const T = TEACH[S.lang][id], O = RESULTS[id], code = c => `<pre class="ask">${color(c, S.lang)}</pre>`;
  return `<p>${esc(T.idea)}</p>${Object.entries(O.tables).map(([n, t]) => `<h3>${S.lang === 'sql' ? 'Table' : 'Example table'}: ${n}</h3>${shown(t)}`).join('')}
  ${T.steps.map(([say, c], i) => `<p class="say">${esc(say)}</p>${code(c)}${shown(O[S.lang].steps[i])}`).join('')}
  <h3>Watch out</h3><p>${esc(T.trap[0])}</p>${T.trap[1] ? code(T.trap[1]) + shown(O[S.lang].trap) : ''}
  <h3>${S.lang === 'r' ? 'For this level' : 'Coming from R'}</h3><p>${esc(note)}</p><button class="alt" data-try>Edit and run this example</button>`;
}
// The last step of a lesson, with any names that earlier steps saved
function starter(id) { const s = TEACH[S.lang][id].steps.map(x => x[1]), last = s.pop(); return [...(S.lang === 'sql' ? [] : s.filter(c => /<-|^[\w, ]+(\["\w+"\])? = /m.test(c)).map(c => c.replace(/\n\w+$/, ''))), last].join('\n'); }
function help(kind) {
  const L = cur.l[S.lang], box = $('#help'); cur.open = cur.open === kind ? null : kind;
  $$('[data-help]').forEach(b => b.setAttribute('aria-expanded', b.dataset.help === cur.open));
  const code = (c, l) => `<pre>${color(c, l)}</pre>`;
  box.innerHTML = !cur.open ? '' : `<div class="card">${kind === 'tools' ? lesson(cur.l.id, L.note)
    : kind === 'twin' ? code(cur.l.r.sol, 'r') : S.helped[cur.l.id + S.lang] || won(cur.l.id, S.lang) ? code(L.sol, S.lang) : '<p>Seeing the answer first earns 10 points in place of 30. You still have to type it.</p><button class="alt" data-reveal>Show the answer</button>'}</div>`;
  if (cur.open) box.scrollIntoView({ block: 'nearest', behavior: 'smooth' });
}

/* ---------- a run ---------- */
const TIPS = [
  [/could not find function "(.+?)"/, m => `R does not know ${m[1]}(). Check the spelling. This app carries the main tidyverse verbs, not every package.`],
  [/object '(.+?)' not found/, m => `Nothing is called ${m[1]}. Check the spelling, or put it in quotes if it is text.`],
  [/there is no column or name (.+)/, m => `There is no column called ${m[1]}. Check the spelling and capitals.`],
  [/name '(.+?)' is not defined/, m => `Nothing is called ${m[1]}. Column names go in quotes in Python.`],
  [/truth value of a Series|unsupported operand type\(s\) for &/, () => 'Use & and | between conditions, and put parentheses around each one.'],
  [/no such column: (.+)/, m => `There is no column called ${m[1]}. Text values need single quotes.`],
  [/no such table: (.+)/, m => `There is no table called ${m[1]}.`],
  [/no such function: (.+)/, m => `SQLite has no ${m[1]}().`],
  [/unexpected (end of input|symbol|string|numeric)|was never closed|incomplete input|unexpected EOF/, () => 'Something is unfinished. Look for a missing bracket, quote, comma or pipe.'],
  [/near "(.+?)": syntax error/, m => `SQL got lost at ${m[1]}. Check the comma or keyword just before it.`]
];
async function go() {
  const ta = $('#code'); if (!ta || busy) return; const { l } = cur, me = cur, lang = S.lang, code = ta.value, b = $('#run');
  if (!code.trim()) { ta.focus(); return; }
  ta.blur(); let slow;
  try {
    await wake(lang); if (cur !== me) return;
    if (l.extra && me.on !== eng) { await eng.load(l.extra); me.on = eng; if (cur !== me) return; }
    busy = true; b.disabled = true; b.textContent = 'Running';
    slow = setTimeout(() => { if (cur === me) { b.disabled = false; b.textContent = 'Stop'; } }, 4000);
    const res = await eng.run(code); if (cur !== me) return;
    result(l, lang, res);
  } catch (e) { if (cur === me) sheet(`<h2>${e.message === 'stopped' ? 'Stopped' : 'The engine tripped'}</h2><p class="msg">${e.message === 'stopped' ? 'Your code was taking a long time. Check for a loop that never ends or a join that matches too much.' : 'Something outside your code went wrong. Run it again to restart ' + LANG[lang] + '.'}</p>${e.message === 'stopped' ? '' : `<div class="err">${esc(e.message)}</div>`}`, back()); if (e.message !== 'stopped') halt(); }
  finally { clearTimeout(slow); busy = false; if (cur === me && $('#run')) status(''); }
}
const back = (t = 'Back to my code') => `<button class="big" data-close>${t}</button>`;
function sheet(body, acts) {
  $('.sheet')?.remove(); const sc = $('#scene'); if (sc) $('#page').scrollTop = 0;
  const d = document.createElement('section'); d.className = 'sheet'; d.setAttribute('role', 'dialog'); d.setAttribute('aria-label', 'Result');
  d.style.setProperty('--cut', sc ? Math.min(sc.getBoundingClientRect().bottom - app.getBoundingClientRect().top, app.clientHeight * .42) + 'px' : '25%');
  d.innerHTML = `<div class="scroll" tabindex="-1">${body}</div><div class="acts">${acts}</div>`; app.append(d); d.firstChild.focus({ preventScroll: true });
}
function result(l, lang, res) {
  const out = (res.out?.trim() ? `<pre class="outp">${esc(res.out.trim())}</pre>` : ''), tbl = res.table ? `<p class="meta">Your table: ${res.table.rows.length.toLocaleString('en-US')} ${res.table.rows.length === 1 ? 'row' : 'rows'}${res.table.rows.length > 100 ? ', first 100 shown' : ''}</p>${grid(res.table.cols, res.table.rows, 100)}` : '';
  if (res.error) {
    const tip = TIPS.map(([re, f]) => { const m = res.error.msg.match(re); return m && f(m); }).find(Boolean);
    return sheet(`<h2>${l.foe ? l.foe + ' dodged it' : 'That did not run'}</h2>${tip ? `<p class="msg">${esc(tip)}</p>` : ''}<div class="err">${res.error.line ? `Line ${res.error.line}. ` : ''}${esc(res.error.type + ': ' + res.error.msg)}</div>${out}`, back());
  }
  const none = `<p class="msg">${res.noshow ? 'It ran, but there is no table to look at. ' + (lang === 'sql' ? 'End with a SELECT.' : 'Put the name of your table on the last line.') : 'It ran, but the last line is not a table.'}</p>`;
  if (l.yard) return sheet(`<h2>Result</h2>${out}${tbl || (out ? '' : none)}`, back());
  if (!res.table) return sheet(`<h2>No hit yet</h2>${none}${out}`, back());
  const c = check(ANSWERS[l.id], res.table, l.ordered), hits = c.steps.filter(s => s.ok).length, sc = $('#scene');
  const steps = `<div class="steps">${c.steps.map(s => `<div class="${s.ok ? 'ok' : ''}">${s.name}<span hidden>${s.ok ? ' right' : ' not right yet'}</span></div>`).join('')}</div>`;
  if (c.win) { const h = S.helped[l.id + lang]; (S.done[l.id] ||= {})[lang] = won(l.id, lang) === 'clean' || !h ? 'clean' : 'helped'; write(); }
  const nx = LEVELS[LEVELS.findIndex(v => v.id === l.id) + 1], rest = KEYS.filter(k => !won(l.id, k));
  sheet(c.win ? `<h2>${l.foe} is beaten</h2>${steps}${out}${tbl}` : `<h2>${hits ? ['', 'One hit', 'Two hits'][hits] : 'Blocked'}</h2>${steps}<p class="msg">${esc(c.msg)}</p>${out}${tbl}`,
    c.win ? `${nx ? `<button class="big" data-level="${nx.id}">Next: ${nx.title}</button>` : '<button class="big" data-map>Back to the map</button>'}${rest.length ? `<div class="two">${rest.map(k => `<button class="alt" data-again="${k}">Try in ${LANG[k]}</button>`).join('')}</div>` : ''}<button data-close>Keep editing</button>` : back());
  sc.classList.remove('hit', 'gone'); requestAnimationFrame(() => { $('#hp').style.width = [100, 66, 33, 0][hits] + '%'; if (hits) sc.classList.add('hit'); if (c.win) sc.classList.add('gone'); });
}

/* ---------- offline and backup ---------- */
let offline = 'none', part = 0;   // none, tip, busy, failed, done
const offCard = () => offline === 'none' || offline === 'done' && !part ? '' : `<div class="box" id="off">${offText()}</div>`;
const offText = () => offline === 'tip' ? '<h2>Add it to your Home Screen</h2><p>On iPhone, open this page in Safari, tap Share, then Add to Home Screen. Open it from there so your progress stays in one place.</p>'
  : offline === 'busy' ? `<h2>Storing for offline: ${Math.floor(part * 100)}%</h2><p>Python, R and SQL are being saved to this phone. You can play now, but keep the app open.</p><div class="meter"><i style="width:${part * 100}%"></i></div>`
  : offline === 'failed' ? '<h2>Offline storage paused</h2><p>The connection dropped or storage is full. What is saved so far is kept.</p><button data-offline>Continue</button>' : '<h2>Ready for offline</h2><p>All three languages are on this phone now.</p>';
const offShow = () => { const b = $('#off'); if (b) b.innerHTML = offText(); else if ($('.map')) $('.map').insertAdjacentHTML('afterbegin', offCard()); };
async function storeAll() {
  offline = 'busy'; offShow(); let last = 0;
  try { await off.download(p => { part = p; if (p === 1 || performance.now() - last > 200) { last = performance.now(); offShow(); } }); offline = 'done'; } catch (e) { console.warn(e); offline = 'failed'; }
  offShow(); if (offline === 'done') setTimeout(() => { part = 0; $('#off')?.remove(); }, 5000);
}
async function setupOffline() {
  if (!off.web) return;
  if (!off.installed) { offline = 'tip'; offShow(); }
  await off.start(); if (off.installed && navigator.serviceWorker.controller) { if (await off.saved()) offline = 'done'; else storeAll(); }
}
async function backup() {
  const n = new Date(), day = `${n.getFullYear()}-${String(n.getMonth() + 1).padStart(2, '0')}-${String(n.getDate()).padStart(2, '0')}`;
  const file = new File([JSON.stringify({ app: 'null-line', ...S })], `null-line-${day}.json`, { type: 'application/json' });
  if (navigator.canShare?.({ files: [file] }) && matchMedia('(pointer:coarse)').matches) { try { await navigator.share({ files: [file] }); $('#bk').textContent = 'Copy saved.'; return; } catch (e) { if (e.name === 'AbortError') return; } }
  const a = document.createElement('a'); a.href = URL.createObjectURL(file); a.download = file.name; a.click(); setTimeout(() => URL.revokeObjectURL(a.href), 9000); $('#bk').textContent = 'Copy saved.';
}
async function restore(file) {
  try {
    const d = JSON.parse(await file.text()); if (d.app !== 'null-line' || !d.done) throw 0; let n = 0;
    for (const l of LEVELS) for (const k of KEYS) {
      const v = d.done[l.id]?.[k], c = d.code?.[l.id + '.' + k];
      if (['clean', 'helped'].includes(v) && won(l.id, k) !== 'clean' && won(l.id, k) !== v) { (S.done[l.id] ||= {})[k] = v; n++; }
      if (typeof c === 'string' && !S.code[l.id + '.' + k]) S.code[l.id + '.' + k] = c;
      if (d.helped?.[l.id + k]) S.helped[l.id + k] = 1;
    }
    for (const k of KEYS) { const c = d.code?.['yard.' + k]; if (typeof c === 'string' && !S.code['yard.' + k]) S.code['yard.' + k] = c; }
    write(); map(); $('#bk').textContent = `Loaded. ${n} ${n === 1 ? 'win' : 'wins'} added to what was here.`; $('.save').scrollIntoView();
  } catch { $('#bk').textContent = 'That file is not a Null Line backup.'; }
}

/* ---------- your own CSV ---------- */
function parse(text) {
  const rows = [[]]; let f = '', q = false; text = text.replace(/^\ufeff/, '').replace(/\r\n?/g, '\n');
  for (let i = 0; i < text.length; i++) { const c = text[i]; if (q) { if (c === '"') { if (text[i + 1] === '"') { f += '"'; i++; } else q = false; } else f += c; } else if (c === '"' && !f) q = true; else if (c === ',') { rows.at(-1).push(f); f = ''; } else if (c === '\n') { rows.at(-1).push(f); f = ''; rows.push([]); } else f += c; }
  if (f || rows.at(-1).length) rows.at(-1).push(f);
  const body = rows.filter(r => r.length > 1 || r[0]), seen = {}, cols = body.shift().map((c, i) => { c = c.trim() || 'column_' + (i + 1); seen[c] = (seen[c] || 0) + 1; return seen[c] > 1 ? c + '_' + seen[c] : c; });
  const num = cols.map((_, i) => body.some(r => r[i]?.trim()) && body.every(r => !r[i]?.trim() || /^-?(0|[1-9]\d*)?(\.\d+)?(e[+-]?\d+)?$/i.test(r[i].trim())));
  return { cols, types: num.map(n => n ? 'num' : 'text'), rows: body.map(r => cols.map((_, i) => num[i] ? (r[i]?.trim() ? Number(r[i]) : null) : r[i] ?? '')) };
}
async function csv(file) {
  let name = file.name.replace(/\.[^.]*$/, '').toLowerCase().replace(/[^a-z0-9]+/g, '_').replace(/^_+|_+$/g, ''); if (!/^[a-z]/.test(name)) name = 't_' + name; if (DATA[name]) name += '_mine';
  try { const t = parse(await file.text()); if (!t.rows.length) throw 0; mine[name] = t; if (cur?.l.id === 'yard') peek(name); const p = ready; if (p) { await p; await eng.load({ [name]: t }); } }
  catch { sheet('<h2>Could not read that file</h2><p class="msg">It needs to be a CSV with column names in the first row and at least one row of data.</p>', back('Close')); }
}

/* ---------- taps ---------- */
app.addEventListener('pointerdown', e => { if (e.target.closest('[data-key]') || (e.target.closest('[data-ins]') && document.activeElement?.id === 'code')) e.preventDefault(); });
app.addEventListener('mousedown', e => { if (e.target.closest('[data-key],[data-ins]')) e.preventDefault(); });
app.addEventListener('click', e => {
  const b = e.target.closest('button'); if (!b) return; const d = b.dataset;
  if (d.langPick || d.again) { S.lang = d.langPick || d.again; save(); const c = cur, st = $('.list') && lastStation; c ? (busy = false, level(c.l)) : st ? station(st) : map(); }
  else if (d.station) station(lastStation = d.station);
  else if (d.level) { const l = LEVELS.find(v => v.id === d.level); lastStation = l.station; busy = false; level(l); }
  else if ('map' in d) map();
  else if ('back' in d) { busy = false; cur.l.extra ? (level(cur.l.from), help('tools')) : cur.l.yard ? map() : station(lastStation); }
  else if ('yard' in d) level(YARD);
  else if (d.key) insert(d.key);
  else if (d.ins) insert(S.lang !== 'py' ? (/^[A-Za-z_]\w*$/.test(d.ins) ? d.ins : S.lang === 'r' ? '`' + d.ins + '`' : '"' + d.ins + '"') : (/["']$/.test($('#code').value.slice(0, $('#code').selectionStart)) ? d.ins : `"${d.ins}"`));
  else if (d.tab) peek(d.tab);
  else if (d.help) help(d.help);
  else if ('try' in d) { const from = cur.l; busy = false; level({ id: 'try-' + from.id, title: 'Try the example', yard: true, from, extra: RESULTS[from.id].tables, head: 'Change it and see', text: 'This is the example from the lesson. Edit anything and run it. Nothing here is scored.' }); }
  else if ('reveal' in d) { S.helped[cur.l.id + S.lang] = 1; save(); cur.open = null; help('answer'); }
  else if ('close' in d) { $('.sheet').remove(); $('#scene')?.classList.remove('hit', 'gone'); $('.edit').scrollIntoView({ block: 'center' }); }
  else if ('clear' in d) { const ta = $('#code'); if (ta.value) { ta.focus({ preventScroll: true }); ta.select(); if (!document.execCommand('delete')) { ta.value = ''; ta.dispatchEvent(new Event('input')); } } }
  else if ('backup' in d) backup();
  else if ('restore' in d) $('#bkfile').click();
  else if ('offline' in d) storeAll();
  else if ('csv' in d) $('#csv').click();
  else if (b.id === 'run') { if (busy) halt(); else go(); }
});
app.addEventListener('change', e => { if (e.target.id === 'csv' && e.target.files[0]) csv(e.target.files[0]); if (e.target.id === 'bkfile' && e.target.files[0]) restore(e.target.files[0]); });
let lastStation = 'load';
// Keep the key row above the iPhone keyboard
const vv = window.visualViewport, fit = () => { app.style.setProperty('--h', vv.height + 'px'); app.style.top = vv.offsetTop + 'px'; show(); };
document.fonts?.ready.then(() => $('#code') && light()); addEventListener('resize', () => $('#code') && light());
if (vv) { vv.addEventListener('resize', fit); vv.addEventListener('scroll', fit); fit(); }

await read(); map(); setupOffline();
