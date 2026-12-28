// Serves the game from the phone. tools/offline.mjs fills in the two versions.
const SHELL = 'nullline-shell-__SHELL__', ENGINES = 'nullline-engines-__ENGINES__', FILES = __FILES__;
// Some hosts redirect index.html to the plain address. A page can't be opened from a redirected copy, so store a clean one.
const store = async (c, f) => {
  const r = await fetch(f === 'index.html' ? './' : f, { cache: 'reload' }); if (!r.ok) throw new Error(f + ' ' + r.status);
  await c.put(f, r.redirected ? new Response(await r.blob(), { headers: { 'Content-Type': r.headers.get('Content-Type') || '' } }) : r);
};
self.addEventListener('install', e => e.waitUntil(caches.open(SHELL).then(c => Promise.all(FILES.map(f => store(c, f)))).then(() => self.skipWaiting())));
self.addEventListener('activate', e => e.waitUntil(caches.keys().then(ks => Promise.all(ks.filter(k => k.startsWith('nullline-') && k !== SHELL && k !== ENGINES).map(k => caches.delete(k)))).then(() => self.clients.claim())));
self.addEventListener('fetch', e => {
  const u = new URL(e.request.url); if (e.request.method !== 'GET' || !u.href.startsWith(self.registration.scope)) return;
  const path = u.href.slice(self.registration.scope.length).split(/[?#]/)[0] || 'index.html', key = new URL(path, self.registration.scope).href;
  e.respondWith((async () => {
    const hit = await (await caches.open(SHELL)).match(key) || await (await caches.open(ENGINES)).match(key); if (hit) return hit;
    const res = await fetch(e.request);
    if (res.status === 200 && /^engines\/(pyodide|webr|sql)\//.test(path)) { const copy = res.clone(); e.waitUntil(caches.open(ENGINES).then(c => c.put(key, copy)).catch(() => { })); }
    return res;
  })());
});
