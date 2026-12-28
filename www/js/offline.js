// Stores the language engines on the phone, a few files at a time, and picks up where it left off.
export const installed = matchMedia('(display-mode: standalone)').matches || navigator.standalone === true;
export const web = !window.Capacitor && 'serviceWorker' in navigator && 'caches' in window;
export async function start() { if (web) { try { await navigator.serviceWorker.register('sw.js'); await navigator.serviceWorker.ready; } catch (e) { console.warn(e); } } }
const list = async () => (await fetch('offline.json')).json();
export async function saved() { try { const l = await list(), c = await caches.open('nullline-engines-' + l.engines); const have = new Set((await c.keys()).map(r => r.url)); return l.files.every(f => have.has(new URL(f[0], location.href).href)); } catch { return false; } }
export async function download(onStep) {
  const l = await list(), c = await caches.open('nullline-engines-' + l.engines), have = new Set((await c.keys()).map(r => r.url));
  const total = l.files.reduce((n, f) => n + f[1], 0), left = l.files.filter(f => !have.has(new URL(f[0], location.href).href));
  let done = total - left.reduce((n, f) => n + f[1], 0); onStep(done / total);
  navigator.storage?.persist?.().catch(() => { });
  const next = async () => { for (let f; f = left.shift();) { const url = new URL(f[0], location.href).href; if (!await c.match(url)) { const r = await fetch(url); if (!r.ok) throw new Error(r.status); await c.put(url, r); } onStep((done += f[1]) / total); } };
  await Promise.all([next(), next(), next()]);
}
