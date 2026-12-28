// Copies the language engines and fonts into www/ so the app works offline. Run with: npm run setup
import { cpSync, mkdirSync, readdirSync, rmSync } from 'node:fs';
const nm = 'node_modules/', out = 'www/engines/';
for (const d of ['pyodide', 'webr', 'sql']) { rmSync(out + d, { recursive: true, force: true }); mkdirSync(out + d, { recursive: true }); }
for (const f of ['pyodide.mjs', 'pyodide.asm.mjs', 'pyodide.asm.wasm', 'pyodide-lock.json', 'python_stdlib.zip']) cpSync(nm + 'pyodide/' + f, out + 'pyodide/' + f);
for (const f of readdirSync('vendor/pyodide')) cpSync('vendor/pyodide/' + f, out + 'pyodide/' + f);
for (const f of ['webr.js', 'webr-worker.js', 'R.js', 'R.wasm', 'libRblas.so', 'libRlapack.so', 'vfs']) cpSync(nm + 'webr/dist/' + f, out + 'webr/' + f, { recursive: true });
for (const f of ['sql-wasm.js', 'sql-wasm.wasm']) cpSync(nm + 'sql.js/dist/' + f, out + 'sql/' + f);
cpSync('vendor/poorman/poorman.R', out + 'webr/poorman.R');  // dplyr verbs written in plain R
mkdirSync('www/fonts', { recursive: true });
const font = (pkg, file) => cpSync(`${nm}@fontsource/${pkg}/files/${file}`, 'www/fonts/' + file);
font('pixelify-sans', 'pixelify-sans-latin-500-normal.woff2'); font('pixelify-sans', 'pixelify-sans-latin-700-normal.woff2');
font('vt323', 'vt323-latin-400-normal.woff2'); font('jetbrains-mono', 'jetbrains-mono-latin-500-normal.woff2');
await import('./offline.mjs');
console.log('Everything is in www/');
