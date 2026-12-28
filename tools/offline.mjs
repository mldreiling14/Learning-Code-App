// Lists every file with a fingerprint, so the phone can store the game and notice updates.
import { readFileSync, readdirSync, statSync, writeFileSync } from 'node:fs';
import { createHash } from 'node:crypto';
const walk = d => readdirSync('www/' + d, { withFileTypes: true }).flatMap(f => f.isDirectory() ? walk(d + f.name + '/') : [d + f.name]).sort();
const hash = fs => { const h = createHash('sha256'); for (const f of fs) h.update(f).update(readFileSync('www/' + f)); return h.digest('hex').slice(0, 12); };
const all = walk('').filter(f => !['sw.js', 'offline.json'].includes(f) && !f.startsWith('.')), isEng = f => /^engines\/(pyodide|webr|sql)\//.test(f);
const shell = all.filter(f => !isEng(f)), eng = all.filter(isEng), id = hash(eng);
// R's manuals, translations and spare fonts are loaded only if asked for, so they are not stored up front
const skip = /(help|doc|translations|proj|afm|tcltk)\.data\.gz$|share\/fonts\//;
writeFileSync('www/offline.json', JSON.stringify({ engines: id, files: eng.filter(f => !skip.test(f)).map(f => [f, statSync('www/' + f).size]) }));
writeFileSync('www/sw.js', readFileSync('tools/sw.template.js', 'utf8').replace('__SHELL__', hash([...shell]) + id.slice(0, 4)).replace('__ENGINES__', id).replace('__FILES__', JSON.stringify([...shell, 'offline.json'])));
console.log('Offline list ready:', shell.length, 'game files,', eng.filter(f => !skip.test(f)).length, 'engine files');
