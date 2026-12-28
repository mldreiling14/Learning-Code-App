// Pixel art, drawn from letter grids. Each letter is a color in the palette.
const PAL = { k: '#10231F', s: '#F3C79B', r: '#D93A3A', b: '#2F5BD0', w: '#FFFFFF', y: '#FFE27A', h: '#6B3B1F', o: '#F29B38' };
const G = {
  hero: ['...kkkkkk.....', '..khhhhhhk..w.', '..khhhhhhk..w.', '..khsssshk..w.', '..kskssksk..w.', '..ksssssk...w.', '...kkkkk...yyy', '..krrrrrk...y.', '.ksrrrrrskkks.', '.ksrrrrrsssk..', '..kyyyyyk.....', '..kbbbbbk.....', '..kbbkbbk.....', '..kbbkbbk.....', '..kkkkkkk.....'],
  ghost: ['......kkkkkk......', '....kkppppppkk....', '...kppppppppppk...', '..kppppppppppppk..', '..kppkkppppkkppk..', '.kpppkwppppkwpppk.', '.kpppkkppppkkpppk.', '.kppppppppppppppk.', '.kppppkkkkkkppppk.', '.kpppkkkkkkkkpppk.', '.kpppkkkkkkkkpppk.', '.kppppkkkkkkppppk.', '.kppppppppppppppk.', '.kddddddddddddddk.', '.kddkkdddddkkdddk.', '..kk..kkkkk..kkk..'],
  slime: ['..................', '..................', '..................', '.......kkkk.......', '.....kkppppkk.....', '....kpwwpppppk....', '...kppwpppppppk...', '..kppppppppppppk..', '..kppkkppppkkppk..', '.kpppkwppppkwpppk.', '.kpppkkppppkkpppk.', '.kppppppkkppppppk.', 'kppppppppppppppppk', 'kddddddddddddddddk', '.kddddddddddddddk.', '..kkkkkkkkkkkkkk..'],
  bat: ['..................', 'kk..............kk', 'kpkk...k..k...kkpk', 'kpppk.kpkkpk.kpppk', 'kppppkkppppkkppppk', 'kpppppkppppkpppppk', 'kppppkwkppkwkppppk', 'kpkppkkkppkkkppkpk', 'kk.kppppppppppk.kk', '....kppwkkwppk....', '.....kppppppk.....', '.....kddddddk.....', '......kddddk......', '......kdkkdk......', '......kk..kk......', '..................'],
  spike: ['.........k........', '........kpk.......', '...k....kpk....k..', '..kpk..kpppk..kpk.', '..kppkkkpppkkkppk.', '...kpppppppppppk..', '...kpppppppppppk..', '..kppkkppppkkpppk.', 'kkpppkwppppkwppppk', 'kppppkkppppkkpppkk', '.kkpppppppppppkk..', '...kpppkkkkpppk...', '...kpppppppppppk..', '..kddddddddddddk..', '..kddkkddddkkddk..', '..kkk.kkkkk..kkk..']
};
const CROWN = ['....y..yy..y....', '....yyyyyyyy....', '....yryyyyry....'];
export const FOES = {
  'Clutter': ['slime', '#C7A6F2', '#8A63C4'], 'Smudge': ['slime', '#D9B06A', '#A87838'], 'Null': ['ghost', '#FF8FB0', '#E0457A'], 'Copycat': ['bat', '#7FD6C2', '#3F9C88'],
  'Grime King': ['slime', '#B7D46A', '#7C9A34', 1], 'Tangle': ['bat', '#F2A35E', '#BF6A28'], 'Orphan': ['ghost', '#A9DDF2', '#4E9CC0'], 'Spike': ['spike', '#FF9C7A', '#D9552E'], 'The Null King': ['ghost', '#F5F0FF', '#A99CCB', 1]
};
const draw = (grid, pal, ox, oy) => {
  const by = {};
  grid.forEach((row, y) => { for (let x = 0; x < row.length;) { const c = row[x]; let n = 1; while (row[x + n] === c) n++; if (pal[c]) (by[c] ||= []).push(`M${ox + x} ${oy + y}h${n}v1h-${n}z`); x += n; } });
  return Object.entries(by).map(([c, d]) => `<path fill="${pal[c]}" d="${d.join('')}"/>`).join('');
};
export const foe = (name, x = 0, y = 0) => { const [g, p, d, king] = FOES[name]; return draw(G[g], { ...PAL, p, d }, x, y) + (king ? draw(CROWN, PAL, x + 1, y + (g === 'slime' ? 0 : -3)) : ''); };
export const hero = (x, y) => draw(G.hero, PAL, x, y);
export const sprite = (name, cls = '') => `<svg class="${cls}" viewBox="0 -4 18 21" shape-rendering="crispEdges" aria-hidden="true">${foe(name)}</svg>`;
const hills = '<path d="M0 24V18H8V13H16V17H26V21H38V16H46V12H56V17H66V14H78V24z" fill="#1F5248"/>';
export const scene = name => `<svg viewBox="0 0 78 40" shape-rendering="crispEdges" role="img" aria-label="The hero faces ${name}"><rect width="78" height="40" fill="#2C6E63"/>${hills}<rect y="24" width="78" height="16" fill="#8CC152"/><rect y="37" width="78" height="3" fill="#5F9A3A"/><path d="M50 36h20v1H50zM9 37h15v1H9z" fill="#4B7D2D"/>${hero(9, 22)}<g class="mon">${foe(name, 51, 20)}</g></svg>`;
const LINES = ['#6CB8FF', '#FFE27A', '#FF8A6B'];
const car = (x, c) => `<path fill="${c}" d="M${x} 25h17v9h-17z"/><path fill="#E9F5C9" d="M${x + 2} 27h3v3h-3zM${x + 7} 27h3v3h-3zM${x + 12} 27h3v3h-3z"/><path fill="#10231F" d="M${x + 2} 34h4v2h-4zM${x + 11} 34h4v2h-4z"/>`;
export const banner = () => `<svg viewBox="0 0 78 39" shape-rendering="crispEdges" role="img" aria-label="A pixel train with three cars crosses a field while Null floats nearby"><rect x="0" y="4" width="78" height="20" fill="#2C6E63"/>${hills}<rect y="24" width="78" height="15" fill="#8CC152"/><rect y="36" width="78" height="1" fill="#E9F5C9"/><rect y="37" width="78" height="2" fill="#5F9A3A"/>${car(2, LINES[2])}${car(20, LINES[1])}${car(38, LINES[0])}<path fill="#10231F" d="M19 32h1v1h-1zM37 32h1v1h-1z"/><path fill="#FFE27A" d="M55 30h2v2h-2z"/>${foe('Null', 59, 19)}</svg>`;
// One stretch of track per station: three lines that sway side to side, with a stop across them
export const rail = (i, last, done) => {
  const x = [22, 34, 26, 40, 28, 36, 30, 30], a = x[i], b = x[i + 1], m = (p, q, o) => `M${p + o} 0V18L${q + o} 66V92`;
  const from = i ? (x[i - 1] + a) / 2 : a, P = (o, c, k) => `<path d="${i ? `M${from + o} 0L${a + o} 34` : `M${a + o} 34`}V58${last ? '' : `L${(a + b) / 2 + o} 92`}" stroke="${c}" stroke-width="9" fill="none" opacity="${done[k] ? 1 : .55}"/>`;
  return `<svg class="rail" viewBox="0 0 108 92" preserveAspectRatio="none" aria-hidden="true">${LINES.map((c, k) => P(k * 11, c, k)).join('')}<rect x="${a - 10}" y="34" width="42" height="24" fill="#10231F"/><rect x="${a - 6}" y="38" width="34" height="16" fill="${done.every(Boolean) ? '#8CC152' : '#E9F5C9'}"/></svg>`;
};
