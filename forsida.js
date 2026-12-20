// Forsíðan. G (gögnin) kemur úr R/forsida_gogn.R gegnum index.qmd.
const NU = 'KF24', HAMARK = 48;
const R = [
  {k:'atvinnuleysi', t:'Atvinnuleysi', e:'pp', n:1, tl:'Hlutfall af vinnuafli, leitni', te:'%'},
  {k:'verdlag', t:'Verðlag', e:'%', n:1, tt:'Verðbólga', tl:'Breyting vísitölu neysluverðs á 12 mánuðum', te:'%'},
  {k:'vextir', t:'Meginvextir', e:'pp', n:2, tl:'Meginvextir Seðlabankans í lok mánaðar', te:'%'},
  {k:'starfandi', t:'Hlutfall starfandi', e:'pp', n:1, tl:'Hlutfall af mannfjölda 16–74 ára, leitni', te:'%'},
  {k:'kaupmattur', t:'Kaupmáttur á mann', e:'%', n:1, q:1, tl:'Vísitala, 4. ársfjórðungur 2024 = 100', te:''},
  {k:'vlf', t:'Landsframleiðsla á mann', e:'%', n:1, q:1, tl:'Vísitala, 4. ársfjórðungur 2024 = 100', te:''}
];
const MAN = ['janúar','febrúar','mars','apríl','maí','júní','júlí','ágúst','september','október','nóvember','desember'];
const $ = id => document.getElementById(id);
const arr = v => Array.isArray(v) ? v : [v];
const st = Object.fromEntries(G.stjornir.map(s => [s.id, s]));
for (const r of R) for (const id in G.radir[r.k]) { const s = G.radir[r.k][id]; for (const k in s) s[k] = arr(s[k]); }

const el = (t, a = {}, x) => { const e = document.createElementNS('http://www.w3.org/2000/svg', t); for (const k in a) e.setAttribute(k, a[k]); if (x != null) e.textContent = x; return e; };
const h = (t, c, x) => { const e = document.createElement(t); if (c) e.className = c; if (x != null) e.textContent = x; return e; };
const tala = (v, n) => (/[1-9]/.test(Math.abs(v).toFixed(n)) && v < 0 ? '−' : '') + Math.abs(v).toFixed(n).replace('.', ',');
const br = (v, r) => { const t = tala(v, r.n); return (v > 0 && /[1-9]/.test(t) ? '+' : '') + t + (r.e === '%' ? '%' : ''); };
const eind = r => r.e === '%' ? '' : ' pr.st.';
const tid = iso => { const [y, m] = iso.split('-'); return +y + (m - 1) / 12; };
const dags = (iso, q) => { const [y, m] = iso.split('-'); return q ? ((m - 1) / 3 + 1) + '. ársfj. ' + y : MAN[m - 1] + ' ' + y; };
const endar = s => { if (!s.lok) return null; const d = new Date(s.lok); d.setUTCDate(d.getUTCDate() + 1); return d.toISOString().slice(0, 10); };
const ar = s => { const a = s.upphaf.slice(0, 4), b = endar(s)?.slice(0, 4); return !b ? a + '–' : a === b ? a : a + '–' + b; };
const nu = r => { const s = G.radir[r.k][NU]; return {m: s.m.at(-1), d: s.d.at(-1), a: s.stig[0], b: s.stig.at(-1)}; };
const gildi = (r, id, m) => { const s = G.radir[r.k][id], i = s ? s.m.indexOf(m) : -1; return i < 0 ? null : s.d[i]; };
const litur = id => `var(--${id})`;   // fastur litur hverrar stjórnar, skilgreindur í styles.css
const dofi = id => val && id !== val && id !== NU ? .2 : 1;
const lina = (xs, ys) => xs.map((x, i) => (i ? 'L' : 'M') + x.toFixed(1) + ' ' + ys[i].toFixed(1)).join('');
const merki = (a, b) => { const raw = (b - a) / 5, p = 10 ** Math.floor(Math.log10(raw)), s = [1, 2, 2.5, 5, 10].map(x => x * p).find(x => x >= raw), o = []; for (let t = Math.ceil(a / s - 1e-9) * s; t <= b + 1e-9; t += s) o.push(+t.toFixed(6)); return o; };

let r = R[0], syn = 'sam', val = null, man = null, geo = null;

// Inngangur ----
{
  const f = k => nu(R.find(x => x.k === k)), v = f('verdlag'), w = f('vextir'), u = f('atvinnuleysi'), k = f('kaupmattur'), b = x => h('b', '', x);
  $('lede').append('Frá því að stjórn Kristrúnar Frostadóttur tók við í ' + dags(st[NU].upphaf) + ' hefur atvinnuleysi farið úr ', b(tala(u.a, 1) + '%'), ' í ', b(tala(u.b, 1) + '%'),
    ' og verðlag ' + (v.d > 0 ? 'hækkað' : 'lækkað') + ' um ', b(tala(Math.abs(v.d), 1) + '%'), '. Meginvextir eru ', b(tala(w.b, 2) + '%'), ', voru ', b(tala(w.a, 2) + '%'),
    ', og kaupmáttur á mann hefur ' + (k.d > 0 ? 'aukist' : 'minnkað') + ' um ', b(tala(Math.abs(k.d), 1) + '%'), '.');
}

// Spjöld ----
const spjold = R.map(x => {
  const b = h('button'); b.type = 'button';
  const t = h('span', 't', br(nu(x).d, x)); if (eind(x)) t.append(h('small', '', eind(x)));
  const s = el('svg', {viewBox: '0 0 100 34', preserveAspectRatio: 'none', 'aria-hidden': 'true'}), d = G.radir[x.k][NU];
  const lo = Math.min(0, ...d.d), hi = Math.max(0, ...d.d), y = v => 30 - (v - lo) / (hi - lo || 1) * 26;
  s.append(el('line', {x1: 0, x2: 100, y1: y(0), y2: y(0), stroke: 'var(--axis)', 'vector-effect': 'non-scaling-stroke'}),
    el('path', {d: lina(d.m.map(m => m / d.m.at(-1) * 100), d.d.map(y)), fill: 'none', stroke: 'var(--now)', 'stroke-width': 2, 'vector-effect': 'non-scaling-stroke'}));
  b.append(h('span', 'n', x.t), t, s);
  b.onclick = () => { r = x; man = null; teikna(); };
  $('spjold').append(b); return b;
});

// Aðalgraf ----
function rammi(lo, hi, vinstri, haegri, efst) {
  const g = $('graf'), W = g.clientWidth || 700, H = g.clientHeight || 470, b = 44;
  const y = v => efst + (hi - v) / (hi - lo) * (H - efst - b);
  g.setAttribute('viewBox', `0 0 ${W} ${H}`); g.replaceChildren();
  return {g, W, H, b, y, l: vinstri, rt: haegri, t: efst, lo, hi};
}
function yas(c, ein, null0) {
  for (const k of merki(c.lo, c.hi)) c.g.append(
    el('line', {x1: c.l, x2: c.W - c.rt, y1: c.y(k), y2: c.y(k), stroke: null0 && k === 0 ? 'var(--axis)' : 'var(--grid)', 'stroke-width': null0 && k === 0 ? 1.5 : 1}),
    el('text', {x: c.l - 8, y: c.y(k) + 4, 'text-anchor': 'end'}, (k < 0 ? '−' : '') + String(Math.abs(k)).replace('.', ',') + ein));
}

function samanburdur() {
  const S = G.radir[r.k], n = nu(r), mjo = $('graf').clientWidth < 560;
  let lo = Math.min(0, ...Object.values(S).flatMap(s => s.d)), hi = Math.max(0, ...Object.values(S).flatMap(s => s.d));
  const p = (hi - lo) * .05; lo -= p; hi += p;
  const c = rammi(lo, hi, 44, mjo ? 102 : 118, 12), x = m => c.l + m / HAMARK * (c.W - c.l - c.rt);
  yas(c, r.e === '%' ? '%' : '', true);
  for (const m of [0, 12, 24, 36, 48]) c.g.append(el('text', {x: x(m), y: c.H - c.b + 20, 'text-anchor': 'middle'}, m));
  c.g.append(el('text', {x: (c.l + c.W - c.rt) / 2, y: c.H - 4, 'text-anchor': 'middle'}, 'Mánuðir í embætti'));
  const rada = id => id === NU ? 2 : id === val ? 1 : 0, ids = Object.keys(S).sort((a, b) => rada(a) - rada(b));
  for (const id of ids) c.g.append(el('path', {d: lina(S[id].m.map(x), S[id].d.map(c.y)), fill: 'none', stroke: litur(id), opacity: dofi(id), 'stroke-width': id === NU ? 4 : id === val ? 3 : 2, 'stroke-linejoin': 'round', 'stroke-linecap': 'round'}));
  // Nöfn við línuenda: í hægri spássíu ef stjórnin sat nær allt tímabilið, annars við endapunktinn
  const haegri = ids.filter(id => S[id].m.at(-1) >= 40).map(id => ({id, x: x(S[id].m.at(-1)), y0: c.y(S[id].d.at(-1))})).sort((a, b) => a.y0 - b.y0);
  haegri.forEach((o, i) => { o.y = i ? Math.max(o.y0, haegri[i - 1].y + 17) : o.y0; });
  for (let i = haegri.length - 1, max = c.H - c.b - 4; i >= 0; i--, max = haegri[i + 1].y - 17) haegri[i].y = Math.min(haegri[i].y, max);
  const X = c.W - c.rt + 14;
  for (const o of haegri) c.g.append(el('path', {d: `M${o.x + 3} ${o.y0}L${X - 4} ${o.y}`, stroke: litur(o.id), opacity: .5 * dofi(o.id), fill: 'none'}), el('text', {x: X, y: o.y + 4, opacity: Math.max(.5, dofi(o.id)), class: 'm' + (rada(o.id) ? ' s' : '')}, st[o.id].stutt));
  for (const id of ids) {
    const s = S[id], m = s.m.at(-1); if (m >= 40 || (id === 'BB17' && id !== val)) continue;
    const upp = s.d.at(-1) >= s.d[Math.max(0, s.d.length - 4)], yy = c.y(s.d.at(-1)) + (id === NU && !upp ? 22 : id === NU ? -12 : 4);
    c.g.append(el('text', {x: x(m) + (id === NU ? 2 : 8), y: Math.max(14, yy), opacity: Math.max(.5, dofi(id)), class: 'm' + (rada(id) ? ' s' : '')}, st[id].stutt + (id === NU ? ' ' + br(s.d.at(-1), r) : '')));
  }
  c.g.append(el('circle', {cx: x(n.m), cy: c.y(n.d), r: 5.5, fill: 'var(--now)', stroke: 'var(--surface)', 'stroke-width': 2}));
  const hl = el('line', {y1: c.t, y2: c.H - c.b, stroke: 'var(--ink2)', visibility: 'hidden'}), punktar = el('g'); c.g.append(hl, punktar);
  const skref = r.q ? 3 : 1;
  geo = {
    skref, sjalf: n.m, max: HAMARK,
    fra: px => Math.max(0, Math.min(HAMARK, Math.round((px - c.l) / (c.W - c.l - c.rt) * HAMARK / skref) * skref)),
    syna(m) {
      hl.setAttribute('visibility', m == null ? 'hidden' : 'visible'); punktar.replaceChildren();
      if (m != null) { hl.setAttribute('x1', x(m)); hl.setAttribute('x2', x(m)); for (const id of ids) { const v = gildi(r, id, m); if (v != null) punktar.append(el('circle', {cx: x(m), cy: c.y(v), r: 4, fill: litur(id), opacity: dofi(id), stroke: 'var(--surface)', 'stroke-width': 1.5})); } }
      listi(m ?? n.m);
    },
    naest(m, py) { let b = null; for (const id of ids) { const v = gildi(r, id, m); if (v == null || id === NU) continue; const d = Math.abs(c.y(v) - py); if (d < 24 && (!b || d < b.d)) b = {id, d}; } return b?.id; }
  };
  $('titill').textContent = r.t; $('undirtitill').textContent = 'Breyting frá upphafi stjórnar' + (r.e === '%' ? ', %' : ', prósentustig') + '. Nýjasta tala: ' + dags(G.sidast[r.k], r.q) + '.';
  $('graf').setAttribute('aria-label', `${r.t}: ${br(n.d, r)}${eind(r)} eftir ${n.m} mánuði. Örvalyklar færa mánuðinn.`);
  geo.syna(man);
}

function listi(m) {
  const S = G.radir[r.k], alls = Object.values(S).flatMap(s => s.d), lo = Math.min(0, ...alls), hi = Math.max(0, ...alls), pc = v => v / (hi - lo) * 100, nl = -pc(lo);
  $('rodtitill').textContent = m === 0 ? 'Við upphaf' : 'Eftir ' + m + (m % 10 === 1 && m !== 11 ? ' mánuð' : ' mánuði') + ' í embætti';
  $('rodskyring').textContent = 'Færðu bendilinn yfir grafið til að skipta um mánuð. Smelltu á stjórn til að draga hana fram.';
  const L = G.stjornir.map(s => ({s, v: gildi(r, s.id, m)})).sort((a, b) => (b.v ?? -1e9) - (a.v ?? -1e9) || (a.s.upphaf < b.s.upphaf ? 1 : -1));
  fylla(L.map(({s, v}) => {
    const b = rod(s); b.append(h('span', 'g', v == null ? (!S[s.id] ? 'Gögn vantar' : s.id === NU ? 'Ekki komið' : 'Sat skemur') : br(v, r)));
    if (v == null) { b.classList.add('tom'); return b; }
    const t = h('span', 'braut'), i = h('i', v < 0 ? 'neg' : ''), u = h('u'); u.style.left = nl + '%';
    i.style.cssText = `left:${v < 0 ? nl + pc(v) : nl}%;width:${Math.abs(pc(v))}%;background:${litur(s.id)};opacity:${Math.max(.35, dofi(s.id))}`; t.append(i, u); b.append(t); return b;
  }));
}
function fylla(b) { const f = document.activeElement?.dataset?.id; $('listi').replaceChildren(...b); if (f) $('listi').querySelector(`[data-id="${f}"]`)?.focus(); }
function rod(s) {
  const b = h('button', 'lina'); b.type = 'button'; b.dataset.id = s.id; b.title = s.flokkar; b.setAttribute('aria-pressed', s.id === val);
  const n = h('span', 'h'), l = h('i', 'l'); if (G.radir[r.k][s.id] || syn === 'tim') { l.style.background = litur(s.id); n.append(l); } n.append(s.radherrar + ' ', h('span', '', ar(s))); b.append(n);
  b.onclick = () => { if (s.id !== NU) { val = val === s.id ? null : s.id; teikna(); } }; return b;
}

function timalina() {
  const D = G.timalina[r.k], T = D.t.map(tid), sidast = T.at(-1), fyrst = T[0];
  let lo = Math.min(...D.v), hi = Math.max(...D.v); if (r.te === '%' && lo < hi * .4) lo = Math.min(0, lo); const p = (hi - lo) * .06; hi += p; if (lo !== 0) lo -= p;
  const c = rammi(lo, hi, 44, 16, 30), x = t => c.l + (t - fyrst) / (sidast - fyrst) * (c.W - c.l - c.rt);
  // Í ársfjórðungsgögnum telst skiptafjórðungurinn til nýju stjórnarinnar, eins og í samanburðinum
  const gr = iso => r.q ? Math.floor(tid(iso) * 4 + 1e-6) / 4 : tid(iso), fra = s => gr(s.upphaf), til = s => endar(s) ? gr(endar(s)) : Infinity;
  const B = G.stjornir.map(s => ({s, a: Math.max(fyrst, fra(s)), b: Math.min(sidast, til(s))})).filter(o => o.b > o.a);
  B.forEach((o, i) => {
    const w = x(o.b) - x(o.a);
    if (i % 2 === 0) c.g.append(el('rect', {x: x(o.a), y: c.t - 22, width: w, height: c.H - c.b - c.t + 22, fill: 'var(--band)'}));
    const t = el('text', {x: x(o.a) + w / 2, y: c.t - 7, 'text-anchor': 'middle', class: o.s.id === NU || o.s.id === val ? 's' : ''}, o.s.stutt); c.g.append(t);
    if (t.getComputedTextLength() > w - 4) t.remove();
  });
  yas(c, r.te, lo <= 0);
  const bil = (c.W < 560 ? 10 : 5); for (let a = Math.ceil(fyrst / bil) * bil; a <= sidast; a += bil) c.g.append(el('text', {x: x(a), y: c.H - c.b + 20, 'text-anchor': 'middle'}, a));
  for (const o of B) { const I = T.map((t, i) => i).filter(i => T[i] >= o.a - 1e-6 && T[i] <= o.b + 1e-6); c.g.append(el('path', {d: lina(I.map(i => x(T[i])), I.map(i => c.y(D.v[i]))), fill: 'none', stroke: litur(o.s.id), opacity: dofi(o.s.id), 'stroke-width': o.s.id === NU || o.s.id === val ? 3.5 : 2.5, 'stroke-linejoin': 'round', 'stroke-linecap': 'round'})); }
  const hl = el('line', {y1: c.t, y2: c.H - c.b, stroke: 'var(--ink2)', visibility: 'hidden'}), pt = el('circle', {r: 5, stroke: 'var(--surface)', 'stroke-width': 2}), tx = el('text', {class: 'm s'}); c.g.append(hl, pt, tx);
  const iStj = i => B.findLast(o => T[i] >= o.a - 1e-6)?.s.id;
  geo = {
    skref: 1, sjalf: T.length - 1, max: T.length - 1,
    fra: px => { const t = fyrst + (px - c.l) / (c.W - c.l - c.rt) * (sidast - fyrst); let b = 0; T.forEach((q, i) => { if (Math.abs(q - t) < Math.abs(T[b] - t)) b = i; }); return b; },
    syna(i) {
      const j = i ?? T.length - 1, X = x(T[j]), Y = c.y(D.v[j]);
      hl.setAttribute('visibility', i == null ? 'hidden' : 'visible'); hl.setAttribute('x1', X); hl.setAttribute('x2', X);
      pt.setAttribute('cx', X); pt.setAttribute('cy', Y); const id = iStj(j); pt.setAttribute('fill', litur(id));
      const v = X > c.W * .6; tx.setAttribute('x', X + (v ? -10 : 10)); tx.setAttribute('text-anchor', v ? 'end' : 'start'); tx.setAttribute('y', Math.max(c.t + 14, Y - 14));
      tx.textContent = (i == null ? '' : dags(D.t[j], r.q) + ': ') + tala(D.v[j], r.n) + r.te;
    },
    naest: i => { const id = iStj(i); return id === NU ? null : id; }
  };
  $('titill').textContent = r.tt || r.t; $('undirtitill').textContent = r.tl + '.';
  $('graf').setAttribute('aria-label', `${r.tt || r.t} frá ${D.t[0].slice(0, 4)}. Nýjasta gildi ${tala(D.v.at(-1), r.n)}${r.te}. Örvalyklar færa tímann.`);
  $('rodtitill').textContent = 'Frá upphafi til loka stjórnar'; $('rodskyring').textContent = 'Smelltu á stjórn til að draga hana fram.';
  fylla([...G.stjornir].reverse().map(s => {
    const b = rod(s), I = T.map((t, i) => i).filter(i => T[i] >= fra(s) - 1e-6 && T[i] < til(s) - 1e-6);
    const vantar = !I.length || T[0] > fra(s) + 1e-6;
    if (vantar) b.classList.add('tom'); b.append(h('span', 'g', vantar ? 'Gögn vantar' : tala(D.v[I[0]], r.n) + r.te + ' → ' + tala(D.v[I.at(-1)], r.n) + r.te)); return b;
  }));
  geo.syna(man);
}

function teikna() {
  spjold.forEach((b, i) => b.setAttribute('aria-pressed', R[i] === r));
  document.querySelectorAll('.rofi button').forEach(b => b.setAttribute('aria-pressed', b.dataset.s === syn));
  syn === 'sam' ? samanburdur() : timalina();
}
document.querySelectorAll('.rofi button').forEach(b => b.onclick = () => { syn = b.dataset.s; man = null; teikna(); });
{
  const g = $('graf'), stad = e => { const b = g.getBoundingClientRect(); return [e.clientX - b.left, e.clientY - b.top]; };
  const faera = e => { man = geo.fra(stad(e)[0]); geo.syna(man); };
  g.addEventListener('pointermove', faera); g.addEventListener('pointerdown', faera);
  g.addEventListener('pointerleave', e => { if (e.pointerType === 'mouse') { man = null; geo.syna(null); } });
  g.addEventListener('click', e => { const [x, y] = stad(e), id = geo.naest(geo.fra(x), y); const nytt = id && id !== val ? id : null; if (nytt !== val) { val = nytt; teikna(); } });
  g.addEventListener('keydown', e => { const d = {ArrowLeft: -1, ArrowRight: 1}[e.key]; if (d) { e.preventDefault(); man = Math.max(0, Math.min(geo.max, (man ?? geo.sjalf) + d * geo.skref)); geo.syna(man); } else if (e.key === 'Escape') { man = null; geo.syna(null); } });
}

// Tafla ----
{
  const a = h('thead'), tr = h('tr'), b = h('tbody'); tr.append(h('th', '', 'Ríkisstjórn'));
  for (const x of R) tr.append(h('th', '', `${x.t} (${nu(x).m} mán.)`)); a.append(tr);
  for (const s of [...G.stjornir].reverse()) { const q = h('tr'); q.append(h('td', '', s.radherrar + ' ' + ar(s))); for (const x of R) { const v = gildi(x, s.id, nu(x).m); q.append(h('td', '', v == null ? '–' : br(v, x) + eind(x))); } b.append(q); }
  $('tafla').append(a, b); $('tcap').textContent = 'Breyting frá upphafi stjórnar, á sama tímapunkti og nýjasta tala núverandi stjórnar. Strik merkir að stjórnin sat skemur eða gögn vantar.';
}
teikna();
let breidd = innerWidth; addEventListener('resize', () => { if (innerWidth !== breidd) { breidd = innerWidth; teikna(); } });
