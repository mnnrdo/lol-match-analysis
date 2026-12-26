'use strict';
const D = JSON.parse(document.getElementById('data').textContent), X = D.x;
const $ = (s, r = document) => r.querySelector(s), $$ = (s, r = document) => [...r.querySelectorAll(s)];
const f = (x, n = 1) => (Math.round(x * 10 ** n + Math.sign(x) * 1e-7) / 10 ** n).toFixed(n).replace('.', ',').replace('-', '−');
const sg = (x, n = 2) => (x > 0 ? '+' : '') + f(x, n);
const ci = (r, n = 2) => `${f(r.lo, n)}\u00a0à\u00a0${f(r.hi, n)}`;
const pv = p => p < .001 ? 'p\u00a0<\u00a00,001' : 'p\u00a0=\u00a0' + f(p, 3);
const T = (word, text) => `<button class="t" type="button" aria-expanded="false" data-n="${text.replace(/"/g, '&quot;')}">${word}</button>`;
const PH = [1, 2, 3, 4].map(i => 'Phase ' + i), key = i => 'p' + (i + 1);
const CH = D.champions.order, prof = c => D.champions.profiles[c];
const pl = (n, one, many = one + 's') => `${n} ${n < 2 ? one : many}`, parts = n => pl(n, 'partie');
const NAMES = { MissFortune: 'Miss Fortune', Renata: 'Renata Glasc', Velkoz: 'Vel’Koz', Zoe: 'Zoé' }, champ = c => NAMES[c] || c;

/* ---------- chart helpers ---------- */
const at = (k, tip) => ` data-k="${k}" data-tip="${tip.replace(/"/g, '&quot;')}"`;
const txt = (x, y, s, c = '', a = 'start') => `<text x="${x}" y="${y}" class="${c}" text-anchor="${a}">${s}</text>`;
const svg = (w, h, g, label) => `<svg viewBox="0 0 ${w} ${h}" width="${w}" height="${h}" role="img" aria-label="${label}">${g}</svg>`;
const table = (cols, rows) => `<div class="scroll"><table><thead><tr>${cols.map(c => `<th scope="col">${c}</th>`).join('')}</tr></thead><tbody>${rows.map(r => `<tr>${r.map((v, i) => i ? `<td>${v}</td>` : `<th scope="row">${v}</th>`).join('')}</tr>`).join('')}</tbody></table></div>`;

// Small sample of a mark, placed in a sentence instead of a separate legend.
const mark = (kind, text) => `<span class="mk"><i class="${kind}"></i>${text}</span>`;
const ink = (x, y, s, c, a = 'start', cls = 'n') => `<text x="${x}" y="${y}" class="${cls}" text-anchor="${a}" style="fill:var(--${c})">${s}</text>`;
// Estimate and 95 % interval, one row per group. Label and value sit above the track.
// With o.zone, both sides of the reference line are named and the right side is tinted.
function dots(w, rows, o) {
  const extra = w < 310 ? 19 : 0, rh = Math.max(47, (w > 380 && o.rh) || 0) + extra, pad = 7, hd = o.zone ? 24 : 0, h = hd + rows.length * rh + 24, tr = v => o.log ? Math.log(v) : v;
  const x = v => pad + (w - 2 * pad) * (tr(Math.max(o.min, Math.min(o.max, v))) - tr(o.min)) / (tr(o.max) - tr(o.min));
  let g = '';
  for (const t of o.ticks) g += `<path d="M${x(t)} ${h - 24}v5" class="gl"/>` + txt(x(t), h - 5, (o.tf || (v => f(v, 0)))(t), '', t === o.ticks[0] && x(t) < 20 ? 'start' : x(t) > w - 20 ? 'end' : 'middle');
  if (o.zone) { const a = x(o.ref), [l, r] = o.zone, fit = a - 8 > l.length * 6.6; g = `<rect x="${a}" y="${hd - 2}" width="${w - a}" height="${h - 20 - hd}" fill="var(--c1)" opacity=".08"/>` + g + (l ? txt(fit ? a - 8 : 0, 13, '← ' + l, '', fit ? 'end' : 'start') : '') + ink(fit || !l ? a + 8 : w, 13, r + ' →', 'c1', fit || !l ? 'start' : 'end'); }
  rows.forEach((r, i) => {
    const y = hd + i * rh + 33 + extra, c = r.c || 'c1';
    g += `<path d="M${pad} ${y}H${w - pad}" class="gl"/>` + (o.ref == null ? '' : `<path d="M${x(o.ref)} ${y - 8}v16" stroke="var(--muted)" stroke-width="1.5"/>`);
    g += `<g${at(r.k || 'r' + i, `<b>${r.name}</b><br>${r.vt || o.fmt(r.val)}<br>Intervalle à 95 % : ${r.ct || o.fmt(r.lo) + ' à ' + o.fmt(r.hi)}${r.n ? `<br>${parts(r.n)}` : ''}`)}><rect x="0" y="${hd + i * rh + 2}" width="${w}" height="${rh - 2}" fill="transparent"/>`
      + txt(0, y - 13 - extra, r.name + (r.n && !extra ? `<tspan fill="var(--muted)" dx="7">${parts(r.n)}</tspan>` : ''), 'n')
      + (extra && r.n ? txt(0, y - 13, parts(r.n)) : '') + txt(w, y - 13, r.vt || o.fmt(r.val), 'v', 'end')
      + `<path d="M${x(r.lo)} ${y}H${x(r.hi)}" stroke="var(--${c})" stroke-width="2.5" stroke-linecap="round"/><circle cx="${x(r.val)}" cy="${y}" r="5.5" fill="var(--${c})" stroke="var(--panel)" stroke-width="2"/></g>`;
  });
  return svg(w, h, o.zone ? `<g class="zone">${g}</g>` : g, o.label);
}
// Every game is one dot, spread sideways to avoid overlap.
function swarm(w, groups, o) {
  const h = o.h || 330, top = o.split ? 46 : 26, bot = h - 46, left = 26, step = (w - left) / groups.length, y = v => bot - (bot - top) * v / o.max;
  let g = '';
  for (const t of o.ticks) g += `<path d="M${left} ${y(t)}H${w}" class="gl"/>` + txt(left - 8, y(t) + 4, t, '', 'end');
  groups.forEach((d, i) => {
    const cx = left + step * (i + .5), r = Math.max(1.6, Math.min(3.4, step / 44)), gap = r * 2.08, used = [];
    let s = '';
    for (const v of [...d.pts].sort((a, b) => a - b)) {
      const yy = y(v); let off = 0;
      while (used.length && used[0].yy - yy >= gap) used.shift();
      for (let k = 0; k <= used.length * 2 + 4; k++) { off = Math.ceil(k / 2) * gap * (k % 2 ? 1 : -1); if (!used.some(p => Math.hypot(p.off - off, p.yy - yy) < gap)) break; }
      off = Math.max(-step * .47, Math.min(step * .47, off)); used.push({ off, yy });
      s += `<circle cx="${(cx + off).toFixed(1)}" cy="${yy.toFixed(1)}" r="${r.toFixed(2)}"/>`;
    }
    const lw = Math.min(60, step * .42), shift = o.split && step < 60 ? 5 : 0;
    g += `<g${at(d.k, d.tip)}><rect x="${cx - step / 2}" y="0" width="${step}" height="${h}" fill="transparent"/><g fill="var(--c1)" opacity=".62">${s}</g>`
      + `<path d="M${cx - lw} ${y(d.mid)}h${2 * lw}" stroke="var(--ink)" stroke-width="3"/>` + txt(cx, top - 13, d.lab, 'v', 'middle') + txt(cx + (i === o.split ? shift : i === o.split - 1 ? -shift : 0), bot + 20, step < 76 ? d.name.replace('Phase ', 'P') : d.name, 'n', 'middle') + txt(cx, bot + 38, d.sub, '', 'middle') + '</g>';
  });
  if (o.split) { const x = left + step * o.split; g += `<path d="M${x} 20V${bot}" class="patch"/>` + txt(x, 12, w > 560 ? 'Mise à jour 26.1' : '26.1', 'n', 'middle'); }
  return svg(w, h, g, o.label);
}
function stacked(w, rows, cats) {
  const rh = 50; let g = '';
  rows.forEach((r, i) => {
    const y = i * rh; let x = 0; const tot = r.v.reduce((a, b) => a + b, 0);
    g += `<g${at(r.k, `<b>${r.name}</b><br>${cats.map((c, j) => r.v[j] ? `${c[0]} : ${r.v[j]} (${f(100 * r.v[j] / tot, 0)} %)` : '').filter(Boolean).join('<br>')}`)}>` + txt(0, y + 13, r.name, 'n') + txt(w, y + 13, tot + ' parties', '', 'end');
    r.v.forEach((v, j) => { if (!v) return; const bw = w * v / tot; g += `<rect x="${x}" y="${y + 20}" width="${Math.max(1, bw - 2)}" height="19" rx="2" fill="var(--${cats[j][1]})"/>`; if (bw > 44) g += `<text x="${x + 7}" y="${y + 34}" style="fill:var(--onbar);stroke:none;font-weight:650">${f(100 * v / tot, 0)} %</text>`; x += bw; });
    g += '</g>';
  });
  return svg(w, rows.length * rh - 6, g, 'Répartition en pourcentage');
}
// Several series over the same few periods, with 95 % intervals. The higher value is written above, the lower below.
function lines(w, names, series, o) {
  const h = o.h || 270, l = o.unit ? 38 : 30, top = 30, bot = h - 46, end = o.end ? 14 + 7.2 * Math.max(...series.map(s => (s.short || s.name).length)) : 0, st = (w - l - end) / names.length, y = v => bot - (bot - top) * (v - o.min) / (o.max - o.min), x = i => l + st * (i + .5);
  let g = '';
  for (const t of o.ticks) g += `<path d="M${l} ${y(t)}H${w - end}" class="gl"/>` + txt(l - 7, y(t) + 4, f(t, o.td || 0) + (o.unit || ''), '', 'end');
  if (o.split) { const a = l + st * o.split; g += `<path d="M${a} 18V${bot}" class="patch"/>` + txt(a, 12, w > 430 ? 'Mise à jour 26.1' : '26.1', 'n', 'middle'); }
  series.forEach((s, j) => { const dx = (j - (series.length - 1) / 2) * 8;
    g += `<path d="${s.v.map((d, i) => (i ? 'L' : 'M') + (x(i) + dx).toFixed(1) + ' ' + y(d.val).toFixed(1)).join('')}" fill="none" stroke="var(--${s.c})" stroke-width="2.4"${s.dash ? ' stroke-dasharray="5 4"' : ''}/>`;
    s.v.forEach((d, i) => { g += (d.lo == null ? '' : `<path d="M${x(i) + dx} ${y(Math.max(o.min, d.lo))}V${y(Math.min(o.max, d.hi))}" stroke="var(--${s.c})" stroke-width="2" opacity=".5"/>`) + `<circle cx="${x(i) + dx}" cy="${y(d.val)}" r="5.5" fill="var(--${s.c})" stroke="var(--panel)" stroke-width="2"/>`; }); });
  if (o.end) { const k = names.length - 1, q = series.map(s => ({ s, y: y(s.v[k].val) })).sort((a, b) => a.y - b.y); if (q[1].y - q[0].y < 17) { const m = (q[0].y + q[1].y) / 2; q[0].y = m - 8.5; q[1].y = m + 8.5; } for (const { s, y } of q) g += ink(x(k) + 17, y + 5, s.short || s.name, s.c, 'start', 'v'); }
  names.forEach((n, i) => {
    const order = series.map((s, j) => ({ j, c: s.c, v: s.v[i] })).sort((a, b) => b.v.val - a.v.val);
    order.forEach((q, k) => { const up = k === 0, edge = q.v.lo == null ? q.v.val : up ? Math.min(o.max, q.v.hi) : Math.max(o.min, q.v.lo); g += `<text x="${x(i)}" y="${up ? y(edge) - 9 : y(edge) + 17}" text-anchor="middle" class="v" style="fill:var(--${q.c})">${o.fmt(q.v.val)}</text>`; });
    g += txt(x(i), bot + 21, w > 430 ? n : n.replace('Phase ', 'P'), 'n', 'middle') + txt(x(i), bot + 38, o.sub[i], '', 'middle')
      + `<g${at(o.k[i], `<b>${o.full[i]}</b><br>` + series.map(s => `${s.name} : ${o.fmt(s.v[i].val)}${s.v[i].lo == null ? '' : ` (${o.fmt(s.v[i].lo)} à ${o.fmt(s.v[i].hi)})`}`).join('<br>') + `<br>${parts(o.n[i])}`)}><rect x="${x(i) - st / 2}" y="0" width="${st}" height="${h}" fill="transparent"/></g>`;
  });
  return svg(w, h, g, o.label);
}
// Two values per row on one scale.
function pairs(w, rows, o) {
  const rh = 41, pad = 7, x = v => pad + (w - 2 * pad) * (v - o.min) / (o.max - o.min); let g = '', y = 0;
  rows.forEach((r, i) => {
    if (r.head) { g += txt(0, y + 15, r.head, 'n'); y += 25; return; }
    g += `<g${at(r.k || 'b' + i, r.tip)}><rect y="${y}" width="${w}" height="${rh}" fill="transparent"/>` + txt(0, y + 13, r.name, 'n') + txt(w, y + 13, r.v, 'v', 'end') + `<path d="M0 ${y + 26}H${w}" class="gl"/><path d="M${x(r.a)} ${y + 26}H${x(r.b)}" stroke="var(--line)" stroke-width="5"/><circle cx="${x(r.b)}" cy="${y + 26}" r="5.5" fill="var(--c2)"/><circle cx="${x(r.a)}" cy="${y + 26}" r="5.5" fill="var(--c1)" stroke="var(--panel)" stroke-width="1.5"/></g>`; y += rh; });
  return svg(w, y, g, o.label);
}
// Flow: one bar on the left splits into bars on the right, all drawn to the same scale.
// Nodes: { v, c, y, x, name, sub, big, from: [node, offset] }.
function flow(w, h, k, nodes, label) {
  const bw = 9; let g = '';
  for (const n of nodes) n.h = Math.max(1.5, n.v * k);
  for (const n of nodes) if (n.from) {
    const [p, o] = n.from, x0 = p.x + bw, a = p.y + o * k, m = (x0 + n.x) / 2, open = n.c === 'open';
    g += `<path d="M${x0} ${a}C${m} ${a} ${m} ${n.y} ${n.x} ${n.y}V${n.y + n.h}C${m} ${n.y + n.h} ${m} ${a + n.h} ${x0} ${a + n.h}Z" fill="${open ? 'none' : `var(--${n.c})`}"${open ? ' stroke="var(--muted)" stroke-dasharray="3 4"' : ' opacity=".2"'}/>`;
  }
  nodes.forEach((n, i) => {
    const y = n.y + n.h / 2, open = n.c === 'open';
    g += `<g${at('f' + i, n.tip)}><rect x="${n.x}" y="${n.y}" width="${bw}" height="${n.h}" rx="2" fill="${open ? 'none' : `var(--${n.c})`}"${open ? ' stroke="var(--muted)" stroke-dasharray="3 3"' : ''}/>`
      + (n.big ? `<text x="${n.x + bw + 9}" y="${y + (n.name ? 1 : 8)}" class="big">${n.big}</text>` + (n.name ? txt(n.x + bw + 9, y + 18, n.name, 'n') : '') : txt(n.x + bw + 9, y + 5, `<tspan font-weight="650">${n.v}</tspan> ${n.name}`, 'n')) + '</g>';
  });
  return svg(w, h, `<g class="flow">${g}</g>`, label);
}
const legend = a => `<div class="legend">${a.map(([n, c]) => `<span><i style="background:var(--${c})"></i>${n}</span>`).join('')}</div>`;
const QC = [['Normal Draft', 'c3'], ['Swiftplay', 'c4'], ['Classées', 'c5']], QN = ['Normal Draft', 'Swiftplay', 'Ranked Flex', 'Ranked Solo/Duo'];
const pc = v => f(v) + ' %', pci = d => `${f(d.lo, 0)} % à ${f(d.hi, 0)} %`;

/* ---------- charts: draw(width) and values() ---------- */
const V = X.vision, C = {}, PN = ['Phase 1', 'Phase 2, avant 26.1', 'Phase 2, après 26.1', 'Phase 3', 'Phase 4'], PK = ['p1', 'p2', 'p2', 'p3', 'p4'];
const patchAt = 1 + D.matches.filter(m => !m.post).length; // first game after patch 26.1
// The compared games: mean of up to 29 neighbours, inside one phase and on one side of patch 26.1.
const DRAFT = (() => { const all = [...D.matches].sort((a, b) => a.id < b.id ? -1 : 1).map((m, i) => ({ ...m, g: i + 1, run: m.p + '|' + m.post })).filter(m => m.r === 'Support' && m.q === 'Normal Draft');
  return Object.values(Object.groupBy(all, m => m.run)).map(a => a.map((m, i) => { const near = a.slice(Math.max(0, i - 14), i + 15); return { g: m.g, p: m.p, vis: near.reduce((t, q) => t + q.vis, 0) / near.length }; })); })();
const draftAt = d => { const near = DRAFT.flat().filter(q => q.p === d.p && (q.g < patchAt) === (d.g < patchAt)).reduce((a, q) => Math.abs(q.g - d.g) < Math.abs(a.g - d.g) ? q : a, { g: 1e9 }); return Math.abs(near.g - d.g) < 15 ? near : null; };
C.hero = { draw(w) {
  const r = D.progression.rolling, wide = w >= 600, h = wide ? 290 : 240, top = 30, bot = h - 26, l = 30, n = r[r.length - 1].g, mx = 2.2;
  const x = v => l + (w - l - 4) * (v - 1) / (n - 1), y = v => bot - (bot - top) * v / mx, path = a => a.map((d, i) => (i ? 'L' : 'M') + x(d.g).toFixed(1) + ' ' + y(d.vis).toFixed(1)).join(''); let g = '';
  for (const t of [0, .5, 1, 1.5, 2]) g += `<path d="M${l} ${y(t)}H${w}" class="gl"/>` + txt(l - 7, y(t) + 4, f(t), '', 'end');
  D.audit.phases.reduce((a, p, i) => {
    const b = a + p.n, small = x(b) - x(a) < 60;
    if (i) g += `<path d="M${x(a)} ${top - 20}V${bot}" class="ref"/>`;
    g += txt(small ? (x(a) + x(b)) / 2 : x(a) + (i ? 9 : 0), 13, small || w < 600 ? 'P' + (i + 1) : `Phase ${i + 1}`, 'n', small ? 'middle' : 'start');
    if (w >= 600 && x(b) - x(a) >= 186) g += txt(x(a) + (i ? 9 : 0) + 58, 13, `${p.start_ym} à ${p.end_ym}`);
    return b;
  }, 1);
  const P1 = DRAFT[0], lab = P1[Math.floor(P1.length * .45)], low = r.filter(d => d.p === 1), under = low[Math.floor(low.length * .5)];
  g += `<path d="${path(r)}" fill="none" stroke="var(--c6)" stroke-width="1.6" stroke-linejoin="round"/>` + DRAFT.map(a => `<path d="${path(a)}" fill="none" stroke="var(--c1)" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"/>`).join('')
    + `<path d="M${x(patchAt)} ${top + 4}V${bot}" class="patch"/>` + (wide ? txt(x(patchAt) + 8, bot - 26, 'mise à jour 26.1', 'n') + txt(x(patchAt) + 8, bot - 9, '8 janvier 2026') : txt(x(patchAt) - 8, bot - 9, '26.1', 'n', 'end'))
    + ink(x(lab.g), y(Math.max(...P1.map(d => d.vis))) - 10, 'Support, Normal Draft', 'c1', 'middle', 'v') + (wide ? txt(x(under.g), y(Math.min(...low.slice(low.length * .3, low.length * .7).map(d => d.vis))) + 21, 'toutes mes parties', '', 'middle') : '')
    + (wide ? txt(x(1 + D.audit.phases[0].n) + 7, bot - 9, 'pause de plus de 30 jours') : '') + txt(w, bot + 17, 'partie ' + n, '', 'end') + txt(l, bot + 17, 'partie 1')
    + `<g id="cross" visibility="hidden"><path class="ref" d="M0 ${top}V${bot}"/><circle r="4" fill="var(--c6)" stroke="var(--panel)" stroke-width="2"/><circle r="5" fill="var(--c1)" stroke="var(--panel)" stroke-width="2"/></g>`;
  return svg(w, h, g, 'Score de vision par minute, moyenne glissante. En vert, les 338 parties en Support et en Normal Draft. En gris, les 723 parties.');
}, after(el, w) {
  const s = $('svg', el), r = D.progression.rolling, c = $('#cross', s), n = r[r.length - 1].g, bot = s.viewBox.baseVal.height - 26, [bar, all, mine] = c.children;
  s.onpointerdown = s.onpointermove = e => { const b = s.getBoundingClientRect(), gx = 1 + (e.clientX - b.left - 30) / (b.width - 34) * (n - 1), y = v => bot - (bot - 30) * v / 2.2;
    const d = r.reduce((a, q) => Math.abs(q.g - gx) < Math.abs(a.g - gx) ? q : a), q = draftAt(d), px = 30 + (w - 34) * (d.g - 1) / (n - 1);
    c.setAttribute('visibility', 'visible'); bar.setAttribute('transform', `translate(${px} 0)`); all.setAttribute('cx', px); all.setAttribute('cy', y(d.vis)); mine.style.display = q ? '' : 'none'; if (q) { mine.setAttribute('cx', 30 + (w - 34) * (q.g - 1) / (n - 1)); mine.setAttribute('cy', y(q.vis)); }
    tip(e.clientX, e.clientY, `<b>Autour de la partie ${d.g}, phase ${d.p}</b><br>Support, Normal Draft : ${q ? f(q.vis, 2) : 'aucune partie proche'}<br>Toutes mes parties : ${f(d.vis, 2)}`); };
  s.onpointerleave = e => { if (e.pointerType === 'touch') return; c.setAttribute('visibility', 'hidden'); tip(); };
}, vals: () => { const r = D.progression.rolling; return table(['Autour de la partie', 'Phase', 'Support, Normal Draft', 'Toutes mes parties'], r.map(d => { const q = draftAt(d); return [d.g, d.p, q ? f(q.vis, 2) : '—', f(d.vis, 2)]; })).replace('class="scroll"', 'class="scroll tall" tabindex="0" role="region" aria-label="Valeurs de la courbe"'); } };
C.exclu = { draw(w) {
  const m = D.meta, h = 250, k = 150 / m.n_all, X1 = Math.max(110, w * .36), t = (n, v) => `<b>${n}</b><br>${v} parties`;
  const all = { v: m.n_all, c: 'c3', x: 0, y: 28, big: m.n_all, name: 'récupérées', tip: t('Parties récupérées', m.n_all) };
  let o = m.n_pvp; const out = [[m.n_bots, 'contre l’ordinateur'], [m.n_remakes, 'écourtées'], [m.n_aram, 'ARAM, autre carte']].map(([v, name], i) => { const n = { v, c: 'c6', x: X1, y: 172 + i * 28, name, from: [all, o], tip: t(name[0].toUpperCase() + name.slice(1), v) }; o += v; return n; });
  return flow(w, h, k, [all, { v: m.n_pvp, c: 'c1', x: X1, y: 8, big: m.n_pvp, name: 'gardées', from: [all, 0], tip: t('Parties retenues', m.n_pvp) }, ...out], '783 parties récupérées, 723 retenues. 32 retirées car jouées contre l’ordinateur, 23 écourtées et 5 en ARAM.');
}, vals: () => table(['Catégorie', 'Parties'], [['Retenues', D.meta.n_pvp], ['Contre l’ordinateur', D.meta.n_bots], ['Écourtées', D.meta.n_remakes], ['ARAM', D.meta.n_aram]]) };
const mix = PH.map(p => QN.map(q => (D.audit.drift.find(d => d.phase === p && d.queue_f === q) || { n: 0 }).n));
C.files = { draw: w => stacked(w, mix.map((v, i) => ({ name: PH[i], k: key(i), v: [v[0], v[1], v[2] + v[3]] })), QC), foot: legend(QC), vals: () => table(['Phase', ...QN], mix.map((v, i) => [PH[i], ...v])) };
C.vision = { draw: w => swarm(w, V.map((d, i) => ({ name: w > 640 ? P5[i] : ['P1', 'P2 avant', 'P2 après', 'P3', 'P4'][i], k: PK[i], pts: d.values, mid: d.mean, lab: f(d.mean, 2), sub: d.values.length + (w > 560 ? ' parties' : ''), tip: `<b>${PN[i]}</b><br>Moyenne : ${f(d.mean, 2)}<br>Médiane : ${f(d.median, 2)}<br>Écart interquartile : ${f(d.iqr, 2)}<br>${d.values.length} parties` })), { max: 3, ticks: [0, 1, 2, 3], split: 2, h: w < 500 ? 320 : w < 760 ? 470 : 690, label: 'Score de vision par minute selon la phase. La phase 2 distingue les parties jouées avant et après la mise à jour 26.1.' }), vals: () => table(['Phase', 'Parties', 'Moyenne', 'Médiane', 'Écart interquartile'], V.map((d, i) => [PN[i], d.values.length, f(d.mean, 2), f(d.median, 2), f(d.iqr, 2)])) };
const G = X.gain, VS = X.versus, P5 = ['Phase 1', 'P2 avant', 'P2 après', 'Phase 3', 'Phase 4'], P5S = ['P1', 'P2 av.', 'P2 ap.', 'P3', 'P4'], v5 = k => VS.by.map(d => d[k]);
const versus = (a, b, o) => ({ draw: w => lines(w, w > 430 ? P5 : P5S, [{ name: 'Moi', c: 'c1', v: v5(a) }, { name: 'Support adverse', short: 'Adverse', c: 'c2', v: v5(b) }], { end: 1, split: 2, full: PN, k: PK, n: v5(a).map(d => d.n), sub: v5(a).map(d => d.n + (w > 520 ? ' parties' : '')), h: w < 430 ? 280 : 320, ...o }), vals: () => table(['Période', 'Parties', 'Moi', 'Intervalle à 95 %', 'Support adverse', 'Intervalle à 95 %'], VS.by.map((d, i) => [PN[i], d[a].n, o.fmt(d[a].val), `${o.fmt(d[a].lo)} à ${o.fmt(d[a].hi)}`, o.fmt(d[b].val), `${o.fmt(d[b].lo)} à ${o.fmt(d[b].hi)}`])) });
C.face = versus('me_vis', 'ad_vis', { min: .8, max: 2.3, ticks: [1, 1.5, 2], td: 1, fmt: v => f(v, 2), label: 'Score de vision par minute, moi et le Support adverse, sur cinq périodes' });
C.faceposes = versus('me_placed', 'ad_placed', { min: 12, max: 26, ticks: [15, 20, 25], fmt: v => f(v), label: 'Balises posées pour 30 minutes, moi et le Support adverse, sur cinq périodes' });
C.controle = versus('me_control', 'ad_control', { min: 0, max: 105, ticks: [0, 50, 100], unit: ' %', fmt: v => f(Math.min(100, v), 0) + ' %', label: 'Part des parties avec au moins un achat de balise de contrôle' });
C.avancevis = { draw: w => dots(w, VS.by.map((d, i) => ({ name: PN[i], k: PK[i], ...d.lead })), { min: -.4, max: .5, ticks: [-.3, 0, .3], tf: v => sg(v, 1), ref: 0, zone: ['je suis derrière', 'je suis devant'], fmt: v => sg(v), label: 'Mon score de vision par minute moins celui du Support adverse' }), vals: () => table(['Période', 'Mon avance', 'Intervalle à 95 %', 'Parties'], VS.by.map((d, i) => [PN[i], sg(d.lead.val), ci(d.lead), d.lead.n])) };
const gr = [['Écart brut', G.raw, 'c1'], ['Même compte', G.account, 'c1'], ['Même compte et durée', G.duration, 'c1'], ['Même compte et mise à jour', G.patch, 'c1'], ['Hausse de mon avance, à compte égal', VS.account, 'c1']];
C.gain = { draw: w => dots(w, gr.map(([name, r, c]) => ({ name, c, val: r.est, lo: r.lo, hi: r.hi })), { ref: 0, fmt: v => sg(v), tf: v => sg(v, 1), min: -.2, max: .8, ticks: [0, .4, .8], label: 'Écart de score de vision entre les phases 1 et 4 selon le modèle' }), vals: () => table(['Phase 4 moins phase 1', 'Écart', 'Intervalle à 95 %', 'p'], gr.map(([m, r]) => [m, sg(r.est), ci(r), pv(r.p)])) };
// Published medians by rank (Fogbreak, CC BY 4.0) and my own medians in phase 4.
C.repere = { draw(w) { const R = X.ref, low = w < 520, x = v => 8 + (w - 16) * (v - 1.6) / 1.4, base = low ? 146 : 134, h = base + 106; let g = `<path d="M${x(1.6)} ${base}H${x(3)}" stroke="var(--line)" stroke-width="2"/>`;
  R.rank.forEach((n, i) => { const up = i === 5 && w < 760 ? 62 : i % 2 ? 30 : 0, a = x(R.med[i]), end = i === 7; g += `<g${at('k' + i, `<b>${n}</b><br>Médiane : ${f(R.med[i], 2)} par minute`)}><rect x="${a - 14}" y="40" width="28" height="84" fill="transparent"/><path d="M${a} ${base - 24 - up}V${base - 6}" class="gl"/><circle cx="${a}" cy="${base}" r="5.5" fill="var(--c3)" stroke="var(--panel)" stroke-width="2"/>` + txt(a, base - 44 - up, low ? n.replace(' et plus', '+').replace('Émeraude', 'Émer.').replace('Diamant', 'Diam.').replace('Platine', 'Plat.') : n, 'n', end ? 'end' : i ? 'middle' : 'start') + txt(a, base - 29 - up, f(R.med[i], 2), '', end ? 'end' : i ? 'middle' : 'start') + '</g>'; });
  R.me.forEach((m, i) => { const y = base + 28 + i * 24, a = x(m.med), left = a > w * .5; g += `<g${at('m' + i, `<b>${m.name}</b><br>Ma médiane : ${f(m.med, 2)}<br>Support adverse : ${f(m.adv, 2)}<br>${parts(m.n)} en phase 4`)}><rect y="${y - 12}" width="${w}" height="24" fill="transparent"/><path d="M${a} ${base + 6}V${y - 7}" stroke="var(--c1)" stroke-width="1.5" opacity=".6"/><circle cx="${a}" cy="${y}" r="5.5" fill="var(--c1)" stroke="var(--panel)" stroke-width="2"/>` + txt(a + (left ? -12 : 12), y + 4, `${low ? m.name.replace('Ranked ', '') : m.name} ${f(m.med, 2)}<tspan fill="var(--muted)" dx="7">${parts(m.n)}</tspan>`, 'n', left ? 'end' : 'start') + '</g>'; });
  g += ink(0, 14, 'Supports classés en Solo/Duo, par rang', 'c3', 'start', 'v') + ink(w, h - 6, 'Moi en Support, phase 4', 'c1', 'end', 'v');
  return svg(w, h, g, 'Médianes du score de vision par minute, par rang et dans mes parties'); }, vals: () => table(['Repère', 'Médiane', 'Parties'], [...X.ref.rank.map((n, i) => [n, f(X.ref.med[i], 2), 'source externe']), ...X.ref.me.map(m => ['Moi, ' + m.name, f(m.med, 2), m.n])]) };
const LV = X.learn.vision, lr = [['Deux fois plus de parties avec le champion', LV.alone], ['Même calcul, avec le rang dans la phase et la mise à jour', LV.exp_patch], ['100 parties de plus dans la phase', LV.rank_patch]];
C.appr = { draw: w => dots(w, lr.map(([name, r]) => ({ name, val: r.est, lo: r.lo, hi: r.hi })), { min: -.1, max: .6, ticks: [0, .3, .6], tf: v => sg(v, 1), ref: 0, fmt: v => sg(v), label: 'Vision selon l’expérience' }), vals: () => table(['Écart de vision par minute', 'Estimation', 'Intervalle à 95 %'], lr.map(([n, r]) => [n, sg(r.est, 3), ci(r, 3)])) };
const IU = ['', '', '', ' %', ' %', ''], iv = (r, i, k) => f(r[k], r.dec) + IU[i];
C.sept = { draw(w) { const rows = X.indic, rh = w < 450 ? 46 : 54, x = v => 8 + (w - 16) * (v + .75) / 1.5, h = rows.length * rh + 20; let g = `<path d="M${x(0)} 16V${h - 22}" class="ref"/>` + txt(x(0), h - 4, 'moyenne des 338 parties', '', 'middle');
  rows.forEach((r, i) => { const y = i * rh; g += `<g${at('i' + i, `<b>${r.name}</b><br>Phase 1 : ${iv(r, i, 'm1')}<br>Phase 4 : ${iv(r, i, 'm4')}<br>Écart : ${sg(r.z4 - r.z1, 1)} écart-type`)}><rect y="${y}" width="${w}" height="${rh}" fill="transparent"/>` + txt(0, y + 14, w < 310 ? r.name.replace('en début de partie', 'précoces') : r.name, 'n') + txt(w, y + 14, `${iv(r, i, 'm1')} → ${iv(r, i, 'm4')}`, 'v', 'end') + `<circle cx="${x(r.z1)}" cy="${y + 29}" r="4" fill="var(--c1)" opacity=".5"/><path d="M${x(r.z1)} ${y + 29}H${x(r.z4)}m${r.z4 > r.z1 ? -7 : 7} -5L${x(r.z4)} ${y + 29}l${r.z4 > r.z1 ? -7 : 7} 5" fill="none" stroke="var(--c1)" stroke-width="2.4" stroke-linejoin="round" stroke-linecap="round"/></g>`; });
  return svg(w, h, g, 'Six indicateurs en phases 1 et 4'); }, vals: () => table(['Indicateur', 'Phase 1', 'Phase 4', 'Écart (en écarts-types)'], X.indic.map((r, i) => [r.name, iv(r, i, 'm1'), iv(r, i, 'm4'), sg(r.z4 - r.z1, 1)])) };
const OP = D.items.oracle_phase, OT = D.items.oracle_timing;
const OD = X.adopt_draft, oall = i => ({ n: OP[i].n, val: OP[i].pct, lo: OP[i].lo, hi: OP[i].hi });
C.adopt = { draw: w => dots(w, [['Phase 1, tous modes', oall(0), 'c1'], ['Phase 4, tous modes', oall(3), 'c1'], ['Phase 1, Normal Draft', OD[0], 'c3'], ['Phase 4, Normal Draft', OD[3], 'c3']].map(([name, r, c]) => ({ name, c, n: r.n, val: r.val, lo: r.lo, hi: r.hi })), { min: 0, max: 100, ticks: [0, 50, 100], tf: v => v + ' %', fmt: pc, label: 'Part des parties terminées avec le Brouilleur' }), vals: () => table(['Phase', 'Tous modes', 'Parties', 'Normal Draft', 'Parties'], OP.map((r, i) => [PH[i], pc(r.pct), r.n, pc(OD[i].val), OD[i].n])) };
C.timing = { draw: w => swarm(w, OT.map((r, i) => ({ name: PH[i], k: key(i), pts: D.items.oracle_scatter.filter(s => s[2] === i + 1).map(s => s[0]), mid: r.med, lab: f(r.med), sub: r.n + (w > 560 ? ' parties' : ''), tip: `<b>${PH[i]}</b><br>Médiane : ${f(r.med)} min<br>Au plus tard à 12 min : ${r.pct12} % des passages connus` })), { max: 30, ticks: [0, 10, 20, 30], h: w < 500 ? 300 : 380, label: 'Minute de passage au Brouilleur' }), vals: () => table(['Phase', 'Parties', 'Médiane', 'Au plus tard à 12 min'], OT.map((r, i) => [PH[i], r.n, f(r.med) + ' min', r.pct12 + ' %'])) };
const OG = [['Sans tenir compte de la durée', X.oracle.without], ['À durée égale', X.oracle.with]];
C.orgain = { draw: w => dots(w, OG.map(([name, r]) => ({ name, val: r.est, lo: r.lo, hi: r.hi })), { rh: 94, min: 0, max: .8, ticks: [0, .4, .8], tf: v => sg(v, 1), ref: 0, fmt: v => sg(v), label: 'Écart de vision associé au Brouilleur' }), vals: () => table(['Modèle', 'Écart', 'Intervalle à 95 %'], OG.map(([n, r]) => [n, sg(r.est), ci(r)])) };
const TL = X.tilt, wr = (rows, names, k = 's') => rows.map((r, i) => ({ name: names[i], k: k + i, ...r })), WO = { min: 20, max: 80, ticks: [20, 50, 80], tf: v => v + ' %', ref: 50, fmt: pc };
const tn = ['Moins de deux défaites', 'Au moins deux défaites'], rn = ['1ʳᵉ partie', '2ᵉ partie', '3ᵉ partie', '4ᵉ partie', '5ᵉ partie et suivantes'], sn = ['Aucune défaite juste avant', 'Une défaite', 'Deux défaites ou plus'];
const wt = (h, names, rows) => table([h, 'Victoires', 'Parties', 'Taux', 'Intervalle à 95 %'], rows.map((r, i) => [names[i], r.wins, r.n, pc(r.val), ci(r, 1)]));
C.tilt = { draw: w => dots(w, wr(TL.groups, tn), { ...WO, label: 'Taux de victoire selon les défaites précédentes' }), vals: () => wt('Avant la partie', tn, TL.groups) };
C.serie = { draw: w => dots(w, wr(TL.streaks, sn), { ...WO, label: 'Taux de victoire selon la série en cours' }), vals: () => wt('Série', sn, TL.streaks) };
const CHX = TL.choice;
C.choix = { draw() {
  const n = CHX.n, a = CHX.again, v = CHX.won, box = (cls, q, text, small = '') => `<div class="${cls}" data-tip="<b>${text}</b><br>${q} fois sur ${n}"><b>${q}</b>${text}${small ? `<small>${small}</small>` : ''}</div>`;
  return `<div class="tree" style="--a:${n - a};--b:${a}"><p>${n} fois, après au moins deux défaites de suite</p><i></i>${box('stop', n - a, 'Je m’arrête')}${box('go', a, 'Je rejoue', 'dans la même session')}${box('win', v, v < 2 ? 'victoire' : 'victoires')}${box('loss', a - v, 'défaites')}</div>`;
}, vals: () => table(['Ce que je fais', 'Occasions'], [['Je continue et je gagne', CHX.won], ['Je continue et je perds', CHX.again - CHX.won], ['Je m’arrête', CHX.n - CHX.again]]) };
C.rang = { draw: w => dots(w, wr(TL.rank, rn), { ...WO, label: 'Taux de victoire selon le rang dans la session' }), vals: () => wt('Dans la session', rn, TL.rank) };
const GN = ['Tous modes', 'Draft et classées', 'Swiftplay'];
C.ecart = { draw: w => dots(w, X.gold.map((d, i) => ({ name: GN[i], k: 'g' + i, n: d.n, val: d.gap, lo: d.lo, hi: d.hi, c: ['c6', 'c1', 'c1'][i] })), { min: -60, max: 80, ticks: [-50, 0, 50], tf: v => sg(v, 0), ref: 0, zone: ['plus d’or en défaite', 'plus en victoire'], fmt: v => sg(v, 1), label: 'Or par minute en victoire moins or par minute en défaite' }), vals: () => table(['Mode', 'Écart de médianes', 'Intervalle à 95 %'], X.gold.map((d, i) => [GN[i], sg(d.gap, 1), ci(d, 1)])) };
C.or = { draw(w) { const rh = w > 560 ? 122 : 86, bh = rh > 100 ? 20 : 12, H = rh * 3, x = v => 6 + (w - 12) * (v - 200) / 450; let g = [200, 350, 500, 650].map((t, i) => `<path d="M${x(t)} 24V${H}" class="gl"/>` + txt(x(t), H + 18, t, '', i === 0 ? 'start' : i === 3 ? 'end' : 'middle')).join('');
  X.gold.forEach((d, i) => { const y = i * rh; g += `<g${at('g' + i, `<b>${GN[i]}</b><br>Médiane en victoire : ${f(d.win[1], 0)}<br>Médiane en défaite : ${f(d.loss[1], 0)}<br>Écart : ${sg(d.gap, 1)} (${f(d.lo, 1)} à ${f(d.hi, 1)})`)}><rect y="${y}" width="${w}" height="${rh - 2}" fill="transparent"/>` + txt(0, y + 18, GN[i] + `<tspan fill="var(--muted)" dx="7">${d.n} parties</tspan>`, 'n') + txt(w, y + 18, sg(d.gap, 1) + ' pièces', 'v', 'end');
    [[d.win, 'c1'], [d.loss, 'c2']].forEach(([q, c], j) => { const yy = y + 34 + j * (bh + 8); g += `<rect x="${x(q[0])}" y="${yy}" width="${x(q[2]) - x(q[0])}" height="${bh}" rx="3" fill="var(--${c})" opacity=".45"/><rect x="${x(q[1]) - 2}" y="${yy - 3}" width="4" height="${bh + 6}" rx="1" fill="var(--${c})"/>` + (i ? '' : ink(x(q[2]) + 8, yy + bh / 2 + 5, ['victoire', 'défaite'][j], c)); }); g += '</g>'; });
  return svg(w, H + 22, g, 'Or par minute en victoire et en défaite'); }, vals: () => table(['Mode', 'Victoire', 'Défaite', 'Écart', 'Intervalle à 95 %'], X.gold.map((d, i) => [GN[i], f(d.win[1]), f(d.loss[1]), sg(d.gap, 1), ci(d, 1)])) };
C.part = { draw: w => stacked(w, X.gold_mix.map((v, i) => ({ name: ['Mes victoires', 'Mes défaites'][i], k: 'm' + i, v: [v[1] - v[0], v[0]] })), [['Draft et classées', 'c3'], ['Swiftplay', 'c4']]), foot: legend([['Draft et classées', 'c3'], ['Swiftplay', 'c4']]), vals: () => table(['', 'Draft et classées', 'Swiftplay'], X.gold_mix.map((v, i) => [['Victoires', 'Défaites'][i], v[1] - v[0], v[0]])) };
const SB = D.snowball.buckets, bins = (SB.forEach(b => b.dur_bin = b.dur_bin.replace('> 35', '≥ 35')), [...new Set(SB.map(b => b.dur_bin))]), ser = g => bins.map(b => SB.find(s => s.dur_bin === b && s.early_grp === g));
C.avance = { draw(w) { const h = 330, l = 36, top = 22, bot = h - 48, st = (w - l) / 5, y = v => bot - (bot - top) * v / 100; let g = [0, 25, 50, 75, 100].map(t => `<path d="M${l} ${y(t)}H${w}" class="${t === 50 ? 'ref' : 'gl'}"/>` + txt(l - 7, y(t) + 4, t + ' %', '', 'end')).join('');
  [['high', 'c1', -7, 'Au moins quatre éliminations ou aides'], ['low', 'c6', 7, 'Moins de quatre']].forEach(([k, c, dx, nm]) => { const p = ser(k), x = i => l + st * (i + .5) + dx; g += `<path d="${p.map((d, i) => (i ? 'L' : 'M') + x(i) + ' ' + y(d.wr)).join('')}" fill="none" stroke="var(--${c})" stroke-width="2.4"/>`;
    p.forEach((d, i) => { g += `<g${at('d' + i, `<b>${d.dur_bin}</b><br>${nm} au début<br>${pc(d.wr)} de victoires<br>Intervalle à 95 % : ${pci(d)}<br>${parts(d.n)}`)}><rect x="${x(i) - 9}" y="${top}" width="18" height="${bot - top}" fill="transparent"/><path d="M${x(i)} ${y(d.lo)}V${y(d.hi)}" stroke="var(--${c})" stroke-width="2" opacity=".75"/><circle cx="${x(i)}" cy="${y(d.wr)}" r="5.5" fill="var(--${c})" stroke="var(--panel)" stroke-width="2"/></g>`; }); });
  bins.forEach((b, i) => { g += txt(l + st * (i + .5), bot + 20, w < 520 ? b.replace(' min', '') : b, 'n', 'middle') + txt(l + st * (i + .5), bot + 38, `<tspan style="fill:var(--c1)">${ser('high')[i].n}</tspan> / <tspan style="fill:var(--muted)">${ser('low')[i].n}</tspan>`, '', 'middle'); });
  g += ink(l + st * .5 - 7, y(ser('high')[0].hi) - 9, w < 520 ? '≥ 4 éliminations ou aides' : 'au moins 4 éliminations ou aides au début', 'c1', 'start', 'v') + ink(l + st * .5 + 7, y(ser('low')[0].lo) + 18, 'moins de 4', 'muted', 'middle', 'v');
  return svg(w, h, g, 'Taux de victoire selon la durée et le nombre d’éliminations et d’aides en début de partie'); }, vals: () => table(['Durée', 'Début actif', 'Parties', 'Début calme', 'Parties'], bins.map((b, i) => [b, pc(ser('high')[i].wr), ser('high')[i].n, pc(ser('low')[i].wr), ser('low')[i].n])) };
const SA = X.snow.at;
C.pente = { draw: w => dots(w, SA.map(r => ({ name: `${r.min} minutes`, val: r.est, lo: r.lo, hi: r.hi, vt: '× ' + f(r.est, 2), ct: ci(r) })), { min: .8, max: 2, log: 1, ticks: [.8, 1, 1.5, 2], tf: v => '× ' + f(v, v === 1 || v === 2 ? 0 : 1), ref: 1, zone: ['', 'plus de victoires'], fmt: v => f(v, 2), label: 'Rapport de cotes de victoire pour une élimination ou une aide de plus en début de partie, selon la durée finale' }), vals: () => table(['Durée de la partie', 'Rapport de cotes', 'Intervalle à 95 %'], SA.map(r => [r.min + ' min', f(r.est, 2), ci(r)])) };
const XD = X.death, dn = ['Sans mort avant 10 minutes', 'Après une mort avant 10 minutes'];
C.mort = { draw: w => dots(w, [...XD.groups.map((r, i) => ({ ...r, name: 'Devant en or : ' + ['sans mort précoce', 'après une mort'][i], c: ['c1', 'c2'][i] })), ...XD.wins.map((r, i) => ({ ...r, name: 'Victoire : ' + ['sans mort précoce', 'après une mort'][i], c: ['c1', 'c2'][i] }))], { ...WO, rh: 70, min: 10, label: 'Avance en or à 15 minutes et victoire selon que je suis morte ou non en début de partie' }), vals: () => table(['', 'Parties', 'Devant en or à 15 min', 'Victoires'], XD.groups.map((r, i) => [dn[i], r.n, `${r.wins} (${pc(r.val)})`, `${XD.wins[i].wins} (${pc(XD.wins[i].val)})`])) };
const VD = [].concat(D.macro.vis_dur)[0];
const MN = { 'Objectifs (Dragons/Barons/Tours)': 'Objectifs (dragons, barons, tours)', 'Teamfight & Utility': 'Combats d’équipe', 'Phase de Lane (Early)': 'Début de partie', 'Effet résiduel Phase 4': 'Phase 4 contre phase 1', 'Vision & Wards': 'Vision et balises' };
const orRow = (n, r) => ({ name: n, val: r.or, lo: r.lo, hi: r.hi, vt: '× ' + f(r.or, 2), ct: ci(r) });
const orT = (rows, nm) => table(['Comparaison', 'Rapport de cotes', 'Intervalle à 95 %', 'p'], rows.map(r => [nm(r), f(r.or, 2), ci(r), pv(+r.p)]));
C.macro = { draw: w => dots(w, D.macro.ors.flatMap(r => r.label === 'Vision & Wards' ? [orRow(MN[r.label], r), { ...orRow('Vision, à durée égale', VD), c: 'c6' }] : [orRow(MN[r.label], r)]), { min: .4, max: 8, log: 1, ticks: [.5, 1, 2, 4, 8], tf: v => '× ' + f(v, v < 1 ? 1 : 0), ref: 1, zone: ['moins de victoires', 'plus de victoires'], fmt: v => f(v, 2), label: 'Rapports de cotes de victoire' }), vals: () => orT([...D.macro.ors, { ...VD, label: 'dur' }], r => MN[r.label] || 'Vision, à durée égale') };
C.champ = { draw: w => dots(w, CH.map(c => ({ name: champ(c), k: c, n: prof(c).n, val: prof(c).wr_raw, lo: prof(c).wr_lo, hi: prof(c).wr_hi })), { ...WO, label: 'Taux de victoire par champion' }), vals: () => table(['Champion', 'Parties', 'Taux brut', 'Intervalle à 95 %', 'Taux ajusté'], CH.map(c => [champ(c), prof(c).n, pc(prof(c).wr_raw), f(prof(c).wr_lo) + ' à ' + f(prof(c).wr_hi), pc(prof(c).wr_adj)])) };
C.scal = { draw(w) { const cols = w < 560 ? 2 : 5, cw = (w - (cols - 1) * 14) / cols, h = cols > 2 ? 232 : 176, top = 14, bot = h - 40, y = v => bot - (bot - top) * v / 100;
  return `<div class="minis">${CH.map(c => { const s = prof(c).scaling, x = i => 16 + (cw - 32) * i / 2; let g = [0, 50, 100].map(t => `<path d="M0 ${y(t)}H${cw}" class="${t === 50 ? 'ref' : 'gl'}"/>`).join('') + `<path d="${s.map((d, i) => (i ? 'L' : 'M') + x(i) + ' ' + y(d.wr)).join('')}" fill="none" stroke="var(--c1)" stroke-width="2.2"/>`;
    s.forEach((d, i) => { g += `<g data-tip="<b>${champ(c)}, ${d.dur_band.replace('<', '&amp;lt;')}</b><br>${pc(d.wr)} de victoires<br>Intervalle à 95 % : ${pci(d)}<br>${parts(d.n)}"><rect x="${x(i) - 16}" y="0" width="32" height="${h}" fill="transparent"/><path d="M${x(i)} ${y(d.lo)}V${y(d.hi)}" stroke="var(--c1)" stroke-width="2" opacity=".75"/><circle cx="${x(i)}" cy="${y(d.wr)}" r="5" fill="var(--c1)" stroke="var(--panel)" stroke-width="2"/>` + txt(x(i), bot + 17, ['&lt; 25', '25–32', '≥ 32'][i], 'n', 'middle') + txt(x(i), bot + 34, d.n, '', 'middle') + '</g>' + (i === 2 ? `<text x="${x(i) - 9}" y="${y(d.wr) - 9}" class="v" text-anchor="end" style="pointer-events:none">${f(d.wr, 0)} %</text>` : ''); });
    return `<div data-k="${c}"><h4>${champ(c)}</h4>${svg(cw, h, g, champ(c) + ', taux de victoire selon la durée')}</div>`; }).join('')}</div>`; }, vals: () => table(['Champion', 'Moins de 25 min', '25 à moins de 32 min', 'À partir de 32 min'], CH.map(c => [champ(c), ...prof(c).scaling.map(d => `${pc(d.wr)} (${d.n})`)])) };
const MT = [['vis', 'Vision par minute', 2], ['dmg', 'Dégâts par minute', 0], ['heal', 'Soins et boucliers par minute', 0], ['kp', 'Participation aux éliminations', 0, ' %'], ['early', 'Éliminations et aides précoces*', 1], ['surv', 'Temps en vie', 0, ' %'], ['cc', 'Immobilisations suivies d’une élimination*', 1]];
C.styles = { draw: () => `<div class="scroll"><table><thead><tr><th scope="col">Champion</th>${MT.map(m => `<th scope="col">${m[1]}</th>`).join('')}</tr></thead><tbody>${CH.map(c => `<tr data-k="${c}"><th scope="row">${champ(c)}</th>${MT.map(m => { const v = prof(c).metrics[m[0]], mx = Math.max(...CH.map(q => prof(q).metrics[m[0]])); return `<td><span class="cell">${f(v, m[2])}${m[3] || ''}<i style="width:${100 * v / mx}%"></i></span></td>`; }).join('')}</tr>`).join('')}</tbody></table></div>` };
// Bans: my team against the opposing team, in the same games.
const BN = X.ban, bp = v => 100 * v / BN.games, brow = b => ({ name: champ(b.name), k: 'x' + b.name, a: bp(b.mine), b: bp(b.adv), v: `${b.mine} / ${b.adv}`, tip: `<b>${champ(b.name)}</b><br>Banni par mon équipe : ${b.mine} parties sur ${BN.games}<br>Par l’équipe adverse : ${b.adv}` });
C.bans = { draw: w => pairs(w, [{ head: 'Plus souvent bannis par mon équipe' }, ...BN.more.map(brow), { head: 'Plus souvent bannis en face' }, ...BN.less.map(brow)], { min: 0, max: 65, label: 'Champions bannis par mon équipe et par l’équipe adverse' }), foot: legend([['Mon équipe', 'c1'], ['Équipe adverse', 'c2']]), vals: () => table(['Champion', 'Mon équipe', 'Équipe adverse', 'p corrigé'], [...BN.more, ...BN.less].map(b => [champ(b.name), `${b.mine} (${f(bp(b.mine), 0)} %)`, `${b.adv} (${f(bp(b.adv), 0)} %)`, pv(b.holm)])) };
const bph = n => BN.more.find(b => b.name === n).phases, share = (n, k) => bph(n).map(p => ({ val: 100 * p[k] / p.games }));
C.banphase = { draw(w) { const two = w > 560, cw = two ? (w - 26) / 2 : w; return `<div class="duo">${['Shaco', 'Thresh'].map(n => `<div><h4>${n}</h4>${lines(cw, PH, [{ name: 'Mon équipe', short: 'Nous', c: 'c1', v: share(n, 'mine') }, { name: 'Équipe adverse', short: 'Adverse', c: 'c2', v: share(n, 'adv') }], { end: 1, min: -14, max: 100, ticks: [0, 50, 100], unit: ' %', fmt: v => f(v, 0) + ' %', full: PH.map(p => `${n}, ${p.toLowerCase()}`), k: PH.map((_, i) => key(i)), n: bph(n).map(p => p.games), sub: bph(n).map(p => p.games), h: two ? 400 : 250, label: `Part des parties où ${n} est banni, par phase` })}</div>`).join('')}</div>`; }, vals: () => table(['Phase', 'Parties avec bans', 'Shaco, mon équipe', 'Shaco, en face', 'Thresh, mon équipe', 'Thresh, en face'], PH.map((p, i) => [p, bph('Shaco')[i].games, bph('Shaco')[i].mine, bph('Shaco')[i].adv, bph('Thresh')[i].mine, bph('Thresh')[i].adv])) };
const PT = X.partner, [PA, PB] = PT.groups, prow = (name, a, b, d) => ({ name, a, b, v: `${f(a, d)} % / ${f(b, d)} %`, tip: `<b>${name}</b><br>Partenaire retrouvé plusieurs fois : ${pc(a)}<br>Partenaire vu une seule fois : ${pc(b)}` });
C.duo = { draw: w => pairs(w, [prow('Il inflige le plus de dégâts de l’équipe', PA.first.val, PB.first.val, 0), prow('Sa part des dégâts de l’équipe', PA.share, PB.share, 0), prow('Je gagne la partie', PA.win.val, PB.win.val, 0)], { min: 0, max: 65, label: 'Résultats selon que je retrouve ou non mon partenaire' }), foot: legend([[`Présent dans plusieurs parties (${PA.win.n})`, 'c1'], [`Présent une seule fois (${PB.win.n})`, 'c2']]), vals: () => table(['', 'Présent dans plusieurs parties', 'Présent une seule fois'], [['Parties', PA.win.n, PB.win.n], ['Premier aux dégâts', `${PA.first.wins} (${pc(PA.first.val)})`, `${PB.first.wins} (${pc(PB.first.val)})`], ['Part moyenne des dégâts', pc(PA.share), pc(PB.share)], ['Victoires', `${PA.win.wins} (${pc(PA.win.val)})`, `${PB.win.wins} (${pc(PB.win.val)})`]]) };
// Hours and weekdays.
const HR = X.hours, DN = ['Lundi', 'Mardi', 'Mercredi', 'Jeudi', 'Vendredi', 'Samedi', 'Dimanche'];
C.heures = { draw(w) { const h = w < 500 ? 262 : 340, l = 26, bot = h - 26, st = (w - l) / 24, mx = 80, y = v => bot - (bot - 20) * v / mx, best = HR.count.indexOf(Math.max(...HR.count)); let g = [0, 40, 80].map(t => `<path d="M${l} ${y(t)}H${w}" class="gl"/>` + txt(l - 7, y(t) + 4, t, '', 'end')).join('');
  HR.count.forEach((n, i) => { g += `<g${at('t' + i, `<b>De ${i} h à ${i + 1} h</b><br>${n ? parts(n) : 'Aucune partie'}`)}><rect x="${l + i * st}" y="10" width="${st}" height="${bot - 10}" fill="transparent"/>${n ? `<rect x="${l + i * st + 1}" y="${y(n)}" width="${Math.max(2, st - 2)}" height="${bot - y(n)}" rx="2" fill="var(--c1)"${i === best ? '' : ' opacity=".62"'}/>` : ''}</g>` + (i % 6 === 0 || i === 23 ? txt(l + (i + .5) * st, h - 6, i + ' h', '', 'middle') : ''); });
  return svg(w, h, g + txt(l + (best + .5) * st, y(HR.count[best]) - 7, HR.count[best], 'v', 'middle'), 'Nombre de parties selon l’heure de début'); }, vals: () => table(['Heure de début', 'Parties'], HR.count.map((n, i) => [`${i} h`, n])) };
const wo = (rows, label, rh) => ({ draw: w => dots(w, rows.map((r, i) => ({ k: 't' + i, ...r })), { ...WO, rh, label }), vals: () => wt('Moment', rows.map(r => r.name), rows) });
C.jours = wo(HR.days.map((r, i) => ({ name: DN[i], ...r })), 'Taux de victoire selon le jour de la semaine');
C.tranches = wo(HR.slot2, 'Taux de victoire par tranche horaire'); C.moments = wo(HR.slot4.map((r, i) => ({ ...r, name: r.name + [' (6–12 h)', ' (12–18 h)', ' (18–22 h)', ' (22–6 h)'][i] })), 'Taux de victoire par moment de la journée', 94);
const mm = X.model, cb = D.temporal.bins, bn = i => `${i * 20} à ${i * 20 + 20} %`;
C.calib = { draw(w) { const h = Math.min(340, w * .92), l = 40, b = h - 40, x = v => l + (w - l - 6) * v / 100, y = v => b - (b - 28) * v / 100; let g = [0, 25, 50, 75, 100].map(t => `<path d="M${l} ${y(t)}H${w - 6}" class="gl"/>` + txt(l - 7, y(t) + 4, t, '', 'end') + txt(x(t), b + 18, t, '', 'middle')).join('') + `<path d="M${x(0)} ${y(0)}L${x(100)} ${y(100)}" class="ref"/>` + txt((l + w) / 2, h - 3, 'Probabilité moyenne estimée (%)', '', 'middle');
  cb.forEach((d, i) => { g += `<g${at('c' + i, `<b>Probabilité estimée de ${bn(i)}</b><br>Moyenne estimée : ${pc(d.pred)}<br>Victoires observées : ${pc(d.obs)}<br>Intervalle à 95 % : ${pci(d)}<br>${parts(d.n)}`)}><rect x="${x(d.pred) - 15}" y="8" width="30" height="${b - 8}" fill="transparent"/><path d="M${x(d.pred)} ${y(d.lo)}V${y(d.hi)}" stroke="var(--c1)" stroke-width="2.5" opacity=".75"/><circle cx="${x(d.pred)}" cy="${y(d.obs)}" r="6.5" fill="var(--c1)" stroke="var(--panel)" stroke-width="2"/>${txt(x(d.pred) + (i < 4 ? 12 : -12), y(d.obs) + 5, w > 420 ? parts(d.n) : d.n, 'n', i < 4 ? 'start' : 'end')}</g>`; });
  g += txt(x(4), y(93), 'le modèle me sous-estime') + txt(x(97), y(6), 'le modèle me surestime', '', 'end');
  return svg(w, h, txt(l, 12, 'Victoires observées (%)') + g, 'Victoires estimées et observées'); }, vals: () => table(['Tranche', 'Parties', 'Probabilité moyenne', 'Taux de victoire', 'Intervalle à 95 %'], cb.map((d, i) => [bn(i), d.n, pc(d.pred), pc(d.obs), ci(d, 1)])) };
// Same 159 games, same 50 % threshold for every model.
const WINS = Math.round(mm.mean_obs * mm.n_test / 100), RM = [['Toujours annoncer une victoire', WINS, .5, 'c6'], ['KDA seul', mm.hits_kda, mm.auc_kda, 'c6'], ['Modèle complet', mm.hits, mm.auc, 'c1']];
C.fixe = { draw(w) { const rh = w > 420 ? 92 : 58; let g = ''; RM.forEach(([n, v, a, c], i) => { const y = i * rh; g += `<g${at('m' + i, `<b>${n}</b><br>${v} résultats retrouvés sur ${mm.n_test}<br>AUC : ${f(a, 3)}`)}>` + txt(0, y + 14, n, 'n') + txt(w, y + 14, `${v} sur ${mm.n_test}`, 'v', 'end') + `<rect y="${y + 23}" width="${w}" height="16" rx="3" fill="var(--line)" opacity=".55"/><rect y="${y + 23}" width="${w * v / mm.n_test}" height="16" rx="3" fill="var(--${c})"/></g>`; });
  const p0 = w * mm.hits_kda / mm.n_test, p1 = w * mm.hits / mm.n_test, yb = 2 * rh + 43; g += `<path d="M${p0} ${yb}v5H${p1}v-5" fill="none" stroke="var(--ink)" stroke-width="1.5"/>` + txt((p0 + p1) / 2, yb + 20, `+${mm.hits - mm.hits_kda}`, 'v', 'middle');
  return svg(w, 2 * rh + 66, g, 'Résultats retrouvés au seuil de 50 %'); }, vals: () => table(['Modèle', 'Résultats retrouvés', 'AUC'], [...RM.map(r => [r[0], `${r[1]} sur ${mm.n_test}`, f(r[2], 3)]), ['Vision, durée, mode et rôle', '—', f(D.temporal.auc_a, 3)], ['Modèle complet sans la durée', '—', f(mm.auc_nodur, 3)], ['Validation croisée par session, 723 parties', '—', f(mm.auc_cv, 3)]]) };
const PR = mm.preds; let th = 50;
C.seuil = { draw(w) { const h = 262, l = 4, mid = 134, bw = (w - 8) / 10, k = [1, 0].map(y => Array.from({ length: 10 }, (_, i) => PR.filter(p => p[1] === y && Math.min(9, Math.floor(p[0] / 10)) === i).length)), s = 100 / Math.max(...k.flat()); let g = '';
  for (let i = 0; i < 10; i++) g += `<g${at('h' + i, `<b>Probabilité estimée de ${i * 10} à ${i * 10 + 10} %</b><br>${pl(k[0][i], 'victoire')}<br>${pl(k[1][i], 'défaite')}`)}><rect x="${l + i * bw}" y="0" width="${bw}" height="${h - 20}" fill="transparent"/><rect x="${l + i * bw + 1}" y="${mid - k[0][i] * s}" width="${bw - 2}" height="${k[0][i] * s}" rx="2" fill="var(--c1)"/><rect x="${l + i * bw + 1}" y="${mid + 2}" width="${bw - 2}" height="${k[1][i] * s}" rx="2" fill="var(--c2)"/></g>`;
  g += [0, 50, 100].map((t, i) => txt(l + (w - 8) * t / 100, h - 2, t + ' %', '', ['start', 'middle', 'end'][i])).join('') + `<g id="thl"><path d="M0 0V${h - 18}" stroke="var(--ink)" stroke-width="2"/>${txt(-9, 11, '← annonce une défaite', '', 'end')}${txt(9, 11, 'annonce une victoire →')}</g>` + ink(l, mid - 42, 'victoires réelles', 'c1', 'start', 'v') + ink(w - 4, mid + 56, 'défaites réelles', 'c2', 'end', 'v');
  return svg(w, h, g, 'Probabilités estimées des victoires et des défaites') + `<label class="sub" for="thr">Annoncer une victoire à partir de <b id="thv"></b></label><input type="range" id="thr" min="5" max="95" value="${th}"><div class="kpis" id="kp"></div>`; },
  after(el, w) { const go = () => { const c = [0, 0, 0, 0]; for (const [p, y] of PR) c[(p >= th ? 0 : 2) + (y ? 0 : 1)]++; $('#thv').textContent = th + ' %'; const px = 4 + (w - 8) * th / 100, [tl, tr] = $$('#thl text'); $('#thl').setAttribute('transform', `translate(${px} 0)`); tl.style.display = px < 145 ? 'none' : ''; tr.style.display = w - px < 145 ? 'none' : '';
      $('#kp').innerHTML = [[c[0] + c[3], `parties bien classées sur ${PR.length}`], [f(100 * c[0] / (c[0] + c[2]), 0) + ' %', 'des victoires reconnues'], [f(100 * c[3] / (c[1] + c[3]), 0) + ' %', 'des défaites reconnues'], [c[1], c[1] < 2 ? 'défaite classée comme victoire' : 'défaites classées comme victoires']].map(([a, b]) => `<div><b>${a}</b>${b}</div>`).join(''); };
    $('#thr', el).oninput = e => { th = +e.target.value; go(); }; go(); }, vals: () => table(['Probabilité estimée', 'Victoires', 'Défaites'], Array.from({ length: 10 }, (_, i) => { const p = PR.filter(d => Math.min(9, Math.floor(d[0] / 10)) === i), v = p.filter(d => d[1]).length; return [`${i * 10} à ${i * 10 + 10} %`, v, p.length - v]; })) };
const FN = { log_kda: 'log(1 + KDA)', gold_min: 'Or par minute', vision_min: 'Vision par minute', degats_min: 'Dégâts par minute', duree_min: 'Durée de la partie', cs_min: 'Sbires et monstres par minute' };
const CF = mm.coefs.map(r => ({ ...r, or: r.est })).sort((a, b) => b.or - a.or);
C.coef = { draw: w => dots(w, CF.map(r => orRow(FN[r.var], r)), { rh: 60, min: .4, max: 12, log: 1, ticks: [.5, 1, 2, 5, 10], tf: v => '× ' + f(v, v < 1 ? 1 : 0), ref: 1, zone: ['moins de victoires', 'plus de victoires'], fmt: v => f(v, 2), label: 'Rapports de cotes du modèle' }), vals: () => orT(CF, r => FN[r.var]) };

// Support item quest: share finished over time, median minute, lane minions. Needs data/support_quest.csv.
const QU = X.quest, clock = m => { const s = Math.round(m * 60); return `${Math.floor(s / 60)}:${String(s % 60).padStart(2, '0')}`; }, clockGap = m => (m > 0 ? '+' : m < 0 ? '−' : '') + clock(Math.abs(m));
if (QU) {
  const BA = [['Phase 1', QU.first], ['Phase 4', QU.last]], T0 = 10, T1 = 22;
  C.quete = { draw(w) { const two = w > 560, cw = two ? (w - 26) / 2 : w, h = two ? 330 : 270, l = 38, top = 12, bot = h - 52, x = t => l + (cw - l - 6) * (t - T0) / (T1 - T0), y = v => bot - (bot - top) * v / 100;
    return `<div class="duo">${BA.map(([title, d], k) => { let g = [0, 50, 100].map(t => `<path d="M${l} ${y(t)}H${cw}" class="${t === 50 ? 'ref' : 'gl'}"/>` + txt(l - 7, y(t) + 4, t + ' %', '', 'end')).join('') + [10, 14, 18, 22].map(t => txt(x(t), bot + 40, t + ' min', '', t === 22 ? 'end' : t === 10 ? 'start' : 'middle')).join('');
      const S = [['Moi', 'c1', d.share_me, d.me], ['Adverse', 'c2', d.share_opp, d.opp]], first = d.me.val < d.opp.val ? 0 : 1;
      S.forEach(([n, c, v, m], j) => { const p = QU.at.map((t, i) => [t, v[i]]).filter(q => q[0] >= T0 && q[0] <= T1), at = p.find(q => q[1] >= 72) || p[p.length - 1], early = j === first;
        g += `<path d="${p.map((q, i) => (i ? `H${x(q[0]).toFixed(1)}V` : `M${x(q[0]).toFixed(1)} `) + y(q[1]).toFixed(1)).join('')}" fill="none" stroke="var(--${c})" stroke-width="2.6" stroke-linejoin="round"/><path d="M${x(m.val)} ${y(50)}V${bot}" stroke="var(--${c})" stroke-width="1.5" stroke-dasharray="3 3"/><circle cx="${x(m.val)}" cy="${y(50)}" r="5" fill="var(--${c})" stroke="var(--panel)" stroke-width="2"/>`
          + ink(x(m.val) + (early ? 3 : -3) * (Math.abs(x(d.me.val) - x(d.opp.val)) < 44 ? 1 : 0), bot + 18, clock(m.val), c, Math.abs(x(d.me.val) - x(d.opp.val)) < 44 ? (early ? 'end' : 'start') : 'middle', 'v') + ink(x(at[0]) + (early ? -9 : 9), y(at[1]) + (early ? 0 : 14), n, c, early ? 'end' : 'start', 'v'); });
      g += `<g data-k="q${k}" data-tip="<b>${title}</b><br>Moi : ${clock(d.me.val)} (${clock(d.me.lo)} à ${clock(d.me.hi)})<br>Support adverse : ${clock(d.opp.val)} (${clock(d.opp.lo)} à ${clock(d.opp.hi)})<br>${parts(d.n)}"><rect width="${cw}" height="${h}" fill="transparent"/></g>`;
      return `<div><h4>${title} <small>${parts(d.n)}</small></h4>${svg(cw, h, g, `${title}, la moitié de mes quêtes est terminée à ${clock(d.me.val)}, contre ${clock(d.opp.val)} pour le Support adverse.`)}</div>`; }).join('')}</div>`; },
    vals: () => table(['Quêtes terminées avant', 'Moi, phase 1', 'Adverse, phase 1', 'Moi, phase 4', 'Adverse, phase 4'], [8, 10, 12, 14, 16, 18, 20].map(t => { const i = QU.at.indexOf(t); return [t + ' min', pc(QU.first.share_me[i]), pc(QU.first.share_opp[i]), pc(QU.last.share_me[i]), pc(QU.last.share_opp[i])]; })) };
  const five = (get, o) => ({ draw: w => lines(w, w > 430 ? P5 : P5S, [{ name: 'Moi', c: 'c1', v: get('me') }, { name: 'Support adverse', short: 'Adverse', c: 'c2', v: get('opp') }], { end: 1, split: 2, full: PN, k: PK, n: get('me').map(d => d.n), sub: get('me').map(d => d.n + (w > 520 ? ' parties' : '')), h: 330, ...o }),
    vals: () => table(['Période', 'Parties', 'Moi', 'Intervalle à 95 %', 'Support adverse', 'Intervalle à 95 %'], get('me').map((d, i) => { const a = get('opp')[i]; return [PN[i], d.n, o.fmt(d.val), `${o.fmt(d.lo)} à ${o.fmt(d.hi)}`, o.fmt(a.val), `${o.fmt(a.lo)} à ${o.fmt(a.hi)}`]; })) });
  C.queteph = five(k => QU.periods.map(p => p[k]), { min: 12, max: 17, ticks: [12, 14, 16], unit: ' min', fmt: clock, label: 'Minute à laquelle la moitié des quêtes est terminée, par période' });
  // One dot per game: minion lead at 10 minutes against quest gap, with the straight line that fits best.
  const QM = QU.minions;
  C.avance10 = { draw(w) { const h = w < 500 ? 330 : 400, l = 34, top = 30, bot = h - 48, X0 = Math.min(...QM.pts.map(p => p[0])) - 2, X1 = Math.max(...QM.pts.map(p => p[0])) + 2, Y0 = Math.floor(Math.min(...QM.pts.map(p => p[1]))), Y1 = Math.ceil(Math.max(...QM.pts.map(p => p[1]))), x = v => l + (w - l) * (v - X0) / (X1 - X0), y = v => top + (bot - top) * (v - Y0) / (Y1 - Y0), [a, b] = QM.line; let g = '';
    for (const t of [-16, -12, -8, -4, 0, 4, 8, 12].filter(t => t >= Y0 && t <= Y1)) g += `<path d="M${l} ${y(t)}H${w}" class="${t ? 'gl' : 'ref'}"/>` + txt(l - 7, y(t) + 4, Math.abs(t), '', 'end');
    for (const t of [-30, -20, -10, 0, 10, 20, 30, 40].filter(t => t > X0 && t < X1)) g += (t ? '' : `<path d="M${x(t)} ${top}V${bot}" class="ref"/>`) + txt(x(t), bot + 19, t ? sg(t, 0) : 'égalité', '', 'middle');
    g += QM.pts.map(p => `<circle cx="${x(p[0]).toFixed(1)}" cy="${y(p[1]).toFixed(1)}" r="${w < 500 ? 3 : 3.8}" fill="var(--c1)" opacity=".5"${at('p' + p[2], `<b>Phase ${p[2]}</b><br>${p[0] ? pl(Math.abs(p[0]), 'sbire') + (p[0] > 0 ? ' d’avance' : ' de retard') : 'Autant de sbires'} à 10 minutes<br>Quête finie ${Math.abs(p[1]) < 1 / 120 ? 'en même temps' : clock(Math.abs(p[1])) + (p[1] < 0 ? ' avant' : ' après')}`)}/>`).join('');
    g += `<path d="M${x(X0 + 2)} ${y(a + b * (X0 + 2))}L${x(X1 - 2)} ${y(a + b * (X1 - 2))}" stroke="var(--ink)" stroke-width="2.4"/>` + txt(0, 13, '↑ quête finie avant l’autre Support (min)', 'n') + txt(l, bot - 8, 'après ↓', 'n') + txt(w, h - 6, 'mes sbires d’avance à 10 minutes →', 'n', 'end');
    return svg(w, h, g, `Avance en sbires à 10 minutes et écart de fin de quête, dans ${QM.n} parties. Plus j’ai d’avance, plus je finis tôt.`); },
    vals: () => { const B = [['Au moins 6 de retard', p => p[0] <= -6], ['Entre 5 de retard et 5 d’avance', p => Math.abs(p[0]) <= 5], ['Au moins 6 d’avance', p => p[0] >= 6]]; return table(['Sbires à 10 minutes', 'Parties', 'Quête finie en moyenne'], B.map(([n, ok]) => { const v = QM.pts.filter(ok).map(p => p[1]), m = v.reduce((a, b) => a + b, 0) / v.length; return [n, v.length, clock(Math.abs(m)) + (m < 0 ? ' avant' : ' après')]; })); } };
  C.sbires = { draw: w => dots(w, QU.farm_champ.map(c => ({ name: champ(c.name), k: c.name, ...c.gap })), { rh: 58, min: -1.6, max: 1.6, ticks: [-1, 0, 1], tf: v => sg(v, 0), ref: 0, zone: ['j’en tue moins', 'j’en tue plus'], fmt: v => sg(v), label: 'Mes sbires par minute moins ceux du Support adverse' }), vals: () => table(['Champion', 'Parties', 'Moi', 'Support adverse', 'Écart', 'Intervalle à 95 %'], QU.farm_champ.map(c => [champ(c.name), c.gap.n, f(c.me.val, 2), f(c.opp.val, 2), sg(c.gap.val), ci(c.gap)])) };
}

/* map */
const M = { cmp: 'res', champ: '', st: '', ty: '' }, CMP = { res: ['Victoires', 'Défaites', e => e[4] === 1, e => e[4] === 0], ph: ['Phase 1', 'Phase 4', e => e[3] === 1, e => e[3] === 4], ty: ['Éliminations et aides', 'Morts', e => e[2] === 1, e => e[2] === 0] };
function zone(x, y) { const h = Math.hypot; if (h(x - 400, y - 400) <= 4350) return 0; if (h(x - 14470, y - 14470) <= 4350) return 1; if (h(x - 9866, y - 4414) <= 1250) return 2; if (h(x - 5007, y - 10471) <= 1250) return 3; if (y <= 2150 || x >= 12720 || h(x - 12700, y - 2150) <= 1850) return 4; if (x <= 2150 || y >= 12720 || h(x - 2150, y - 12700) <= 1850) return 5; if (Math.abs(x - y) <= 1120) return 6; if (Math.abs(x + y - 14870) <= 1050) return 7; return x + y < 14870 ? 8 : 9; }
const ZN = ['Ma base', 'Base adverse', 'Fosse du Dragon', 'Fosse du Baron', 'Voie du bas', 'Voie du haut', 'Voie du milieu', 'Rivière', 'Ma jungle', 'Jungle adverse'];
D.map_events.forEach(e => e.push(zone(e[0], e[1])));
const mapSel = () => { const b = D.map_events.filter(e => (M.champ === '' || e[6] === +M.champ) && (M.st === '' || e[5] === +M.st) && (M.cmp === 'ty' || M.ty === '' || e[2] === +M.ty)), c = CMP[M.cmp]; return [b.filter(c[2]), b.filter(c[3])]; };
const img = new Image(); img.src = MAP_SRC;
function density(ev) { const N = 64, a = new Float32Array(N * N), s = 1.7, R = 5; for (const e of ev) { const cx = e[0] / 14870 * N, cy = (1 - e[1] / 14870) * N; for (let j = Math.max(0, cy - R | 0); j <= Math.min(N - 1, cy + R); j++) for (let i = Math.max(0, cx - R | 0); i <= Math.min(N - 1, cx + R); i++) a[j * N + i] += Math.exp(-((i + .5 - cx) ** 2 + (j + .5 - cy) ** 2) / (2 * s * s)); } return a.map(v => v / Math.max(1, ev.length)); }
function mapDraw() {
  const s = mapSel(), d = s.map(density), mx = Math.max(...d.map(a => a.reduce((x, y) => Math.max(x, y), 0)), 1e-9), n = CMP[M.cmp];
  $$('.map canvas').forEach((c, k) => {
    const S = 620; c.width = c.height = S; const g = c.getContext('2d'); g.filter = 'grayscale(1) brightness(.62) contrast(1.1)'; if (img.complete) g.drawImage(img, 0, 0, S, S); g.filter = 'none';
    const o = document.createElement('canvas'); o.width = o.height = 64; const q = o.getContext('2d'), im = q.createImageData(64, 64), rgb = [[61, 226, 196], [255, 146, 92]][k];
    d[k].forEach((v, i) => { im.data.set([...rgb, 235 * Math.pow(v / mx, .62)], i * 4); }); q.putImageData(im, 0, 0); g.imageSmoothingQuality = 'high'; g.drawImage(o, 0, 0, S, S);
    g.fillStyle = 'rgba(255,255,255,.5)'; for (const e of s[k]) g.fillRect(e[0] / 14870 * S - 1, (1 - e[1] / 14870) * S - 1, 2, 2);
    g.font = '600 21px "Segoe UI", system-ui, sans-serif'; g.lineWidth = 5; g.strokeStyle = 'rgba(12,20,26,.75)'; g.fillStyle = '#fff'; g.lineJoin = 'round';
    for (const [s, x, y, a] of [['ma base', 14, S - 14, 'left'], ['base adverse', S - 14, 28, 'right']]) { g.textAlign = a; g.strokeText(s, x, y); g.fillText(s, x, y); }
    c.setAttribute('aria-label', `${n[k]} : ${pl(s[k].length, 'événement')}. Les parts par zone sont dans le graphique voisin.`); $(`#mh${k}`).textContent = n[k]; $(`#ms${k}`).textContent = s[k].length ? pl(s[k].length, 'événement').replace(/(\d)(\d{3}) /, '$1\u00a0$2 ') + (s[k].length < 60 ? ', trop peu pour comparer finement' : '') : 'Aucun événement pour ces filtres';
  });
}
const zoneData = () => { const s = mapSel(), share = s.map(e => ZN.map((_, z) => e.length ? 100 * e.filter(q => q[8] === z).length / e.length : null)); return { share, n: CMP[M.cmp], ord: ZN.map((_, i) => i).sort((a, b) => share[0][b] + share[1][b] - share[0][a] - share[1][a]) }; };
C.zones = { draw(w) { const { share, n, ord } = zoneData(), mx = Math.max(30, ...share.flat()), rh = 39, x = v => 6 + (w - 12) * v / mx, na = v => v == null ? '—' : f(v, 0) + ' %', long = v => v == null ? 'aucun événement' : pc(v); let g = '';
  ord.forEach((z, i) => { const y = i * rh, a = share[0][z], b = share[1][z]; g += `<g${at('z' + z, `<b>${ZN[z]}</b><br>${n[0]} : ${long(a)}<br>${n[1]} : ${long(b)}`)}><rect y="${y}" width="${w}" height="${rh}" fill="transparent"/>` + txt(0, y + 13, ZN[z], 'n') + txt(w, y + 13, `${na(a)} / ${na(b)}`, 'v', 'end') + `<path d="M0 ${y + 26}H${w}" class="gl"/>` + (a != null && b != null ? `<path d="M${x(a)} ${y + 26}H${x(b)}" stroke="var(--line)" stroke-width="5"/>` : '') + (b == null ? '' : `<circle cx="${x(b)}" cy="${y + 26}" r="5.5" fill="var(--c2)"/>`) + (a == null ? '' : `<circle cx="${x(a)}" cy="${y + 26}" r="5.5" fill="var(--c1)" stroke="var(--panel)" stroke-width="1.5"/>`) + '</g>'; });
  return svg(w, ZN.length * rh, g, 'Part des événements par zone') + legend([[n[0], 'c1'], [n[1], 'c2']]); }, after: () => mapDraw(), vals: () => { const { share, n, ord } = zoneData(), na = v => v == null ? '—' : pc(v); return table(['Zone', ...n.slice(0, 2)], ord.map(z => [ZN[z], na(share[0][z]), na(share[1][z])])); } };
img.onload = () => { if ($('.map canvas')) mapDraw(); };
