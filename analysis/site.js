/* Keep French punctuation and units attached to the previous word. */
const nb = el => { const w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT); while (w.nextNode()) { const n = w.currentNode; if (!n.parentNode.closest('pre')) { const v = n.data.replace(/ ([?:;!%»])/g, '\u00a0$1').replace(/(\d) (?=(\d{3}|min|minutes?|heures?|parties?|points?|sessions?|balises?|pièces?|jours|mois)(?![\p{L}\d]))/gu, '$1\u00a0').replace(/« /g, '«\u00a0').replace(/-(t-)?(?=(il|elle|on|je|ce)s?\b)/g, m => '\u2060' + m.replace(/-/g, '-\u2060')); if (v !== n.data) n.data = v; } } };

/* Terms explained on hover: first occurrence in each block of text. */
const GLOSS = [
  ['Swiftplay', 'En Swiftplay, mes parties sont en général plus courtes et je reçois plus d’or par minute qu’en Normal Draft.'],
  ['Normal Draft', 'Partie classique non classée, où les deux équipes choisissent leurs champions à tour de rôle.'],
  ['spline naturelle', 'J’assemble des portions de courbe qui se rejoignent sans cassure. Le score peut ainsi varier avec la durée à un rythme qui change au fil des minutes.'],
  ['bootstrap', 'Je tire des sessions au hasard. Une même session peut être tirée plusieurs fois. Je refais le calcul à chaque tirage pour construire l’intervalle de confiance.'],
  ['Score de Brier', 'Je calcule la moyenne des carrés des écarts entre la probabilité estimée et le résultat réel. Un score de 0 est parfait. Si je donne toujours 50 % de chances de victoire, le score vaut 0,25.'],
  ['pente de calibration', 'La valeur de référence est 1. Une pente inférieure à 1 suggère que les probabilités estimées sont trop extrêmes.'],
  ['validation croisée', 'Je répartis les sessions en plusieurs groupes. À tour de rôle, je teste le modèle sur un groupe après l’avoir entraîné sur les autres.'],
  ['Markov', 'Ici, je compare le taux de victoire après chacune des quatre suites possibles de deux parties.'],
  ['Wald-Wolfowitz', 'Test qui compare le nombre de séries de victoires et de défaites à celui qu’on attendrait du hasard.'],
  ['Wilson', 'Intervalle de confiance adapté aux proportions, plus fiable que la formule habituelle quand les effectifs sont petits.'],
  ['puissance', 'Probabilité de détecter un effet d’une taille donnée avec ce test et cet échantillon. L’usage est de viser 80 %.'],
  ['g-computation', 'Pour chaque champion, j’estime la probabilité de victoire dans chaque partie en supposant que je l’ai joué. Je calcule ensuite la moyenne de ces probabilités.'],
  ['indicateur', 'Cette variable indique si une condition est remplie. Elle vaut 1 si oui et 0 sinon. La condition peut porter sur une date ou sur une série de défaites.'],
  ['effets aléatoires', 'Modèle où chaque groupe, ici chaque session, a son propre niveau de départ, supposé suivre une loi commune.'],
];
const gloss = box => { for (const [word, text] of GLOSS) {
  const w = document.createTreeWalker(box, NodeFilter.SHOW_TEXT);
  while (w.nextNode()) { const n = w.currentNode, i = n.data.toLowerCase().indexOf(word.toLowerCase()); if (i < 0 || n.parentNode.closest('button,pre,h3,h4,table')) continue;
    const t = n.splitText(i), hold = document.createElement('span'); t.splitText(word.length); hold.innerHTML = T(t.data, text); t.replaceWith(hold.firstChild); break; }
} };

/* ---------- page ---------- */
const root = document.documentElement; let P = 'r';
$('#found').innerHTML = FOUND.map(([a, b, c]) => `<a href="#${a}"><b>${b}</b><span>${c}</span></a>`).join('');
$('#sections').innerHTML = approach + Object.entries(S).map(([id, s]) => `<section class="q" id="${id}"><h2>${s.q}</h2><p class="answer"></p>${s.tools ? `<div class="tools">${s.tools}</div>` : ''}<div class="grid">${s.g()}</div><div class="take"><b></b><span></span></div>${method(s.m, id)}</section>`).join('');
$('#end').innerHTML = closing;

const render = el => { const id = el.dataset.chart, box = $('.plot', el), w = Math.floor(box.clientWidth); if (!w || el.dataset.vals) return; const focused = box.contains(document.activeElement) && document.activeElement.id;
  box.innerHTML = C[id].draw(w); el.dataset.w = w; if (C[id].after) C[id].after(box, w); nb(box);
  if (focused) document.getElementById(focused)?.focus({ preventScroll: true });
};
const size = new ResizeObserver(es => es.forEach(e => { const el = e.target, w = Math.floor($('.plot', el).clientWidth); if (el.dataset.w && Math.abs(w - el.dataset.w) > 1) render(el); }));
// All charts are drawn at once (about 80 ms), so the page height never moves while reading.
$$('[data-chart]').forEach(el => { render(el); size.observe(el); });
$$('.mbody').forEach(gloss);
const muName = D.mu && matchups($('.mu-root'), D.mu);
if (D.du) duels($('.du-root'), D.du, muName);

// Track the visible figure before reflow, including when a profile reorders sections.
let reading, viewWidth = innerWidth;
function rememberFigure() {
  const y = ($('.bar').offsetHeight + innerHeight) / 2;
  const el = document.elementFromPoint(innerWidth / 2, y)?.closest('figure') || document.elementFromPoint(innerWidth / 3, y)?.closest('figure');
  reading = el && { el, top: el.getBoundingClientRect().top };
}
function restoreFigure({ el, top }) {
  const target = Math.min(innerHeight / 2, Math.max(top, $('.bar').offsetHeight - el.offsetHeight / 2));
  scrollBy({ top: el.getBoundingClientRect().top - target, behavior: 'instant' });
}
addEventListener('resize', () => {
  if (viewWidth === innerWidth) return;
  viewWidth = innerWidth;
  const anchor = reading;
  if (anchor) requestAnimationFrame(() => restoreFigure(anchor));
});

function profile(p, keep) {
  if (keep) rememberFigure();
  const anchor = keep && scrollY > 40 && reading; // at the top, the page stays at the top
  const cur = keep && $$('section.q').find(s => s.offsetParent && s.getBoundingClientRect().bottom > 160), away = cur && cur.getBoundingClientRect().top < 160;
  P = p; root.dataset.profile = p; $$('#profiles button').forEach(b => b.setAttribute('aria-pressed', b.dataset.p === p)); $('#lead').innerHTML = LEAD[p]; $('#demarche').hidden = p !== 'd';
  for (const id of ORDER[p]) { const s = $('#' + id); $('#sections').append(s); $('.answer', s).innerHTML = S[id].a[p]; $('.take b', s).textContent = TAKE[p]; $('.take span', s).innerHTML = S[id].t[p]; $('.take', s).hidden = !S[id].t[p]; $('.method', s).open = p === 'd'; gloss($('.answer', s)); gloss($('.take span', s)); }
  $('#nav').innerHTML = (p === 'd' ? '<a href="#demarche">Démarche</a>' : '') + ORDER[p].map(id => `<a href="#${id}">${S[id].nav}</a>`).join('') + '<a href="#bilan">Bilan</a><a href="#annexe-matchs">Parties</a><a href="#annexe-figures">Figures</a>';
  try { localStorage.setItem('site_profile', p); } catch (e) {} hidePop();
  mapAnswer();
  nb(document.querySelector('main'));
  if (anchor) restoreFigure(anchor);
  else if (away) (cur.hidden ? $('#donnees') : cur).scrollIntoView({ behavior: 'instant' }); spy();
}
$('#profiles').onclick = e => { const b = e.target.closest('button'); if (b) profile(b.dataset.p, true); };
let ticking; function spy() { ticking = 0; rememberFigure(); const ids = $$('#nav a'), y = 170; let on; for (const a of ids) { const s = $(a.getAttribute('href')); if (s && s.getBoundingClientRect().top < y) on = a; } if (scrollY + innerHeight >= root.scrollHeight - 2 && !$$('details.annex').some(d => d.open)) on = $('#nav a[href="#bilan"]'); if (!on) $('#nav').scrollLeft = 0; for (const a of ids) { const was = a.classList.contains('on'); a.classList.toggle('on', a === on); a.ariaCurrent = a === on ? 'location' : null; if (a === on && !was) { const n = $('#nav'); n.scrollLeft = a.offsetLeft - n.offsetLeft - 40; } } }
addEventListener('scroll', () => { if (owner && owner.matches(':focus-visible')) place(); else hidePop(); tip(); if (!champTap) hi(null, null); if (!ticking) ticking = requestAnimationFrame(spy); }, { passive: true });
$('#theme').onclick = () => { const t = root.dataset.theme === 'dark' ? 'light' : 'dark'; root.dataset.theme = t; try { localStorage.setItem('site_theme', t); } catch (e) {} };

$('#nav').addEventListener('focusin', e => {
  const nav = $('#nav'), box = nav.getBoundingClientRect(), link = e.target.getBoundingClientRect();
  if (link.left < box.left || link.right > box.right) nav.scrollLeft += link.left - box.left - 10;
});

/* values table */
const nameTableButton = b => b.setAttribute('aria-label', b.textContent + ' — ' + $('h2,h3', b.closest('figure')).textContent);
$$('.tb').forEach(nameTableButton);
document.addEventListener('click', e => { const b = e.target.closest('.tb'); if (!b) return; const el = b.closest('figure'), on = !el.dataset.vals; b.textContent = on ? 'Graphique' : 'Valeurs'; nameTableButton(b); b.setAttribute('aria-expanded', on); if (on) { el.dataset.vals = 1; $('.plot', el).innerHTML = C[el.dataset.chart].vals(); nb(el); } else { delete el.dataset.vals; render(el); } });

/* chart hover, linked inside a section */
const tipEl = $('#tip');
function tip(x, y, h) { if (!h) { tipEl.hidden = true; return; } tipEl.hidden = false; tipEl.innerHTML = h; nb(tipEl); const r = tipEl.getBoundingClientRect(); tipEl.style.left = Math.max(8, x + r.width + 22 <= innerWidth ? x + 14 : x - r.width - 14) + 'px'; tipEl.style.top = (y + r.height + 24 > innerHeight ? y - r.height - 14 : y + 16) + 'px'; }
let lit; const hi = (sec, k) => { if (lit === (k && sec.id + k)) return; $$('.dim').forEach(n => n.classList.remove('dim')); lit = k && sec.id + k; if (!k) return; const shared = /^p\d$/.test(k) || CH.includes(k); $$('[data-k]', sec).forEach(n => { const f1 = n.closest('figure').dataset.chart; if (shared && n.dataset.k !== k && (/^p\d$/.test(n.dataset.k) || CH.includes(n.dataset.k))) n.classList.add('dim'); }); };
const over = e => { const t = e.target.closest('[data-tip]'), k = e.target.closest('[data-k]'), sec = e.target.closest('section'); tip(e.clientX, e.clientY, t && t.dataset.tip); hi(sec, k && k.dataset.k); };
// On a touch screen, a tapped champion stays lit while scrolling through its charts.
let champTap = null, down; const CS = $('#champions'), clearTap = () => { champTap = null; hi(null, null); };
$('#sections').addEventListener('pointermove', e => { if (e.pointerType !== 'touch' || !CS.contains(e.target)) over(e); });
$('#sections').addEventListener('pointerdown', e => { // a tap has no move event
  down = [e.clientX, e.clientY];
  if (e.pointerType === 'touch' && CS.contains(e.target)) { const t = e.target.closest('[data-tip]'); tip(e.clientX, e.clientY, t && t.dataset.tip); } else { champTap = null; over(e); }
});
CS.addEventListener('pointerup', e => {
  if (e.pointerType !== 'touch' || !down || Math.hypot(e.clientX - down[0], e.clientY - down[1]) > 8) return;
  const k = e.target.closest('[data-k]')?.dataset.k; champTap = CH.includes(k) && k !== champTap ? k : null; hi(CS, champTap);
});
document.addEventListener('pointerdown', e => { if (!e.target.closest('#sections')) clearTap(); if (!e.target.closest('[data-chart=hero]')) $('#cross')?.setAttribute('visibility', 'hidden'); });
$('#sections').addEventListener('pointerleave', e => { if (e.pointerType !== 'touch') { tip(); hi(null, null); } });

/* definitions: open on hover, focus or tap, on whichever side has room */
const pop = $('#pop'); let owner, pinned, timer;
function hidePop() { clearTimeout(timer); if (owner) { owner.setAttribute('aria-expanded', false); owner.removeAttribute('aria-describedby'); } owner = pinned = null; pop.hidden = true; }
function showPop(b) { if (owner === b) { clearTimeout(timer); return; } hidePop(); owner = b; b.setAttribute('aria-expanded', true); b.setAttribute('aria-describedby', 'pop'); pop.textContent = b.dataset.n; nb(pop); pop.hidden = false; place(); }
function place() { pop.style.maxHeight = ''; const b = owner, r = b.getClientRects()[0], ph = pop.offsetHeight, below = innerHeight - r.bottom - 14, above = r.top - $('.bar').offsetHeight - 14, down = below >= ph || below >= above;
  pop.style.maxHeight = Math.max(90, down ? below : above) + 'px'; pop.style.left = Math.max(12, Math.min(innerWidth - pop.offsetWidth - 12, r.left + r.width / 2 - pop.offsetWidth / 2)) + 'px'; pop.style.top = (down ? r.bottom + 8 : r.top - pop.offsetHeight - 8) + 'px'; }
const later = () => { clearTimeout(timer); timer = setTimeout(() => { if (!pinned) hidePop(); }, 180); };
document.addEventListener('pointerover', e => { if (e.pointerType !== 'mouse') return; const b = e.target.closest('.t'); if (b) showPop(b); else if (e.target.closest('#pop')) clearTimeout(timer); else if (owner) later(); });
document.addEventListener('click', e => { const b = e.target.closest('.t'); if (b) { if (pinned === b) hidePop(); else { showPop(b); pinned = b; } } else if (!e.target.closest('#pop')) hidePop(); });
document.addEventListener('focusin', e => { if (e.target.matches('.t:focus-visible')) showPop(e.target); else if (owner && !pinned) hidePop(); });
document.addEventListener('keydown', e => { if (e.key === 'Escape') { hidePop(); tip(); clearTap(); } }); addEventListener('resize', hidePop);

/* map controls */
const mapSync = () => { $$('#mcmp button').forEach(b => b.setAttribute('aria-pressed', b.dataset.v === M.cmp)); $('#mty').hidden = M.cmp === 'ty'; };
// The written answer describes the first view. With other filters, it gives the size of the two groups instead.
function mapAnswer() {
  const box = $('#carte .answer'), n = CMP[M.cmp];
  if (M.cmp === 'res' && !M.champ && !M.st && !M.ty) { box.innerHTML = S.carte.a[P]; gloss(box); return nb(box); }
  const [a, b] = mapSel();
  box.textContent = `${n[0]} : ${pl(a.length, 'événement')}. ${n[1]} : ${pl(b.length, 'événement')}. ` + (a.length && b.length ? 'Chaque carte montre la répartition des combats de son groupe.' : 'Il manque un groupe pour comparer les deux répartitions.');
  nb(box);
}
const mapGo = () => { mapAnswer(); mapSync(); const el = $('[data-chart=zones]'); if (el.dataset.vals) { $('.plot', el).innerHTML = C.zones.vals(); nb(el); mapDraw(); } else render(el); }; mapSync();
$('#mcmp').onclick = e => { const b = e.target.closest('button'); if (b) { M.cmp = b.dataset.v; mapGo(); } };
$('#mch').onchange = e => { M.champ = e.target.value; mapGo(); }; $('#mst').onchange = e => { M.st = e.target.value; mapGo(); }; $('#mty').onchange = e => { M.ty = e.target.value; mapGo(); };

/* annexes */
const MO = ['janv.', 'févr.', 'mars', 'avr.', 'mai', 'juin', 'juil.', 'août', 'sept.', 'oct.', 'nov.', 'déc.'];
let shown = 50; const uniq = k => [...new Set(D.matches.map(m => m[k]))].sort();
$('#fc').innerHTML = '<option value="">Tous les champions</option>' + uniq('c').map(c => `<option value="${c}">${champ(c)}</option>`).join(''); $('#fq').innerHTML = '<option value="">Toutes les files</option>' + uniq('q').map(c => `<option>${c}</option>`).join('');
function games() { const r = D.matches.filter(m => (!$('#fc').value || m.c === $('#fc').value) && (!$('#fp').value || m.p === +$('#fp').value) && (!$('#fq').value || m.q === $('#fq').value) && ($('#fw').value === '' || m.w === +$('#fw').value));
  $('#fn').textContent = r.length ? `${parts(r.length)}, ${f(100 * r.filter(m => m.w).length / r.length, 0)} % de victoires` : 'Aucune partie avec ces filtres';
  $('#games').innerHTML = `<thead><tr>${['Mois', 'Champion', 'Rôle', 'File de jeu', 'Résultat', 'Durée', 'Éliminations / morts / aides', 'Vision/min', 'Or/min'].map(h => `<th scope="col">${h}</th>`).join('')}</tr></thead><tbody>${r.slice(0, shown).map(m => `<tr tabindex="-1"><td>${MO[+m.dt.slice(5) - 1]} ${m.dt.slice(0, 4)}</td><td>${champ(m.c)}</td><td>${{ 'Bot (ADC)': 'Voie du bas', Top: 'Voie du haut', Mid: 'Voie du milieu', Other: 'Autre' }[m.r] || m.r}</td><td>${m.q}</td><td>${m.w ? 'Victoire' : 'Défaite'}</td><td>${f(m.d, 0)} min</td><td>${m.k} / ${m.de} / ${m.as}</td><td>${f(m.vis, 2)}</td><td>${f(m.gld, 0)}</td></tr>`).join('')}</tbody>`; $('#moreg').hidden = shown >= r.length; $('#moreg').textContent = r.length - shown > 50 ? 'Afficher 50 parties de plus' : 'Afficher la suite'; nb($('#annexe-matchs')); }
$$('#fc,#fp,#fq,#fw').forEach(s => s.onchange = () => { shown = 50; games(); }); $('#moreg').onclick = () => { const next = shown; shown += 50; games(); $$('#games tbody tr')[next]?.focus({ preventScroll: true }); };
$('#annexe-matchs').addEventListener('toggle', games, { once: true });
const FT = ['Audit des parties et des files', 'Phases, pauses et comptes', 'Distributions par phase', 'Niveau des autres joueurs', 'Expérience avec le champion et vision', 'Séries de défaites', 'Or par minute et mode', 'Vision et victoire en Support', 'Coefficients et courbe ROC', 'Validation temporelle', 'Trois dimensions de jeu', 'Vision et objectifs', 'Avance initiale et durée', 'Sept indicateurs, médianes par phase', '', 'Champions et durée', 'Profil des champions', 'Adoption du Brouilleur', 'Objets et victoire', 'Moment du passage au Brouilleur', 'Carte des combats'];
$('#annexe-figures').addEventListener('toggle', () => { const F = JSON.parse($('#figs').textContent); $('#gal').innerHTML = Object.keys(F).map(k => `<button data-f="${k}"><img alt="" loading="lazy">${FT[+k.slice(3)]}</button>`).join(''); $$('#gal button').forEach(b => {
    const preview = $('img', b);
    preview.onerror = () => {
      b.disabled = true;
      preview.remove();
      b.append(' — Image inaccessible. Ouvrir la version autonome du site.');
    };
    preview.src = F[b.dataset.f]; b.onclick = () => { $('#zoom img').src = F[b.dataset.f]; $('#zoom img').alt = b.textContent; $('#zoom').showModal(); }; }); }, { once: true });
$('#zoom button').onclick = () => $('#zoom').close(); $('#zoom').onclick = e => { if (e.target.id === 'zoom') e.target.close(); };
// Annexes are closed by default: open them when a link or the address points to one.
const reach = () => { let d; try { d = location.hash.length > 1 && $(location.hash); } catch (e) {} if (!d) return; const go = () => requestAnimationFrame(() => d.scrollIntoView({ behavior: 'instant' })); if (d.matches('details') && !d.open) { d.addEventListener('toggle', go, { once: true }); d.open = true; } else go(); };
addEventListener('hashchange', () => { if (location.hash.startsWith('#annexe')) reach(); });
$('#nav').addEventListener('click', e => { const a = e.target.closest('a'); if (a && a.hash === location.hash && a.hash.startsWith('#annexe')) { e.preventDefault(); reach(); } });

// A profile can be shared in the address: ?profil=recruteur, joueur or datascientist.
let start = { recruteur: 'r', joueur: 'p', datascientist: 'd' }[new URLSearchParams(location.search).get('profil')]; if (!start) try { start = localStorage.getItem('site_profile'); } catch (e) {} profile(ORDER[start] ? start : 'r');
if (location.hash) reach();
