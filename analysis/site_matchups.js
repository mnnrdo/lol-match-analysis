// The only global entry point. Indices in the R export start at one.
function matchups(root, M) {
  const get = s => $(s, root), all = s => $$(s, root);
  const names = { AurelionSol: 'Aurelion Sol', Belveth: 'Bel’Veth', Chogath: 'Cho’Gath',
    DrMundo: 'Dr. Mundo', FiddleSticks: 'Fiddlesticks', JarvanIV: 'Jarvan IV', Kaisa: 'Kai’Sa',
    Khazix: 'Kha’Zix', KogMaw: 'Kog’Maw', KSante: 'K’Santé', Leblanc: 'LeBlanc', LeeSin: 'Lee Sin',
    MasterYi: 'Maître Yi', MonkeyKing: 'Wukong', Nunu: 'Nunu et Willump', RekSai: 'Rek’Sai',
    Seraphine: 'Séraphine', TahmKench: 'Tahm Kench', TwistedFate: 'Twisted Fate', XinZhao: 'Xin Zhao' };
  const labels = M.champions.map(c => names[c] || champ(c));
  const name = id => id < 0 ? M.classes[-id - 1] + 's' : labels[id - 1];
  const clean = s => s.normalize('NFD').toLowerCase().replace(/[^a-z0-9]/g, '');
  const search = labels.map((s, i) => [clean(s), clean(M.champions[i])]);
  const matches = (id, q) => search[id - 1].some(s => s.includes(q));
  const pct = x => f(100 * x) + ' %', pos = x => 100 * x + '%';
  const az = new Intl.Collator('fr'), alpha = (a, b) => az.compare(name(a.id), name(b.id));
  const byGames = (a, b) => b.n - a.n || alpha(a, b);
  const mine = [...new Set(M.vues[0].map(row => row[0]))], selected = new Set();
  const mobile = matchMedia('(max-width:700px)');
  let view = 0, rows = [], shown = 0;

  // Merge repetitions within a session across all selected champions and queues.
  function calculate(view, selected, queue, phase) {
    const totals = new Map(), played = new Map();
    for (const block of M.vues[view]) {
      const [me, file, session] = block;
      if (queue && file !== queue || phase && M.phases[session - 1] !== phase) continue;
      const keep = !selected.size || selected.has(me);
      for (let i = 3; i < block.length; i += 3) {
        const id = block[i], n = block[i + 1], v = block[i + 2];
        if (!id) played.set(me, (played.get(me) || 0) + n);
        if (!keep) continue;
        if (!totals.has(id)) totals.set(id, { id, n: 0, v: 0, counts: new Map() });
        const r = totals.get(id);
        r.n += n; r.v += v;
        r.counts.set(session, (r.counts.get(session) || 0) + n);
      }
    }
    const { n, v } = totals.get(0) || { n: 0, v: 0 }, mean = n ? v / n : null;
    totals.delete(0);
    const z = 1.959963984540054, k = M.k[view];
    for (const r of totals.values()) {
      r.sessions = r.counts.size;
      r.visible = r.n >= M.seuils[view] && r.sessions >= M.sessions;
      if (!r.visible) continue;
      // Approximate Wilson interval with effective sample size for repeated sessions.
      const e = r.n ** 2 / [...r.counts.values()].reduce((s, x) => s + x * x, 0), p = r.v / r.n;
      const mid = (e * p + z * z / 2) / (e + z * z);
      const half = z * Math.sqrt(e * p * (1 - p) + z * z / 4) / (e + z * z);
      r.rate = p; r.lo = Math.max(0, mid - half); r.hi = Math.min(1, mid + half);
      if (r.id > 0) r.smooth = (e * p + k * mean) / (e + k);
    }
    return { n, v, mean, played, totals };
  }

  root.classList.add('mu-box');
  root.innerHTML = `<div class="mu-head">
    ${root.previousElementSibling?.matches('h3') ? '' : '<h3>Mes victoires selon l’adversaire</h3>'}
    <div class="mu-views seg" role="group" aria-label="Adversaires à comparer">
      <button type="button">Dans l’équipe adverse</button><button type="button">Support contre Support</button>
    </div>
    <button type="button" class="mu-clear" hidden>Réinitialiser</button>
  </div>
  <div class="mu-filters">
    <div class="mu-pick">
      <span>Mes champions</span>
      <button type="button" class="mu-toggle" aria-expanded="false"><span class="sr">Mes champions, </span><span class="mu-choice"></span></button>
      <div class="mu-menu" hidden>
        <p>Un ou plusieurs choix possibles</p>
        <input type="search" aria-label="Rechercher parmi mes champions" placeholder="Rechercher un champion">
        <div class="mu-options" role="group" aria-label="Mes champions, plusieurs choix possibles"></div>
        <p class="mu-none" hidden>Aucun champion trouvé.</p>
        <div class="mu-actions"><button type="button" class="mu-all">Tous</button><button type="button" class="mu-close">Terminé</button></div>
      </div>
    </div>
    <label>File de jeu<select class="mu-file">
      <option value="0">Toutes les files</option><option value="400">Normal Draft</option><option value="480">Swiftplay</option>
      <option value="420">Classée solo/duo</option><option value="440">Classée flexible</option>
    </select></label>
    <label>Phase<select class="mu-phase"><option value="0">Toutes les phases</option>${[1, 2, 3, 4].map(p => `<option value="${p}">Phase ${p}</option>`).join('')}</select></label>
    <label>Trier par<select class="mu-sort" aria-label="Trier par nombre de parties, taux de victoire ou nom">
      <option value="n">Parties</option><option value="low">Taux croissant</option>
      <option value="high">Taux décroissant</option><option value="az">Nom</option>
    </select></label>
    <label>Adversaire<input class="mu-find" type="search" placeholder="Nom du champion"></label>
  </div>
  <p class="mu-print"></p>
  <div role="status" aria-live="polite" aria-atomic="true">
    <p class="mu-summary"></p><p class="mu-info sub"></p>
  </div>
  <div class="mu-widen"></div>
  <div class="mu-key">
    <span><i class="mu-sample"></i>Taux de victoire et intervalle à 95 %</span>
    <span><i class="mu-mark"></i>Ma moyenne</span>
  </div>
  <div class="mu-columns mu-grid" aria-hidden="true">
    <span>Champion</span><span>Victoires</span><span>Taux</span><span class="mu-axis"><span>0 %</span><span>50 %</span><span>100 %</span></span>
  </div>
  <div class="mu-list"></div>
  <button type="button" class="mu-more"></button>
  <p class="mu-note note">${name(M.test.id)} est le Support adverse qui me réussit le moins, avec ${pl(M.test.v, 'victoire')} sur ${parts(M.test.games)}. Parmi autant d’adversaires, cela peut être un hasard.</p>`;

  const picker = get('.mu-pick'), toggle = get('.mu-toggle'), menu = get('.mu-menu'), options = get('.mu-options');
  const filter = get('.mu-menu input'), file = get('.mu-file'), phase = get('.mu-phase'), sort = get('.mu-sort'), find = get('.mu-find');
  const list = get('.mu-list'), more = get('.mu-more'), clear = get('.mu-clear'), widen = get('.mu-widen');
  const views = all('.mu-views button');

  function choices(played) {
    options.innerHTML = mine.map(id => ({ id, n: played.get(id) || 0 })).sort(byGames).map(({ id, n }) =>
      `<label><input type="checkbox" value="${id}" ${selected.has(id) ? 'checked' : ''}>
        <span>${name(id)}</span><span>${parts(n)}</span></label>`).join('');
    filter.value = ''; filterChoices();
  }
  function filterChoices() {
    const q = clean(filter.value);
    for (const box of all('.mu-options input')) box.parentElement.hidden = !matches(+box.value, q);
    get('.mu-none').hidden = !!options.querySelector('label:not([hidden])');
    options.scrollTop = 0;
  }
  function openMenu(on) {
    menu.hidden = !on;
    toggle.setAttribute('aria-expanded', on);
    if (on) { filter.value = ''; filterChoices(); filter.focus(); }
    else toggle.focus({ preventScroll: true });
  }
  toggle.onclick = () => openMenu(menu.hidden);
  filter.oninput = filterChoices;
  picker.onkeydown = e => {
    if (e.key === 'Escape' && !menu.hidden) { e.preventDefault(); openMenu(false); }
  };
  picker.onfocusout = e => {
    if (!picker.contains(e.relatedTarget)) { menu.hidden = true; toggle.setAttribute('aria-expanded', false); }
  };
  options.onchange = e => {
    const box = e.target;
    if (box.checked) selected.add(+box.value); else selected.delete(+box.value);
    update();
  };
  get('.mu-close').onclick = () => openMenu(false);
  get('.mu-all').onclick = () => { selected.clear(); update(true); openMenu(false); };

  function line(r) {
    const wins = `${r.v} sur ${r.n}`, sessions = pl(r.sessions, 'session');
    if (!r.visible) return `<div class="mu-rare"><b>${name(r.id)}</b><span>${pl(r.v, 'victoire')} sur ${parts(r.n)} · ${sessions}</span></div>`;
    return `<details class="mu-row"><summary class="mu-grid">
      <b>${name(r.id)}</b><span><span class="sr">Victoires, </span>${wins}</span><strong>${pct(r.rate)}</strong>
      <span class="mu-track" aria-hidden="true"><i style="left:${pos(r.lo)};right:${pos(1 - r.hi)}"></i><b style="left:${pos(r.rate)}"></b></span>
    </summary><div class="mu-detail">
      <span>${sessions}</span><span>Intervalle à 95 % de <b>${pct(r.lo)} à ${pct(r.hi)}</b></span>
      ${r.id > 0 ? `<span>Taux lissé <b>${pct(r.smooth)}</b></span><p>Quand j’ai peu de parties, le lissage rapproche davantage mon taux de la moyenne de la sélection.</p>` : ''}
    </div></details>`;
  }
  function nextPage(focus) {
    const start = shown;
    shown = Math.min(shown + (mobile.matches ? 5 : 8), rows.length);
    list.insertAdjacentHTML('beforeend', rows.slice(start, shown).map(line).join(''));
    more.hidden = shown === rows.length;
    more.textContent = `Voir plus (${shown} sur ${rows.length})`;
    if (focus) {
      const first = list.children[start], next = first.querySelector('summary') || first;
      if (next === first) next.tabIndex = -1;
      next.focus({ preventScroll: true });
    }
  }
  more.onclick = () => nextPage(true);

  function update(refresh = false) {
    const { n, v, mean, played, totals } = calculate(view, selected, +file.value, +phase.value);
    const chosen = [...selected].map(name).join(', '), q = clean(find.value);
    if (refresh) choices(played);
    views.forEach((b, i) => b.setAttribute('aria-pressed', view === i));
    clear.hidden = !selected.size && !+file.value && !+phase.value && sort.value === 'n' && !find.value;
    get('.mu-choice').textContent = chosen || 'Tous';
    get('.mu-print').textContent = [views[view].textContent, chosen || 'Tous mes champions', file.selectedOptions[0].textContent, phase.selectedOptions[0].textContent].join(' · ');
    const opponents = [...totals.values()].filter(r => r.id > 0), eligible = opponents.filter(r => r.visible);
    const fallback = !q && !eligible.length;
    const min = `${M.seuils[view]} parties sur ${M.sessions} sessions différentes`;
    const info = [], actions = [];
    if (q) {
      const exact = search.findIndex(aliases => aliases.includes(q)) + 1;
      rows = opponents.filter(r => exact ? r.id === exact : matches(r.id, q));
      if (!rows.length && n) info.push('Je n’ai croisé aucun adversaire de ce nom dans cette sélection.');
      else if (rows.some(r => !r.visible)) info.push(`En dessous de ${min}, je ne donne pas de taux par adversaire.`);
      actions.push(['find', 'Effacer la recherche']);
    } else if (fallback) {
      rows = [...totals.values()].filter(r => r.id < 0 && r.visible);
      if (n) info.push(`Aucun adversaire n’atteint le minimum de ${min}.`);
      if (rows.length) info.push('Je regroupe les adversaires par classe. Je compte chaque classe une seule fois par partie.');
      else if (n) info.push('Même par classe, j’ai trop peu de parties.');
    } else {
      rows = eligible;
      info.push(`${eligible.length} champions adverses sur ${opponents.length}, croisés au moins ${M.seuils[view]} fois sur ${M.sessions} sessions ou plus.`);
    }
    const missing = [...selected].filter(id => !played.has(id));
    if (missing.length && n) info.push(`Je n’ai aucune partie avec ${missing.map(name).join(', ')} avec ces filtres.`);
    if (fallback || !rows.length) {
      if (selected.size) actions.push(['add', 'Ajouter un champion'], ['all', 'Tous mes champions']);
      if (+file.value) actions.push(['file', 'Toutes les files']);
      if (+phase.value) actions.push(['phase', 'Toutes les phases']);
      if (view) actions.push(['team', 'Toute l’équipe adverse']);
    }
    widen.innerHTML = actions.map(([key, text]) => `<button type="button" data-action="${key}">${text}</button>`).join('');
    get('.mu-summary').innerHTML = n ? `${q ? 'Tous adversaires confondus, j’ai' : 'J’ai'} gagné <b>${parts(v)} sur ${n}</b> (${pct(mean)}).`
      : 'Je n’ai aucune partie avec cette sélection.';
    get('.mu-info').textContent = info.join(' ');
    const chart = rows.some(r => r.visible);
    get('.mu-key').hidden = !chart;
    get('.mu-columns').hidden = !chart;
    get('.mu-columns span').textContent = fallback ? 'Classe' : 'Champion';
    if (chart) list.style.setProperty('--mu-mean', pos(mean));
    const direction = sort.value === 'low' ? 1 : sort.value === 'high' ? -1 : 0;
    rows.sort((a, b) => {
      if (a.visible !== b.visible) return a.visible ? -1 : 1;
      if (sort.value === 'az') return alpha(a, b);
      if (direction && a.visible) return direction * (a.rate - b.rate) || byGames(a, b);
      return byGames(a, b);
    });
    list.replaceChildren(); shown = 0; nextPage(false);
  }

  views.forEach((button, i) => button.onclick = () => { view = i; update(true); });
  file.onchange = phase.onchange = () => update(true);
  sort.onchange = find.oninput = () => update();
  clear.onclick = () => {
    selected.clear(); file.value = phase.value = '0'; sort.value = 'n'; find.value = '';
    update(true); toggle.focus();
  };
  widen.onclick = e => {
    const key = e.target.dataset.action;
    if (!key) return;
    if (key === 'add') { openMenu(true); return; }
    if (key === 'find') find.value = '';
    if (key === 'all') selected.clear();
    if (key === 'file') file.value = '0';
    if (key === 'phase') phase.value = '0';
    if (key === 'team') view = 0;
    update(true);
    ({ find, all: toggle, file, phase, team: views[0] })[key].focus();
  };
  mobile.onchange = () => update();
  update(true);
  return name;
}
