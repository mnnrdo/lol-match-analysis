// Who I take down and who takes me down. Shown only when data/duels.csv has been collected.
// Opponents are rows, my champions and the four phases are columns. Column headers are the filters.
// Rows: [my champion, phase, opponent, games, kills, assists, deaths], champion indices start at one.
function duels(root, M, name) {
  const FEW = 5, STEP = 12, R = 17, OTHERS = 0, PHASES = [1, 2, 3, 4];
  const top8 = M.games.map((n, i) => ({ id: i + 1, n })).filter(m => m.n).sort((a, b) => b.n - a.n).slice(0, 8).map(m => m.id);
  const group = me => top8.includes(me) ? me : OTHERS;
  const label = id => id === OTHERS ? 'Autres' : name(id);
  const S = { view: 'v', sort: 't', per: false, count: STEP, open: null, find: '' };
  const champs = new Set(), phases = new Set();
  let narrow = false, phone = false;

  const nf = [0, 1, 2].map(d => new Intl.NumberFormat('fr-FR', { minimumFractionDigits: d, maximumFractionDigits: d }));
  const pl = (n, word, words = word + 's') => `${nf[0].format(n)}\u00a0${n < 2 ? word : words}`;
  const plain = s => s.normalize('NFD').replace(/[^a-z0-9]/gi, '').toLowerCase();
  const of_ = s => (/^[AEIOUÉ]/.test(s) ? 'd’' : 'de ') + `<b>${s}</b>`;
  const list = (a, word) => a.length < 2 ? a.join('') : a.slice(0, -1).join(', ') + ` ${word} ` + a.at(-1);
  const el = c => root.querySelector('.' + c);
  const chip = (k, v, text) => `<button type="button" class="du-chip" data-k="${k}" data-v="${v}">${text}</button>`;
  const everyone = [...top8, OTHERS];

  root.classList.add('du-root');
  root.innerHTML = `<h3 class="sr">Mes victimes et mes bourreaux</h3>
    <div class="du-top">
      <div class="du-tabs" role="group" aria-label="Vue">
        <button type="button" data-k="view" data-v="v"><svg width="24" height="16" viewBox="0 0 24 16" aria-hidden="true"><circle cx="4" cy="8" r="4"/><path d="M11 8h11M17 3l5 5-5 5"/></svg><b>Mes victimes</b></button>
        <button type="button" data-k="view" data-v="d"><svg width="24" height="16" viewBox="0 0 24 16" aria-hidden="true"><circle cx="4" cy="8" r="4"/><path d="M23 8H12M17 3l-5 5 5 5"/></svg><b>Mes bourreaux</b></button>
      </div>
      <div class="du-tools">
        <div class="du-seg" role="group" aria-label="Unité"><button type="button" data-k="per" data-v="0">En tout</button><button type="button" data-k="per" data-v="1">Par partie</button></div>
        <input class="du-find" type="search" placeholder="Malphite, Lux…" aria-label="Chercher un champion adverse" autocomplete="off" spellcheck="false">
      </div>
    </div>
    <div class="du-filters">
      <div role="group" aria-label="Mes champions, plusieurs choix possibles"><span class="du-lab">Mes champions</span>${everyone.map(c => chip('champ', c, label(c))).join('')}</div>
      <div role="group" aria-label="Phases, plusieurs choix possibles">${PHASES.map(p => chip('phase', p, 'Phase ' + p)).join('')}</div>
    </div>
    <div class="du-saybox"><p class="du-say" role="status"></p><button type="button" class="du-reset" data-k="reset" aria-label="Effacer les filtres" title="Effacer les filtres">✕</button></div>
    <div class="du-table" role="table" aria-label="Champions adverses en lignes, mes champions en colonnes"><div class="du-row du-head" role="row"></div><div class="du-sums" role="rowgroup"></div><div class="du-body" role="rowgroup"></div></div>
    <div class="du-foot"><div class="du-key"></div><div class="du-btns"><button type="button" data-k="more"></button><button type="button" data-k="less">Réduire</button></div></div>
    <div class="du-tip" hidden></div>`;

  const NONE = { n: 0, k: 0, a: 0, d: 0 };
  // Sum the selected rows, grouped by key(). useC and useP apply the champion and phase filters.
  const sum = (useC, useP, key) => {
    const out = new Map();
    for (const [me, p, id, n, k, a, d] of M.rows) {
      const g = group(me);
      if (useC && champs.size && !champs.has(g) || useP && phases.size && !phases.has(p)) continue;
      const at = key(g, p, id);
      let r = out.get(at);
      if (!r) out.set(at, r = { id, n: 0, k: 0, a: 0, d: 0 });
      r.n += n; r.k += k; r.a += a; r.d += d;
    }
    return at => out.get(at) || (at === undefined ? [...out.values()] : NONE);
  };

  const disc = (r, v, max, size = 36) => {
    const big = Math.max(1.5, R * Math.sqrt(Math.min(1, v / max)));
    return `<svg width="${size}" height="${size}" viewBox="-18 -18 36 36" aria-hidden="true"><circle class="du-a" r="${big.toFixed(1)}"/>${S.view === 'v' && r.k ? `<circle class="du-k" r="${Math.max(1.5, big * Math.sqrt(r.k / (r.k + r.a))).toFixed(1)}"/>` : ''}</svg>`;
  };

  // One line across the four phases. It rises and gets thicker with the number per game, and turns pale where there are few games. It disappears where there is nothing.
  const ribbon = (ph, of, max, id) => {
    const H = 26, STEPS = 16, w = v => Math.min(1, 12 * v) + 5.5 * v, y = v => H - 5 - (H - 10) * v;
    const seen = ph.map((x, i) => ({ x: 25 + 50 * i, v: x.n ? Math.min(1, of(x) / x.n / max) : null })).filter(q => q.v !== null);
    const pts = seen.flatMap((q, j) => { const r = seen[j + 1]; return !r ? [q] : Array.from({ length: STEPS }, (_, k) => ({ x: q.x + (r.x - q.x) * k / STEPS, v: q.v + (r.v - q.v) * (1 - Math.cos(Math.PI * k / STEPS)) / 2 })); });
    const edge = s => pts.map((q, k) => {
      const a = pts[Math.max(0, k - 1)], b = pts[Math.min(pts.length - 1, k + 1)], dx = b.x - a.x || 1, dy = y(b.v) - y(a.v), h = s * w(q.v) / 2 / Math.hypot(dx, dy);
      return `${(q.x - h * dy).toFixed(1)} ${(y(q.v) + h * dx).toFixed(2)}`;
    });
    const top = edge(-1), low = edge(1).reverse(), cap = (q, to) => `A${(w(q.v) / 2).toFixed(2)} ${(w(q.v) / 2).toFixed(2)} 0 0 1 ${to}`;
    const alpha = (x, i) => (phases.size && !phases.has(i + 1) ? .15 : 1) * (!of(x) ? 0 : x.n < FEW ? .3 : 1);
    // Next to an empty phase, the colour holds, then drops quickly.
    const hold = i => !of(ph[i]) ? .13 : [ph[i - 1], ph[i + 1]].some(x => x && !of(x)) ? .07 : 0;
    return `<svg viewBox="0 0 200 ${H}" height="${H}" aria-hidden="true"><linearGradient id="du-g${id}" gradientUnits="userSpaceOnUse" x1="25" x2="175" y1="0" y2="0">${ph.map((x, i) => [-1, 1].map(s => `<stop offset="${Math.max(0, Math.min(1, i / 3 + s * hold(i))).toFixed(3)}" stop-color="var(--du-word)" stop-opacity="${alpha(x, i).toFixed(2)}"/>`).join('')).join('')}</linearGradient><path fill="url(#du-g${id})" d="M${top.join('L')}${cap(pts.at(-1), low[0])}L${low.join('L')}${cap(pts[0], top[0])}Z"/></svg>`;
  };

  let info = new Map();
  const draw = () => {
    const active = document.activeElement, back = root.contains(active) && active.dataset.k ? `[data-k="${active.dataset.k}"][data-v="${active.dataset.v}"]` : '';
    const victims = S.view === 'v', sort = victims ? S.sort : 't';
    const of = r => !victims ? r.d : r.k + r.a, key = r => sort === 't' ? of(r) : r[sort], unit = r => S.per ? r.n || 1 : 1, val = r => of(r) / unit(r);
    const digits = !S.per ? 0 : victims ? 1 : 2, num = x => nf[digits].format(x), rate = x => nf[victims ? 1 : 2].format(x);
    root.classList.toggle('du-parted', sort !== 't');
    root.style.setProperty('--du-hue', `var(--${victims ? 'c1' : 'c2'})`);
    root.style.setProperty('--du-word', `var(--${victims ? 'strong' : 'c2'})`);
    root.style.setProperty('--du-out', `var(--${victims ? 'c3' : 'c2'})`);
    root.style.setProperty('--du-ink', `var(--${victims ? 'ink' : 'c2'})`);

    // On a phone: five champions and the others, unless the selection needs more.
    let cols = everyone;
    if (phone && !champs.has(OTHERS)) {
      const extra = [...champs].filter(c => top8.indexOf(c) > 4), keep = top8.slice(0, 5).filter(c => champs.has(c));
      if (extra.length + keep.length <= 5) {
        const fill = top8.slice(0, 5).filter(c => !champs.has(c)).slice(0, 5 - extra.length - keep.length);
        cols = [...top8.filter(c => extra.includes(c) || keep.includes(c) || fill.includes(c)), OTHERS];
      }
    }
    // On a phone, the last column also holds the main champions that have no column of their own.
    const hidden = everyone.filter(c => !cols.includes(c)), colLabel = c => c === OTHERS && hidden.length ? 'Reste' : label(c);
    const col = g => cols.includes(g) ? g : OTHERS;

    const total = sum(1, 1, (g, p, id) => id), cell = sum(0, 1, (g, p, id) => id + '|' + col(g)), phase = sum(1, 0, (g, p, id) => id + '|' + p);
    const least = champs.size || phases.size ? FEW : 2 * FEW;
    const ranked = total().filter(r => of(r) && (!S.per || r.n >= least)).sort((x, y) => key(y) / unit(y) - key(x) / unit(x) || val(y) - val(x) || y.n - x.n);
    const query = plain(S.find), found = query && M.games.map((_, i) => i + 1).filter(id => plain(name(id)).includes(query)).sort((x, y) => plain(name(y)).startsWith(query) - plain(name(x)).startsWith(query));
    const all = query ? found.map(total).filter(r => r.n) : ranked, rows = all.slice(0, S.count);
    const openId = query && all.length === 1 && S.open === null ? all[0].id : S.open;
    const subject = rows.find(r => r.id === openId) || rows[0];

    // Shared scales: searching for a name does not change the circle sizes.
    const peak = a => Math.max(S.per ? .1 : 1, ...a);
    const maxCell = peak(ranked.flatMap(r => cols.map(c => cell(r.id + '|' + c))).filter(r => r.n && (!S.per || r.n >= FEW)).map(val));
    const maxTotal = peak((query ? [...ranked, ...rows] : rows).map(val));
    const maxPhase = Math.max(.1, ...ranked.slice(0, 60).flatMap(r => PHASES.map(p => phase(r.id + '|' + p))).filter(r => r.n >= FEW).map(r => of(r) / r.n));

    root.querySelectorAll('.du-top [data-k]').forEach(b => b.setAttribute('aria-pressed', b.dataset.k === 'view' ? b.dataset.v === S.view : !!+b.dataset.v === S.per));
    el('du-reset').hidden = !champs.size && !phases.size && !query;

    // Sentence
    const who = [champs.size && 'En jouant ' + list([...champs].map(c => c === OTHERS ? 'mes autres champions' : name(c)), 'ou'), phases.size && (champs.size ? 'en phase ' : 'En phase ') + list([...phases].sort(), 'ou')].filter(Boolean).join(' ') || (S.per ? 'En moyenne' : 'Au total');
    el('du-say').innerHTML = !subject ? '' : (() => {
      const nm = name(subject.id), v = key(subject), times = `<b>${num(v / unit(subject))}\u00a0fois${S.per ? ' par partie' : ''}</b>`, end = (S.per ? ', sur ' : ' en ') + pl(subject.n, 'partie');
      const what = !victims ? v ? `<b>${nm}</b> m’a éliminée ${times}` : `<b>${nm}</b> ne m’a jamais éliminée`
        : sort === 'k' ? v ? `j’ai éliminé <b>${nm}</b> ${times}` : `je n’ai jamais éliminé <b>${nm}</b>`
        : sort === 'a' ? v ? `j’ai aidé ${times} à éliminer <b>${nm}</b>` : `je n’ai jamais aidé à éliminer <b>${nm}</b>`
        : v ? `j’ai participé ${times} à l’élimination ${of_(nm)}` : `je n’ai jamais participé à l’élimination ${of_(nm)}`;
      return `${who}, ${what}${end}. ` + (subject.n < FEW ? '<small>Peu de parties, prudence.</small>' : '');
    })();

    // Headers and totals
    const colClass = c => champs.size ? champs.has(c) ? 'du-on' : 'du-off' : '';
    const headKey = cols.join() + narrow + victims;
    if (el('du-head').dataset.key !== headKey) {
      el('du-head').dataset.key = headKey;
      el('du-head').style.setProperty('--du-n', cols.length);
      el('du-head').innerHTML = `<span role="columnheader"><span class="sr">Champion adverse</span></span><div class="du-sort" role="columnheader" aria-label="Trier">${victims ? [['t', 'Total'], ['k', '<i style="background:var(--c1)"></i>Éliminations'], ['a', '<i style="background:var(--c3)"></i>Aides']].map(([v, t]) => `<button type="button" data-k="sort" data-v="${v}">${t}</button>`).join('') : '<span>Mes morts ↓</span>'}</div><div class="du-cells"><span class="du-span">Mes champions</span>${cols.map(c => `<span role="columnheader">${narrow ? colLabel(c) : chip('champ', c, label(c))}</span>`).join('')}</div><div class="du-ph"><span class="du-span">Phases, par partie</span>${PHASES.map(p => `<span role="columnheader">${chip('phase', p, 'P' + p).replace('>P', ` aria-label="Phase ${p}">P`)}</span>`).join('')}</div>`;
    }
    if (narrow) el('du-head').querySelectorAll('.du-cells [role]').forEach((s, i) => s.className = champs.size && !champs.has(cols[i]) ? 'du-isoff' : '');
    root.querySelectorAll('[data-k=sort]').forEach(b => b.setAttribute('aria-pressed', b.dataset.v === sort));
    root.querySelectorAll('.du-chip').forEach(b => b.setAttribute('aria-pressed', (b.dataset.k === 'champ' ? champs : phases).has(+b.dataset.v)));
    const mTotal = sum(1, 1, () => 'x')('x'), mCol = sum(0, 1, col), mPhase = sum(1, 0, (g, p) => p);
    const games = r => r.n / 5, big = r => S.per ? r.n ? num(of(r) / games(r)) : '–' : nf[0].format(of(r));
    const margin = (cls, title, tot, f, fp) => `<div class="du-row du-margin ${cls}" role="row"><span role="rowheader">${title}</span><div class="du-tot" role="cell">${tot}</div><div class="du-cells">${cols.map(c => `<span role="cell">${f(mCol(c))}</span>`).join('')}</div><div class="du-ph">${PHASES.map(p => `<span role="cell">${fp(mPhase(p))}</span>`).join('')}</div></div>`;
    const split = (r, u) => ['k', 'a'].map(k => sort === k ? `<b>${num(r[k] / u)}</b>` : num(r[k] / u)).join(' + ');
    const nGames = r => nf[0].format(games(r));
    el('du-sums').innerHTML = margin('', 'Parties', `<span style="text-align:right">${nGames(mTotal)}</span>`, nGames, nGames)
      + margin('du-all', victims ? 'Toutes mes victimes' : 'Tous mes bourreaux', `<strong>${big(mTotal)}</strong><span class="du-sub">${victims ? split(mTotal, S.per ? games(mTotal) : 1) : ''}</span>`, big, r => r.n ? rate(of(r) / games(r)) : '–');

    // Rows
    info = new Map();
    const bar = (v, c) => v ? `<i style="width:calc(${(100 * v / maxTotal).toFixed(1)}% - 1px);background:var(--${c})"></i>` : '';
    const line = r => {
      const open = r.id === openId, u = unit(r), nm = name(r.id);
      const cells = cols.map(c => {
        const x = cell(r.id + '|' + c), key = r.id + '|' + c, v = of(x);
        if (x.n) info.set(key, [`${c === OTHERS ? hidden.length ? 'Le reste de mes champions' : 'Mes autres champions' : name(c)} contre ${nm}`, x]);
        return `<div role="cell" data-cell="${key}" class="${x.n ? 'du-cell' : 'du-none'} ${x.n && x.n < FEW ? 'du-few' : ''} ${colClass(c)}">${!x.n ? '–' : (v ? disc(x, val(x), maxCell) : '<svg aria-hidden="true"></svg>') + `<span>${S.per ? nf[1].format(val(x)) : num(val(x))}</span>`}</div>`;
      }).join('');
      const ph = PHASES.map(p => phase(r.id + '|' + p));
      ph.forEach((x, i) => x.n && info.set(r.id + '|p' + (i + 1), [`Phase ${i + 1} contre ${nm}`, x]));
      return `<div class="du-row du-line ${open ? 'du-open' : ''}" role="row" data-id="${r.id}">
        <div role="rowheader"><button type="button" class="du-name" data-k="open" data-v="${r.id}" aria-expanded="${open}"><b>${nm}</b><span class="du-sub">${pl(r.n, 'partie')}</span></button></div>
        <div class="du-tot ${r.n < FEW ? 'du-few' : ''}" role="cell"><strong>${num(val(r))}</strong><div><div class="du-bar">${victims ? bar(r.k / u, 'c1') + bar(r.a / u, 'c3') : bar(r.d / u, 'c2')}</div><span class="du-sub">${victims ? split(r, u) : S.per ? `${r.d} en tout` : `${rate(r.d / r.n)} / partie`}</span></div></div>
        <div class="du-cells">${cells}</div>
        <div class="du-ph" role="cell" data-ph="${r.id}" aria-label="Par partie : ${ph.map((x, i) => `phase ${i + 1}, ${x.n ? rate(of(x) / x.n) : 'aucune partie'}`).join(' ; ')}">${ribbon(ph, of, maxPhase, r.id)}${ph.map((x, i) => `<span class="${x.n && x.n < FEW ? 'du-few' : ''} ${phases.size ? phases.has(i + 1) ? 'du-on' : 'du-off' : ''}">${x.n ? rate(of(x) / x.n) : '–'}</span>`).join('')}</div>
      </div>${open ? detail(r, ph) : ''}`;
    };
    const detail = (r, ph) => {
      const parts = [['Éliminations', 'c1', 'k'], ['Aides', 'c3', 'a'], ['Mes morts', 'c2', 'd']];
      const mine = cols.map(c => cell(r.id + '|' + c));
      const show = (x, k) => x.n ? num(x[k] / unit(x)) : '';
      if (narrow) {
        const tr = (title, x, cls = '') => `<tr class="${cls} ${x.n < FEW ? 'du-few2' : ''}"><td>${title}</td><td>${x.n}</td>${parts.map(p => `<td>${show(x, p[2])}</td>`).join('')}</tr>`;
        return `<div class="du-more-in"><table class="du-list2"><thead><tr><th></th><th>Parties</th><th>Élim.</th><th>Aides</th><th>Morts</th></tr></thead><tbody>${cols.map((c, i) => mine[i].n ? tr(colLabel(c), mine[i]) : '').join('')}${ph.map((x, i) => x.n ? tr('Phase ' + (i + 1), x, 'du-phase') : '').join('')}</tbody></table></div>`;
      }
      const row = (title, tot, f, fp, cls = '') => `<div class="du-row ${cls}" role="row"><span role="rowheader">${title}</span><div class="du-tot" role="cell">${tot}</div><div class="du-cells">${mine.map((x, i) => `<span role="cell" class="${x.n < FEW ? 'du-zero' : ''} ${colClass(cols[i])}">${f(x, i)}</span>`).join('')}</div><div class="du-ph">${fp ? ph.map(x => `<span role="cell" class="${x.n < FEW ? 'du-zero' : ''}">${fp(x)}</span>`).join('') : ''}</div></div>`;
      return `<div class="du-more-in">${parts.map(([t, c, k]) => row(`<i style="background:var(--${c})"></i>${t}`, `<span>${show(r, k)}</span>`, x => show(x, k), x => show(x, k))).join('')}`
        + row('Parties', `<span>${r.n}</span>`, x => x.n || '', x => x.n || '') + '</div>';
    };
    el('du-body').innerHTML = rows.length ? rows.map(line).join('') : `<p class="du-empty">${!query ? 'Aucun champion avec ces filtres.' : !found.length ? 'Aucun champion ne porte ce nom.' : `Avec ces filtres, je n’ai jamais croisé ${list(found.slice(0, 3).map(name), 'ni')}.`}</p>`;

    // Key and buttons
    el('du-key').innerHTML = `<span class="du-few"><svg width="16" height="16" viewBox="-8 -8 16 16" aria-hidden="true"><circle class="du-a" r="6"/></svg>Pâle : moins de ${FEW} parties</span>${hidden.length ? `<span>Reste : ${hidden.map(name).join(', ')} et mes autres champions</span>` : ''}${S.per && !query ? `<span>Classement : ${least} parties ou plus</span>` : ''}`;
    const left = all.length - rows.length;
    root.querySelector('[data-k=more]').hidden = left <= 0;
    root.querySelector('[data-k=more]').textContent = `Voir ${Math.min(left, 2 * STEP)} de plus`;
    root.querySelector('[data-k=less]').hidden = rows.length <= STEP;
    el('du-tip').hidden = true;
    if (back) root.querySelectorAll(back).forEach(b => b.offsetParent && b.focus({ preventScroll: true }));
  };

  const toggle = (set, v) => set.delete(v) || set.add(v);
  root.addEventListener('click', e => {
    const b = e.target.closest('button'), row = e.target.closest('.du-line');
    if (!b && !row) return;
    const k = b ? b.dataset.k : 'open', v = b ? b.dataset.v : row.dataset.id;
    if (k === 'open') {
      const isOpen = (b || row.querySelector('.du-name')).getAttribute('aria-expanded') === 'true';
      S.open = isOpen ? -1 : +v;
    } else if (k === 'view') S.view = v;
    else if (k === 'sort') S.sort = v;
    else if (k === 'per') S.per = !!+v;
    else if (k === 'champ') toggle(champs, +v);
    else if (k === 'phase') toggle(phases, +v);
    else if (k === 'more') S.count += 2 * STEP;
    else if (k === 'less') S.count = STEP;
    else if (k === 'reset') { champs.clear(); phases.clear(); S.find = el('du-find').value = ''; S.open = null; }
    const next = root.querySelectorAll('.du-name').length;
    draw();
    if (k === 'more') root.querySelectorAll('.du-name')[next]?.focus({ preventScroll: true });
    if (k === 'reset') el('du-find').focus({ preventScroll: true });
  });
  el('du-find').oninput = e => { S.find = e.target.value; S.open = null; S.count = STEP; draw(); };

  // Mouse tooltip. An open row gives the same numbers on a keyboard or touch screen.
  const tip = el('du-tip');
  root.addEventListener('pointermove', e => {
    if (e.pointerType === 'touch') return;
    const at = e.target.closest('[data-cell]'), ph = !at && e.target.closest('[data-ph]');
    const box = ph && ph.getBoundingClientRect(), key = at ? at.dataset.cell : ph ? `${ph.dataset.ph}|p${Math.min(4, 1 + Math.floor(4 * (e.clientX - box.left) / box.width))}` : '';
    const it = info.get(key);
    tip.hidden = !it;
    if (!it) return;
    const [title, x] = it, per = v => S.per || ph ? ` (${nf[1].format(v / x.n)} par partie)` : '';
    tip.innerHTML = `<b>${title}</b>${pl(x.n, 'partie')}${x.n < FEW ? ', à lire avec prudence' : ''}<br>${S.view === 'v' ? `${pl(x.k, 'élimination')}, ${pl(x.a, 'aide')}${per(x.k + x.a)}` : `Il m’élimine ${x.d}\u00a0fois${per(x.d)}`}`;
    const o = root.getBoundingClientRect(), left = e.clientX - o.left + 14;
    tip.style.left = Math.max(4, left + tip.offsetWidth > o.width - 4 ? left - tip.offsetWidth - 28 : left) + 'px';
    const above = e.clientY - tip.offsetHeight - 12; // below the pointer when it would cover the headers
    tip.style.top = (above < el('du-head').getBoundingClientRect().bottom ? e.clientY + 18 : above) - o.top + 'px';
  });
  document.addEventListener('keydown', e => { if (e.key === 'Escape') tip.hidden = true; });
  root.addEventListener('pointerleave', () => tip.hidden = true);

  const fit = () => {
    const w = root.clientWidth, n = w < 1004, p = w < 592;
    if (n === narrow && p === phone && el('du-body').childElementCount) return;
    narrow = n; phone = p;
    root.classList.toggle('du-narrow', n);
    root.classList.toggle('du-phone', p);
    draw();
  };
  new ResizeObserver(fit).observe(root);
  fit();
}
