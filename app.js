import { createModel, blurb, NAV_WIDTH } from './layout.js';
import { createBartDemo } from './bart-demo.js';
import { iconFor, iconSVG } from './icons.js';

const SVG = 'http://www.w3.org/2000/svg';
const ICON = { tree: 'M10 3H14V7H10ZM3 17H7V21H3ZM17 17H21V21H17ZM12 7V12M5 17V12H19V17', menu: 'M4 5H5M4 12H5M4 19H5M10 5H20M10 12H20M10 19H20' };
const MOVE = 700, SLANT = 0.08, MAX_SLANT = 40, DRAW = 2600, CLEAR = 96, EMPTY = { guide: '', line: '', dots: '' };
const DARK = ['green', 'green-light', 'green-dark'];

function h(tag, props = {}, ...children) {
  const e = document.createElement(tag);
  for (const [k, v] of Object.entries(props)) {
    if (k.startsWith('on')) e.addEventListener(k.slice(2), v);
    else if (k === 'class') e.className = v;
    else if (v !== undefined && v !== false) e.setAttribute(k, v === true ? '' : v);
  }
  e.append(...children.flat().filter(c => c !== null && c !== undefined && c !== false));
  return e;
}
// Text as typed: a blank line starts a new paragraph, a single line break stays a line break.
const lines = t => t.split('\n').flatMap((l, i) => i ? [h('br'), l] : [l]);
const paras = (t, cls) => t.split(/\n\s*\n/).map(p => p.trim()).filter(Boolean).map(p => h('p', { class: cls }, lines(p)));
// A small trophy drawn in the text color, for an award line.
const trophy = () => { const e = document.createElementNS(SVG, 'svg'), p = document.createElementNS(SVG, 'path'); e.setAttribute('viewBox', '0 0 24 24'); e.setAttribute('aria-hidden', 'true'); e.setAttribute('class', 'trophy'); p.setAttribute('d', 'M7 4h10v5a5 5 0 0 1-10 0ZM12 14v5M8 20h8M17 6h3v1a4 4 0 0 1-4 4M7 6H4v1a4 4 0 0 0 4 4'); e.append(p); return e; };
function svg(attrs, ...paths) {
  const e = document.createElementNS(SVG, 'svg');
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  for (const c of paths) { const p = document.createElementNS(SVG, 'path'); p.setAttribute('class', c); e.append(p); }
  return e;
}
const href = u => /^(https?:|mailto:|\/|#)/.test(u) ? u : '#';
const anchors = links => (links || []).map(l => h('a', { href: href(l.href) }, l.label));
// Profile links show as icons when their site is known; the label stays as the name screen readers announce.
const profile = l => { const i = iconFor(l.href); if (!i) return h('a', { href: href(l.href) }, l.label); const a = h('a', { href: href(l.href), class: 'icon', 'aria-label': l.label, title: l.label }); a.innerHTML = iconSVG(i); return a; };

/** Mount the site into `root`. Returns controls used by routing, tests and the editor preview. */
export function createSite(root, content, drawings, options = {}) {
  const { site } = content, model = createModel(content), S = model.sections;
  const { ids, anc, number, kids, depth, categories, leavesOf, opening } = model, FULL = opening.length;
  const reduce = matchMedia('(prefers-reduced-motion: reduce)');
  const dark = id => DARK.includes(S[id].color);
  const draw = (name, p, large) => { try { return { ...EMPTY, ...drawings[name]?.(p, { large }) }; } catch (e) { console.error(`Animation "${name}" failed`, e); return EMPTY; } };

  let state = { sel: 'root', cap: FULL, view: 'tree' }, hover = null, k = 1, raf = 0, timers = [];
  // With a mouse, regions and tree nodes answer on press, not release: things may still be sliding,
  // and a click whose press and release land on different elements is dropped by the browser.
  let pressed = null;
  const press = id => e => { if (e.button === 0 && e.pointerType === 'mouse') { pressed = { id, at: e.timeStamp }; pick(id); } };
  let L = null, prev = null, from = null, demo = null;
  const progress = Object.fromEntries(ids.map(i => [i, 1])); let runs = {}, drawRaf = 0;
  // The opening: `dp` is the clock (ms) while the tree and the page grow together, `sp` the button's flight (0 to 1).
  // `landing` is open, closing, fading or gone.
  let dp = null, sp = null, seeded = false, stageRaf = 0, flyRaf = 0, seed = null, landing = 'gone';

  /* ---------- static shell ---------- */
  const icon = d => { const e = svg({ viewBox: '0 0 24 24', 'aria-hidden': 'true' }, ''); e.firstChild.setAttribute('d', d); return e; };
  const cuts = svg({ class: 'cuts', 'aria-hidden': 'true' }, 'cut');
  const edges = svg({ class: 'branches', 'aria-hidden': 'true' }, 'edge', 'grow', 'trail'), ball = h('span', { class: 'ball', 'aria-hidden': 'true' });
  const nav = h('nav', { class: 'nav', 'aria-label': 'Site' }, edges);
  const note = h('div', { class: 'note', 'aria-live': 'polite' });
  const map = h('main', { class: 'map' });
  // Tree | List, in the map's bottom-right corner.
  const asTree = h('button', { type: 'button', onclick: e => show('tree', e) }, icon(ICON.tree), h('span', {}, 'Tree'));
  const asList = h('button', { type: 'button', onclick: e => show('menu', e) }, icon(ICON.menu), h('span', {}, 'List'));
  const switcher = h('div', { class: 'switch', role: 'group', 'aria-label': 'Show this site as' }, asTree, asList);
  const growLines = h('div', { class: 'grow-lines', 'aria-hidden': 'true' });
  const home = h('button', { type: 'button', class: 'home', title: 'Back to the start', onclick: e => leave(e) }, site.name);
  const footer = () => h('div', { class: 'row' }, (site.links || []).map(profile));
  // The landing: a white page with the name, the tagline and one button. It shrinks onto the side panel as the tree grows.
  const explore = h('button', { type: 'button', class: 'explore', onclick: e => enter(e) }, icon(ICON.tree), h('span', {}, 'Explore my work'));
  const land = h('div', { class: 'land gone' }, h('div', { class: 'land-top' }, h('h1', {}, site.name), h('p', { class: 'land-tag' }, site.tagline), h('div', { class: 'land-x' }, explore)), h('div', { class: 'land-x land-links' }, footer()));
  // The button's flight: it becomes node 1, and a ball breaks off it that opens into question 1.
  const seedLabel = h('span', {}, 'Explore my work'), seedNum = h('span', {}, String(number.root ?? ''));
  const seedBtn = h('div', { class: 'seed-btn', 'aria-hidden': 'true', hidden: true }, seedLabel, seedNum);
  const seedQ = h('div', { class: 'chip seed-q', 'aria-hidden': 'true', hidden: true }, h('b', {}, String(number.root ?? '')), h('span', {}, S.root.question || ''));
  const sidePanel = h('div', { class: 'side' },
    h('header', { class: 'intro' }, h('h1', {}, home), h('p', { class: 'tagline' }, site.tagline), nav, note),
    h('footer', { class: 'contact' }, site.email && h('a', { class: 'email', href: 'mailto:' + site.email }, site.email), footer(), site.makingOf && h('a', { class: 'colophon', href: site.makingOf }, 'How I made this site')));
  const shell = h('div', { class: 'shell' }, sidePanel, map, land, seedBtn, seedQ);
  root.replaceChildren(shell);
  // A desktop window shorter than the 900px design shows the whole page scaled down to fit, as the design was drawn,
  // rather than cutting off its bottom. Down to 72%; below that the page scrolls.
  // Phones, and any window too small for the tree, get the stacked layout (the same query as in styles.css).
  // Anything bigger gets the tree, shrunk to fit when the window is under 1180 x 900.
  const stacked = matchMedia('(max-width: 819px), (max-height: 559px)');
  let zoom = 1;
  const height = () => Math.max(900, window.innerHeight / zoom); // in layout pixels, so a shrunk page still fills the window
  function fit() {
    zoom = stacked.matches ? 1 : Math.min(innerWidth < 1180 ? innerWidth / 1180 : 1, innerHeight < 900 ? Math.max(0.72, innerHeight / 900) : 1);
    const on = zoom < 1;
    Object.assign(shell.style, { transform: on ? `scale(${zoom})` : '', transformOrigin: on ? '0 0' : '', width: on ? innerWidth / zoom + 'px' : '' });
    Object.assign(root.style, { height: on ? height() * zoom + 'px' : '', overflow: on ? 'hidden' : '' });
  }
  fit();

  const tiles = {}, nodes = {}, chips = {};
  for (const id of ids) {
    const over = { onmouseenter: () => setHover(id), onmouseleave: () => setHover(null, id) };
    const mark = h('span', { class: 'mark' }), label = h('span', { class: 'label' }, S[id].title);
    const b = h('button', { type: 'button', class: 'node', id: 'node-' + id, onpointerdown: press(id), onclick: e => { pick(id, e); reveal(id); }, ...over }, mark, label);
    nodes[id] = { el: b, mark, label }; nav.append(b);
    const inner = h('div', { class: 'inner' }), art = svg({ class: 'ambient', viewBox: '-6 -6 532 192', 'aria-hidden': 'true' }, 'guide', 'dots', 'line'), feature = h('div', { class: 'feature' });
    const body = h('div', { class: 'body' }, inner, art, feature), t = h('section', { 'data-id': id, class: 'tile c-' + S[id].color + (dark(id) ? ' dark' : ''), ...over }, body);
    tiles[id] = { el: t, body, inner, art, feature, key: '' }; map.append(t);
  }
  nav.append(ball);
  map.append(cuts);
  for (const id of ids) if (kids(id)) { chips[id] = h('div', { class: 'chip', 'aria-hidden': 'true' }, h('b', {}, number[id]), h('span', {}, S[id].question)); map.append(chips[id]); }
  map.append(growLines, switcher);

  /* ---------- state ---------- */
  const ease = t => t < 0.5 ? 4 * t ** 3 : 1 - (2 - 2 * t) ** 3 / 2;
  const mix = (a, b, e) => a + (b - a) * e;
  function current() {
    if (!from || k === 1) return L;
    const e = ease(k), out = { box: {}, node: {}, tilt: mix(from.tilt, L.tilt, e), menu: mix(from.menu, L.menu, e), navHeight: mix(from.navHeight, L.navHeight, e), scale: mix(from.scale, L.scale, e) };
    for (const id of ids) { out.box[id] = L.box[id].map((v, j) => mix(from.box[id][j], v, e)); out.node[id] = L.node[id].map((v, j) => mix(from.node[id][j], v, e)); }
    return out;
  }
  function go(next, instant) {
    cancelAnimationFrame(raf);
    const now = L && current();
    prev = L; state = { ...state, ...next }; L = model.layout(state, height()); from = now; hover = null;
    k = instant || reduce.matches || !now ? 1 : 0;
    paint();
    if (k === 1) return;
    const t0 = performance.now();
    raf = requestAnimationFrame(function step(t) { k = Math.min(1, Math.max(0, (t - t0) / MOVE)); paint(); if (k < 1) raf = requestAnimationFrame(step); });
  }
  function settle() {
    timers.forEach(clearTimeout); timers = []; cancelAnimationFrame(drawRaf); drawRaf = 0; runs = {}; for (const i in progress) progress[i] = 1;
    cancelAnimationFrame(stageRaf); cancelAnimationFrame(flyRaf); stageRaf = flyRaf = 0; dp = sp = null; seeded = false; seedBtn.hidden = seedQ.hidden = true;
  }
  function changed() { options.onChange?.({ sel: state.sel, view: state.view }); }
  // In the stacked layout the tree sits above the regions, so a tree node takes you down to what it opened:
  // its own region, or else the first region inside it.
  // Regions above it can still be folding up, so it aims again once the move has finished.
  function reveal(id, again) {
    if (!stacked.matches || state.sel !== id) return;
    const shown = [...map.querySelectorAll('.tile:not(.off)')], el = shown.find(t => t.dataset.id === id) || shown.find(t => anc[t.dataset.id]?.includes(id));
    if (!el || (again && Math.abs(el.getBoundingClientRect().top - 12) < 2)) return;
    el.scrollIntoView({ behavior: reduce.matches ? 'auto' : 'smooth', block: 'start' });
    if (!again) setTimeout(() => reveal(id, true), MOVE + 80);
  }
  function pick(id, e) {
    if (e && pressed && pressed.id === id && e.timeStamp - pressed.at < 1500) { pressed = null; return; } // already answered on press
    settle(); go({ sel: id, cap: FULL }); changed();
    if (e && e.detail === 0) nodes[id].el.focus(); // Keyboard: the clicked region is gone, so follow it to the tree.
  }
  function show(view, e) { settle(); go({ view, cap: FULL }); changed(); if (e && e.detail === 0) nodes[L.page].el.focus(); }
  function open({ sel = 'root', view = 'tree' }, instant) { settle(); setLanding('gone'); go({ sel: S[sel] ? sel : 'root', view: view === 'menu' ? 'menu' : 'tree', cap: FULL }, instant); }
  function setHover(id, leaving) {
    if (leaving ? hover !== leaving : hover === id) return;
    hover = id; if (busy()) return; // Remembered, but nothing reacts to the pointer until the page has finished drawing.
    if (id && k === 1 && !drawRaf && tiles[id].ambient) play([id]); paint();
  }
  /* ---------- the opening ---------- */
  // Timings are in ms at normal speed; SLOW stretches them. Node 1 comes first, then its two answers with their
  // questions, then the regions. Each branch grows out of its node while the matching line crosses the page.
  const SLOW = 2.4, top = S.root.children || [], cl = v => Math.min(1, Math.max(0, v));
  const sideOf = c => top.findIndex(t => t === c || anc[c].includes(t));
  // HOLD: how long the two halves show their names (Research, Experience) before they split again.
  // QPAUSE: how long the names hold before each turns into its question pill. QFADE: the name-to-pill crossfade.
  // QREST: the pill sits in place before it moves. QMOVE: the pill's trip to its line. The halves' lines start as the pills land.
  // NAMEAT: the names pop up while line 1 is still drawing (700 to 1200).
  // Phones (the stacked layout) hide the names and pills, so there the leaves follow nodes 2 and 3 without waiting for them.
  const NAMEAT = 900, QPAUSE = 300, QFADE = 170, QREST = 250, QMOVE = 400, MORPH = QFADE + QREST + QMOVE, T0 = {}, branchAt = {}, lineAt = {}, fillAt = {}, askAt = {};
  let LAST = 0, END = 0;
  function schedule() {
    const HOLD = stacked.matches ? -200 : QPAUSE + MORPH - 250; // -200: the leaf branches start right after nodes 2 and 3 pop (1150)
    for (const o of [T0, branchAt, lineAt, fillAt, askAt]) for (const k in o) delete o[k];
    T0.root = 0; lineAt.root = [700, 500];
    for (const c of top) { T0[c] = 1150; askAt[c] = 1150 + QPAUSE; branchAt[c] = [700, 500]; if (kids(c)) lineAt[c] = [1400 + HOLD + 150 * sideOf(c), 450]; }
    for (const c of categories) { const j = Math.max(0, sideOf(c)); fillAt[c] = 1800 + HOLD + 150 * j; if (!(c in T0)) { T0[c] = fillAt[c]; branchAt[c] = [1400 + HOLD + 150 * j, 450]; } }
    LAST = Math.max(1150, ...Object.values(fillAt)); END = LAST * SLOW + 1700;
  }
  const busy = () => dp !== null || sp !== null || landing !== 'gone';
  // Everything the frame at clock `dp` needs. Back-out easing makes the nodes and questions pop.
  function stage() {
    if (dp === null) return null;
    const t = dp / SLOW, at = (a, d) => ease(cl((t - a) / d)), rt = (a, d) => ease(cl((dp - a) / d));
    const bud = (a, d) => { const v = cl((t - a) / d); return v === 0 ? 0 : 1 + 2.70158 * (v - 1) ** 3 + 1.70158 * (v - 1) ** 2; };
    const done = dp > LAST * SLOW + 700;
    return { t, at, rt, bud, done, rootE: seeded ? 1 : 1 - (1 - cl(t / 650)) ** 3, growO: done ? 1 - cl((dp - LAST * SLOW - 700) / 600) : 1,
      ballE: ease(cl((dp - (LAST + 320) * SLOW) / 600)), capO: rt(LAST * SLOW + 900, 700) };
  }
  // Start the clock at `off`: 0 grows node 1 from nothing; later starts take over from the button's flight.
  function grow(off = 0) {
    const resting = hover; settle(); go({ sel: 'root', view: 'tree', cap: FULL }, true); hover = resting; // the layout is the same, so keep where the pointer is
    if (reduce.matches) { paint(); return; }
    seeded = off > 0; schedule();
    for (const c of categories) progress[c] = 0;
    const t0 = performance.now() - off; dp = off; paint();
    stageRaf = requestAnimationFrame(function step(t) { dp = t - t0; if (dp >= END) { dp = null; stageRaf = 0; paint(); return; } paint(); stageRaf = requestAnimationFrame(step); });
    timers.push(setTimeout(() => play(categories), LAST * SLOW + 600 - off));
  }
  // A blank white page with nothing drawn yet, behind the landing.
  function blank() { settle(); go({ sel: 'root', view: 'tree', cap: FULL }, true); if (!reduce.matches) { for (const c of categories) progress[c] = 0; dp = 0; } paint(); }
  // Safari will not animate a width while the font size is also animating, so the tagline's two are driven here, every frame.
  const tag = land.querySelector('.land-tag'); let tagRaf = 0;
  function morphTag(open) {
    cancelAnimationFrame(tagRaf); tag.style.fontSize = tag.style.maxWidth = '';
    if (stacked.matches || reduce.matches) return;
    const f0 = open ? 19 : 34, w0 = open ? 336 : 860, f1 = open ? 34 : 19, w1 = open ? 860 : 336, t0 = performance.now();
    const step = now => { const e = ease(Math.min(1, (now - t0) / 800)); tag.style.fontSize = mix(f0, f1, e) + 'px'; tag.style.maxWidth = mix(w0, w1, e) + 'px'; tagRaf = e < 1 ? requestAnimationFrame(step) : (tag.style.fontSize = tag.style.maxWidth = '', 0); };
    step(t0);
  }
  function setLanding(next) {
    const opening = next === 'open' && landing !== 'open' && landing !== 'gone', closing = landing === 'open' && next !== 'open';
    if (opening || closing) morphTag(opening);
    landing = next; land.className = 'land ' + next;
    for (const e of [sidePanel, map]) next === 'gone' ? e.removeAttribute('inert') : e.setAttribute('inert', '');
  }
  // Show the landing at once, as on a first visit.
  function welcome() { setLanding('open'); blank(); }
  // Explore my work: the landing shrinks onto the side panel and fades while the button flies into node 1.
  // Focus follows only for the keyboard (detail 0), so a mouse click never leaves an outline on node 1.
  function enter(e) {
    const keys = !!e && e.detail === 0;
    if (reduce.matches) { setLanding('gone'); open({ sel: 'root' }, true); if (keys) nodes.root.el.focus({ preventScroll: true }); return; }
    const b = explore.getBoundingClientRect(); // before anything on the landing moves
    schedule(); blank(); setLanding('closing');
    timers.push(setTimeout(() => setLanding('closing fading'), 850), setTimeout(() => { setLanding('gone'); if (keys) nodes.root.el.focus({ preventScroll: true }); else if (land.contains(document.activeElement)) document.activeElement.blur(); }, 1250));
    const box = shell.getBoundingClientRect(), r = nodes.root.mark.getBoundingClientRect(), q = chips.root?.getBoundingClientRect();
    if (!b.width || !r.width) { timers.push(setTimeout(() => grow(), 1150)); return; }
    const z = zoom; // measured on screen, placed inside the (possibly scaled) page
    seed = { fx: (b.left + b.width / 2 - box.left) / z, fy: (b.top + b.height / 2 - box.top) / z, fw: b.width / z, fh: b.height / z, tx: (r.left + r.width / 2 - box.left) / z, ty: (r.top + r.height / 2 - box.top) / z,
      q: q && q.width ? { x: (q.left + q.width / 2 - box.left) / z, y: (q.top + q.height / 2 - box.top) / z, w: q.width / z, h: q.height / z } : null };
    const t0 = performance.now(); sp = 0; paintSeed(); // the copy covers the button in the same frame it disappears
    flyRaf = requestAnimationFrame(function fly(t) {
      sp = Math.min(1, (t - t0) / 1300); paintSeed();
      if (sp < 1) { flyRaf = requestAnimationFrame(fly); return; }
      grow(700 * SLOW); // the landing's own timers (850 and 1250 ms) have run by now
    });
  }
  // Back to the start: the landing fades in over the side panel and opens out.
  function leave(e) {
    const keys = !!e && e.detail === 0;
    settle();
    if (reduce.matches) { welcome(); if (keys) explore.focus({ preventScroll: true }); options.onChange?.({ sel: 'root', view: 'tree' }); return; }
    setLanding('closing fading');
    requestAnimationFrame(() => requestAnimationFrame(() => setLanding('closing')));
    timers.push(setTimeout(() => { setLanding('open'); blank(); if (keys) explore.focus({ preventScroll: true }); }, 400));
    options.onChange?.({ sel: 'root', view: 'tree' });
  }
  function paintSeed() {
    const e = ease(sp), q = ease(cl(sp * 1.7)), sd = seed, f = v => v.toFixed(1) + 'px';
    const w = sd.fw + (30 - sd.fw) * q, hh = sd.fh + (30 - sd.fh) * q;
    seedBtn.hidden = false;
    Object.assign(seedBtn.style, { left: f(sd.fx + (sd.tx - sd.fx) * e - w / 2), top: f(sd.fy + (sd.ty - sd.fy) * e - hh / 2), width: f(w), height: f(hh), borderRadius: f(4 + (Math.min(w, hh) / 2 - 4) * q) });
    seedLabel.style.opacity = 1 - cl(sp * 3.5); seedNum.style.opacity = cl((sp - 0.3) * 3);
    if (!sd.q) return;
    const m = ease(cl((sp - 0.3) / 0.7)), on = cl((m - 0.82) / 0.18);
    seedQ.hidden = false;
    Object.assign(seedQ.style, { left: f(sd.fx + (sd.q.x - sd.fx) * e), top: f(sd.fy + (sd.q.y - sd.fy) * e), width: f(14 + (sd.q.w - 14) * m), height: f(14 + (sd.q.h - 14) * m), padding: `0 ${f(14 * m)} 0 ${f(6 * m)}`, opacity: cl((sp - 0.08) * 6) });
    for (const c of seedQ.children) c.style.opacity = on;
  }
  function play(list) {
    if (reduce.matches) return;
    const t0 = performance.now();
    list.forEach((id, j) => { if (!(id in runs)) { runs[id] = t0 + j * 250; progress[id] = 0; } });
    if (!drawRaf) drawRaf = requestAnimationFrame(function step(t) {
      for (const id in runs) { progress[id] = Math.min(1, Math.max(0, (t - runs[id]) / DRAW)); if (progress[id] === 1) delete runs[id]; }
      drawRaf = Object.keys(runs).length ? requestAnimationFrame(step) : 0; paint();
    });
  }

  /* ---------- painting ---------- */
  const mapWidth = () => map.clientWidth || 960;
  function tierOf(id, l) {
    if (!l) return '';
    if (!l.shown[id]) return 'off';
    if (l.view === 'menu') return 'page';
    if (id === l.sel && !kids(id)) return 'open';
    if (model.categoryOf(l.sel) && anc[id].includes(l.sel)) return l.box[id][2] / 100 * mapWidth() < 240 || l.box[id][3] < 270 ? 'closed' : 'mid';
    return 'closed';
  }
  const isSide = (id, l) => l.box[id][2] >= 30 && l.box[id][3] < 260;
  const isLarge = (id, l) => l.box[id][2] >= 45 && l.box[id][3] > 600;
  const entryButton = (id, cls) => h('button', { type: 'button', class: cls, onclick: e => pick(id, e) }, S[id].title);
  function setPaths(el, d) { for (const c of ['guide', 'line', 'dots']) el.querySelector('.' + c).setAttribute('d', d[c]); }
  // A drawing that is the same at every p (a still picture) still plays: the site draws it in, guide, then line, then dots.
  const still = {}, isStill = name => still[name] ??= JSON.stringify(draw(name, 0, false)) === JSON.stringify(draw(name, 1, false));
  function drawIn(el, name, p, large) {
    const on = isStill(name) && p < 1;
    setPaths(el, draw(name, on ? 1 : p, large));
    const part = (a, b) => ease(cl((p - a) / (b - a)));
    for (const [c, a, b] of [['guide', 0, 0.45], ['line', 0.2, 0.85], ['dots', 0.7, 1]]) {
      const e = el.querySelector('.' + c), k = on ? part(a, b) : 1;
      if (c === 'dots') { e.style.opacity = on ? k.toFixed(3) : ''; continue; }
      e.setAttribute('pathLength', '1'); e.style.strokeDasharray = on ? '1 1' : ''; e.style.strokeDashoffset = on ? (1 - k).toFixed(4) : '';
    }
  }

  function fill(id, tier, large, side) {
    const s = S[id], t = tiles[id], full = tier === 'open' || tier === 'page', mid = tier === 'mid', small = L.box[id][2] < 30 || L.box[id][3] < 210;
    const size = tier === 'page' ? 'page' : tier === 'open' ? 'open' : mid ? 'mid' : large ? 'large' : small ? 'small' : 'basic';
    const key = [tier, size, side].join(); if (t.key === key) return; t.key = key; t.fullArt = null;
    const title = full ? s.title : h('button', { type: 'button', class: 'hit', onpointerdown: press(id), onclick: e => pick(id, e) }, s.title);
    const text = (full && s.body) || s.summary, parts = [h('h2', {}, title)];
    if (text && (full || mid || !small)) parts.push(...paras(text, 'text'));
    if (full || (mid && !s.summary)) for (const e of s.entries || []) parts.push(h('p', { class: 'entry' }, h('strong', {}, e.lead), ' ', lines(e.text || '')));
    if (full && s.animation && !kids(id)) { const a = svg({ class: 'art', viewBox: '0 0 520 180', 'aria-hidden': 'true' }, 'guide', 'line', 'dots'); setPaths(a, draw(s.animation, 1, true)); t.fullArt = a; parts.push(a); }
    if (full && s.demo === 'bart') { demo ??= createBartDemo(() => reduce.matches); parts.push(demo.el); }
    const row = full || mid ? anchors(s.links) : [];
    if (row.length) parts.push(h('div', { class: 'links' }, row));
    if (s.award && (full || mid)) parts.push(h('p', { class: 'award' }, trophy(), h('span', {}, s.award)));
    if (tier === 'page' && kids(id)) for (const c of leavesOf(id)) parts.push(h('div', { class: 'item' }, h('h3', {}, entryButton(c, 'link')), h('p', {}, blurb(S[c]))));
    t.inner.replaceChildren(...parts);
    t.inner.className = 'inner ' + size + (side && tier === 'closed' ? ' beside' : '');
    t.feature.replaceChildren(...(large && tier === 'closed' && kids(id) ? leavesOf(id).slice(0, 5).map(c => entryButton(c, '')) : []));
  }

  /* Oblique splits: each split line turns about its middle, and every region becomes the polygon left between the lines. */
  schedule();
  const side = (p, a, b) => (b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]);
  function cut(poly, a, b, sign) {
    const out = [];
    poly.forEach((p, i) => {
      const q = poly[(i + 1) % poly.length], sp = side(p, a, b) * sign, sq = side(q, a, b) * sign;
      if (sp >= 0) out.push(p);
      if ((sp >= 0) !== (sq >= 0)) { const t = sp / (sp - sq); out.push([p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t]); }
    });
    return out;
  }
  function chord(poly, a, b) {
    const pts = [];
    poly.forEach((p, i) => { const q = poly[(i + 1) % poly.length], sp = side(p, a, b), sq = side(q, a, b); if (sp === 0) pts.push(p); else if ((sp > 0) !== (sq > 0) && sq !== 0) { const t = sp / (sp - sq); pts.push([p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t]); } });
    return pts.length >= 2 ? [pts[0], pts[pts.length - 1]] : null;
  }
  function slanted(P, W, H) {
    const px = id => { const [x, y, w, h] = P.box[id]; return [x / 100 * W, y, w / 100 * W, h]; };
    const poly = { root: [[0, 0], [W, 0], [W, H], [0, H]] }, lines = {};
    (function walk(id) {
      if (!kids(id) || !poly[id]) return;
      // Thin regions tilt less (under 130 px not at all, so a title still fits), and parallel lines tilt together, so no region pinches to a point.
      const [a, b] = kids(id), r = px(id), A = px(a), B = px(b), across = depth(id) % 2 === 1, len = across ? r[3] : r[2];
      const grown = Math.max(0, Math.min(1, (Math.min(across ? A[2] : A[3], across ? B[2] : B[3]) - 130) / 140)), s = P.tilt * grown * Math.min(MAX_SLANT, SLANT * len) * (across ? 1 : -1);
      const p0 = across ? [B[0] + s, r[1]] : [r[0], B[1] - s], p1 = across ? [B[0] - s, r[1] + r[3]] : [r[0] + r[2], B[1] + s];
      const sign = Math.sign(side([A[0] + A[2] / 2, A[1] + A[3] / 2], p0, p1)) || 1;
      poly[a] = cut(poly[id], p0, p1, sign); poly[b] = cut(poly[id], p0, p1, -sign);
      // pos(u): where the line sits at distance u along it.
      const from = across ? r[1] : r[0], at = across ? B[0] : B[1];
      lines[id] = { seg: chord(poly[id], p0, p1), across, at, pos: u => at + (across ? s : -s) * (1 - 2 * (u - from) / (len || 1)) };
      walk(a); walk(b);
    })('root');
    return { poly, lines, px };
  }

  const pointer = () => hover;
  function paint() {
    const hover = busy() ? null : pointer(), P = current(), m = P.menu, menu = state.view === 'menu', late = Math.max(0, 2 * k - 1), { sel, cap } = state, H = L.height, goal = menu ? L.page : sel, hot = hover || goal, G = stage();
    map.style.height = H + 'px';
    const W = mapWidth(), O = P.tilt > 0.001 && !stacked.matches ? slanted(P, W, H) : null;
    map.classList.toggle('oblique', !!O);
    map.className = 'map ' + (menu && k < 1 && prev?.view === 'menu' ? 'c-' + S[prev.page].color : '') + (G ? ' drawing' : '');

    for (const id of ids) {
      const t = tiles[id], own = tierOf(id, L), was = tierOf(id, prev), leaving = own === 'off' && menu && k < 1 && was !== 'off' && was !== '' && !L.split[id];
      const on = own !== 'off' || leaving, st = t.el.style;
      t.el.classList.toggle('off', own === 'off'); st.visibility = on ? 'visible' : 'hidden';
      if (!on) { t.ambient = false; t.seen = ''; if (t.key) { t.key = ''; t.inner.replaceChildren(); t.feature.replaceChildren(); } continue; }
      const [x, y, w, hh] = P.box[id], top = y > 1 ? 3 : 0, bottom = y + hh < H - 1 ? 3 : 0;
      if (O && O.poly[id]?.length > 2) {
        // The region is its polygon; its words stay in the box inside the slanted edges.
        const pts = O.poly[id], xs = pts.map(p => p[0]), ys = pts.map(p => p[1]), bx = Math.min(...xs), by = Math.min(...ys), r = O.px(id), inset = [0, 0, 0, 0];
        // How far each neighbouring line reaches into this region, over the stretch the region actually spans.
        for (const a of anc[id].slice(0, -1)) {
          const l = O.lines[a]; if (!l) continue;
          const [u0, u1] = l.across ? [r[1], r[1] + r[3]] : [r[0], r[0] + r[2]], lo = Math.min(l.pos(u0), l.pos(u1)), hi = Math.max(l.pos(u0), l.pos(u1)), near = l.across ? [r[0], r[0] + r[2]] : [r[1], r[1] + r[3]];
          if (Math.abs(l.at - near[0]) < 2) inset[l.across ? 3 : 0] = Math.max(inset[l.across ? 3 : 0], hi - l.at + 2);
          if (Math.abs(l.at - near[1]) < 2) inset[l.across ? 1 : 2] = Math.max(inset[l.across ? 1 : 2], l.at - lo + 2);
        }
        Object.assign(st, { left: bx + 'px', top: by + 'px', width: Math.max(...xs) - bx + 'px', height: Math.max(...ys) - by + 'px', clipPath: `polygon(${pts.map(p => `${(p[0] - bx).toFixed(1)}px ${(p[1] - by).toFixed(1)}px`).join(',')})` });
        Object.assign(t.body.style, { left: r[0] - bx + inset[3] + 'px', top: r[1] - by + inset[0] + 'px', width: Math.max(0, r[2] - inset[1] - inset[3]) + 'px', height: Math.max(0, r[3] - inset[0] - inset[2]) + 'px' });
      } else {
        st.left = `calc(${x}% + 3px)`; st.top = y + top + 'px'; st.width = `calc(${w}% - 3px)`; st.height = Math.max(0, hh - top - bottom) + 'px'; st.clipPath = '';
        Object.assign(t.body.style, { left: '', top: '', width: '', height: '' });
      }
      t.el.classList.toggle('hot', hover === id && id !== sel && id !== 'root' && own !== 'page');
      // A region in the bottom-right corner keeps clear of the Tree | List switch.
      const corner = !stacked.matches && x + w > 99.5 && y + hh > H - 2; t.el.classList.toggle('corner', corner);
      const fillE = G && fillAt[id] != null ? G.rt(fillAt[id] * SLOW, 350) : 1, showE = G ? (fillAt[id] != null ? G.rt(fillAt[id] * SLOW + 200, 400) : 0) : 1;
      st.background = G ? `color-mix(in srgb, var(--${S[id].color}) ${(fillE * 100).toFixed(1)}%, #fff)` : '';
      if (leaving) { t.seen = ''; t.inner.style.opacity = Math.max(0, 1 - 3 * k); t.art.style.display = 'none'; t.feature.style.display = 'none'; continue; }
      const large = isLarge(id, L) && own === 'closed', side = isSide(id, L), swapped = prev && was !== own;
      fill(id, own, large, side);
      // An open region (or its full page) plays its drawing when it opens.
      if (t.fullArt) { if (t.fullSeen !== own && (G || k === 1)) { t.fullSeen = own; if (!G) play([id]); } drawIn(t.fullArt, S[id].animation, progress[id] ?? 1, true); } else t.fullSeen = '';
      t.body.classList.toggle('scrolls', k === 1 && (own === 'open' || own === 'page'));
      t.inner.style.opacity = (swapped ? late : 1) * showE;
      // Any folded region with a drawing shows it; it plays when the region first appears (the opening plays the top ones).
      t.ambient = cap === FULL && (own === 'closed' || own === 'mid') && !!S[id].animation;
      const look = own + (anc[id].includes(L.sel) ? L.sel : ''); // opening any section a region sits in replays its drawing
      if (!t.ambient) t.seen = ''; else if (t.seen !== look && (G || k === 1)) { t.seen = look; if (!G && !(id in runs)) play([id]); }
      t.art.style.display = t.ambient ? '' : 'none';
      const moved = prev && k < 1 && (swapped || prev.cap < FULL || isSide(id, prev) !== side || isLarge(id, prev) !== isLarge(id, L));
      t.feature.style.display = large && cap === FULL && t.feature.childElementCount ? '' : 'none';
      t.feature.style.opacity = t.art.style.opacity = (moved ? late : 1) * showE;
      if (t.ambient) {
        const a = t.art.style, list = large ? 60 + 48 * t.feature.childElementCount : 0;
        a.left = side ? '54%' : '28px'; a.width = side ? '40%' : 'calc(100% - 56px)'; a.top = (side ? 40 : large ? 160 : 130) + 'px';
        // Below the words: a longer title or summary pushes the drawing down, and a region too short for it shows none.
        // Links go under the drawing: measure the words above them, and move them down past it.
        const links = side ? null : t.inner.querySelector(':scope > .links, :scope > .award'); if (links) links.style.marginTop = '';
        const last = (links && links.previousElementSibling) || t.inner.lastElementChild, box = t.body;
        const under = links ? (t.inner.lastElementChild.getBoundingClientRect().bottom - links.getBoundingClientRect().top) / zoom + 22 : 0;
        const below = side ? t.inner.querySelector('h2') : last, words = !below || !box ? 0 : Math.max(0, (below.getBoundingClientRect().bottom - box.getBoundingClientRect().top) / zoom + (side ? 12 : 20) - parseFloat(a.top));
        a.top = parseFloat(a.top) + words + 'px';
        const ah = Math.max(0, (O ? t.body.offsetHeight : hh) - (side ? 84 : large ? 168 + list : 178) - words - (corner ? CLEAR - (side ? 44 : 0) : 0));
        a.height = Math.max(0, ah - under) + 'px';
        if (ah - under < 56) t.art.style.display = 'none';
        else if (links) links.style.marginTop = parseFloat(a.top) + ah - under + 16 - (last.getBoundingClientRect().bottom - box.getBoundingClientRect().top) / zoom + 'px';
        t.art.classList.toggle('large', large); drawIn(t.art, S[id].animation, progress[id] ?? 1, large);
      }
    }
    if (demo) { const live = [...ids].some(id => S[id].demo && tiles[id].inner.contains(demo.el)); live ? demo.start() : demo.stop(); }

    for (const id of ids) {
      const { el, mark, label } = nodes[id], [x, y, o] = P.node[id], s = L.split[id] && !menu, cat = categories.includes(id), cur = menu && id === L.page, on = L.node[id][2] > 0 || (o > 0.02 && k < 1);
      el.style.visibility = on ? 'visible' : 'hidden'; if (!on) continue;
      // A node still growing out of its parent (or fading away) lets clicks through to the node it covers.
      el.style.pointerEvents = o < 0.6 ? 'none' : '';
      const pop = !G || T0[id] == null ? 1 : id === 'root' ? G.rootE : G.bud(T0[id], 320);
      Object.assign(el.style, { left: x + 'px', top: y + 'px', opacity: o * (!G || T0[id] == null ? 1 : id === 'root' ? pop : Math.min(1, pop * 3)), width: mix(44, 352 - x, m) + 'px' });
      mark.className = 'mark' + (s ? ' split' : ' c-' + S[id].color + (dark(id) ? ' dark' : '')) + (hot === id ? ' hot' : '') + (hover === id ? ' over' : '');
      mark.style.transform = `scale(${mix(P.scale, cat ? 0.7 : 0.5, m) * (id === 'root' && G && !seeded ? 0.35 + 0.65 * pop : pop)})`; mark.textContent = s ? number[id] : kids(id) && !menu ? '+' : '';
      label.className = 'label' + (cat ? ' cat' : '') + (cur ? ' cur' : ''); label.style.opacity = Math.max(0, 2 * m - 1); label.style.display = m > 0.02 ? '' : 'none';
      el.setAttribute('aria-label', s ? `${number[id]}. ${S[id].question}` : S[id].title); el.title = menu ? '' : s ? S[id].question : S[id].title;
      cur || (!menu && id === sel) ? el.setAttribute('aria-current', 'page') : el.removeAttribute('aria-current');
    }
    // Branches are straight in the tree and bend into an outline in the menu.
    const at = i => `M${P.node[i][0]} ${P.node[i][1]}`, branch = (a, b) => { const [ax, ay] = P.node[a], [bx, by] = P.node[b], mx = (ax + bx) / 2, my = (ay + by) / 2; return `L${mix(mx, ax, m)} ${mix(my, by, m)}L${bx} ${by}`; };
    let lines = '';
    for (const id of ids) for (const c of kids(id) || []) if (L.node[c][2] || L.split[c] || (menu && kids(c) && (!model.categoryOf(c) || categories.includes(c) || model.categoryOf(c) === model.categoryOf(L.page)))) lines += at(id) + branch(id, c);
    const path = anc[hot].filter(i => menu ? model.categoryOf(i) : L.shown[i] || L.split[i]);
    edges.querySelector('.edge').setAttribute('d', G && !G.done ? '' : lines);
    let grown = '';
    if (G) for (const c in branchAt) { const g = G.at(...branchAt[c]), p = model.parents[c]; if (!g || !P.node[c] || !P.node[p]) continue; const [ax, ay] = P.node[p], [bx, by] = P.node[c]; grown += `M${ax} ${ay}L${mix(ax, bx, g)} ${mix(ay, by, g)}`; }
    edges.querySelector('.grow').setAttribute('d', grown); edges.querySelector('.grow').style.opacity = G ? G.growO : 0;
    edges.querySelector('.trail').setAttribute('d', path.length ? at(path[0]) + path.slice(1).map((c, j) => branch(path[j], c)).join('') : '');
    edges.querySelector('.trail').style.strokeWidth = menu ? 4 : 6;
    // The ball drops from the root to the chosen node, like an observation finding its leaf.
    const stops = anc[sel].map(i => P.node[i]), u = k * (stops.length - 1), a = Math.min(Math.floor(u), stops.length - 1), b = Math.min(a + 1, stops.length - 1);
    ball.style.left = mix(stops[a][0], stops[b][0], u - a) + 'px'; ball.style.top = mix(stops[a][1], stops[b][1], u - a) - 22 + 'px';
    // In the opening the ball drops in only once the tree is drawn.
    ball.style.opacity = G ? G.ballE : 1 - m; ball.style.transform = G ? `translateY(${(-36 * (1 - G.ballE)).toFixed(1)}px)` : '';
    nav.style.height = P.navHeight + 'px';

    for (const id in chips) {
      const c = chips[id], st = c.style, on = L.split[id] && !menu; st.visibility = on ? 'visible' : 'hidden'; if (!on) continue;
      const [x, y, w, hh] = P.box[id], d = depth(id), second = P.box[kids(id)[1]], across = d % 2 === 1, first = S.root.children[0] === id;
      st.left = (across ? second[0] : x + w / 2) + '%'; st.top = (across ? (first ? 18 : !stacked.matches && y + hh > H - 2 && second[0] > 60 ? y + hh - 100 : d === 1 ? y + hh - 18 : (anc[sel].includes(id) ? P.box[sel][1] + P.box[sel][3] + (O ? 18 : 0) : y + hh) - 36) : second[1]) + 'px'; // a question near the switch moves up its line
      const seg = O?.lines[id]?.seg;
      if (seg) {
        const [[x0, y0], [x1, y1]] = seg, cy = parseFloat(st.top), cx = across ? 0 : (x + w / 2) / 100 * W;
        if (across) st.left = (Math.abs(y1 - y0) < 1 ? x0 : x0 + (x1 - x0) * (cy - y0) / (y1 - y0)) + 'px';
        else st.top = (Math.abs(x1 - x0) < 1 ? y0 : y0 + (y1 - y0) * (cx - x0) / (x1 - x0)) + 'px';
      }
      st.opacity = prev && k < 1 && (!prev.split[id] || prev.view === 'menu') ? late : 1; c.classList.toggle('over', hover === id); st.transform = '';
      if (G && id === 'root') st.opacity = seeded ? 1 : G.at(420, 280);
      else if (G && askAt[id] != null) {
        // The half's name becomes this pill: it grows out of the middle of the half and travels to its line.
        // First it crossfades with the name in place, then it travels.
        const dt = G.t - askAt[id], raw = cl(dt / MORPH), e = ease(cl((dt - QFADE - QREST) / QMOVE)), hx = parseFloat(st.left), hy = parseFloat(st.top);
        st.left = mix(x + w / 2, hx, e) + '%'; st.top = mix(y + hh / 2, hy, e) + 'px';
        st.opacity = cl((dt - QFADE * 0.3) / (QFADE * 0.7)); st.transform = `translate(-50%, -50%) scale(${mix(1.25, 1, ease(cl(dt / (QFADE + QREST)))).toFixed(3)})`;
      }
      else if (G && T0[id] != null) { const b = G.bud(T0[id], 320); st.opacity = Math.min(1, b * 3); st.transform = `translate(-50%, -50%) scale(${b.toFixed(3)})`; }
    }
    cuts.firstChild.setAttribute('d', O ? ids.map(i => O.lines[i]?.seg && L.split[i] ? `M${O.lines[i].seg[0].join(' ')}L${O.lines[i].seg[1].join(' ')}` : '').join('') : '');
    paintLines(G, P, H);
    asTree.setAttribute('aria-pressed', String(!menu)); asList.setAttribute('aria-pressed', String(menu));
    switcher.style.opacity = G ? G.capO : 1; switcher.style.visibility = G && G.capO === 0 ? 'hidden' : '';
    paintNote(menu); note.style.opacity = (1 - m) * (G ? G.capO : 1);
  }
  const lineEls = {}, halfEls = {};
  function paintLines(G, P, H) {
    // The two halves carry their names after the first split, and let go of them as their own split grows.
    for (const c of top) {
      const e = halfEls[c] ??= growLines.appendChild(h('div', { class: 'half-label', 'aria-hidden': 'true' }, S[c].title));
      // It shrinks and fades as its question pill grows out of it.
      const b = G && kids(c) ? G.bud(NAMEAT, 320) : 0, go = b ? cl((G.t - askAt[c]) / (QFADE * 0.65)) : 0, o = b ? Math.min(1, b * 3) * (1 - go) : 0;
      e.style.display = o > 0.001 ? '' : 'none'; if (!(o > 0.001)) continue;
      const [x, y, w, hh] = P.box[c];
      Object.assign(e.style, { left: x + w / 2 + '%', top: y + hh / 2 + 'px', opacity: o.toFixed(3), transform: `translate(-50%, calc(-50% + ${(8 * (1 - Math.min(1, b))).toFixed(1)}px)) scale(${(1 - 0.3 * go).toFixed(3)})` });
    }
    for (const id in lineAt) {
      const e = lineEls[id] ??= growLines.appendChild(h('div')), g = G && L.split[id] && chips[id] ? G.at(...lineAt[id]) : 0;
      e.style.display = g ? '' : 'none'; if (!g) continue;
      const [x, y, w, hh] = P.box[id], second = P.box[kids(id)[1]], c = chips[id].style;
      if (depth(id) % 2 === 1) { const cy = parseFloat(c.top); Object.assign(e.style, { left: second[0] + '%', width: '3px', top: cy - (cy - y) * g + 'px', height: (hh * g) + 'px' }); }
      else { const cx = parseFloat(c.left); Object.assign(e.style, { left: cx - (cx - x) * g + '%', width: w * g + '%', top: second[1] - 3 + 'px', height: '6px' }); }
    }
  }
  let noteKey = '';
  function paintNote(menu) {
    const { sel } = state, key = menu ? 'menu' : sel; if (key === noteKey) return; noteKey = key;
    if (menu) { note.replaceChildren(); return; }
    if (sel === 'root') {
      note.replaceChildren(h('p', { class: 'caption' }, (site.opening || []).at(-1) || '')); return;
    }
    const steps = anc[sel].slice(0, -1).map((id, j) => h('p', { class: 'step' }, h('b', {}, number[id]), h('span', {}, S[id].question), h('strong', {}, S[id].answers[kids(id).indexOf(anc[sel][j + 1])])));
    const up = model.parents[sel]; note.replaceChildren(...steps, h('button', { type: 'button', class: 'button', onclick: e => pick(model.categoryOf(up) ? up : 'root', e) }, 'Prune this branch'));
  }

  const onResize = () => { fit(); go({}, true); }, onReduce = () => { if (reduce.matches) { const was = landing; settle(); if (was !== 'gone') setLanding(was === 'open' ? 'open' : 'gone'); go({ cap: FULL }, true); } };
  addEventListener('resize', onResize); reduce.addEventListener('change', onReduce);
  go({}, true);
  return { open, pick, show, grow, play, welcome, enter, leave, model, get state() { return { ...state, settled: k === 1 && dp === null && sp === null, drawing: !!drawRaf, opening: dp !== null || sp !== null, landing, page: L.page, split: ids.filter(i => L.split[i]) }; }, get demo() { return demo; },
    destroy() { settle(); Object.assign(root.style, { height: '', overflow: '' }); cancelAnimationFrame(raf); demo?.stop(); removeEventListener('resize', onResize); reduce.removeEventListener('change', onReduce); root.replaceChildren(); } };
}
