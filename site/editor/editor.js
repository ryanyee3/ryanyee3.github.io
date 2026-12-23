import { createModel, blurb } from '/src/layout.js';

const TOKEN = document.querySelector('meta[name=editor-token]').content;
const HEX = { paper: '#ffffff', green: '#2f6b4f', 'green-light': '#387657', 'green-dark': '#24573f', amber: '#ffb938', 'amber-light': '#ffcb66', sky: '#bfdcf5', 'sky-light': '#d6e9fa', grey: '#e9ecef', 'grey-light': '#f6f7f8' };
const PAIR = { green: 'green-light', 'green-light': 'green-dark', 'green-dark': 'green-light', amber: 'amber-light', 'amber-light': 'amber', sky: 'sky-light', 'sky-light': 'sky', grey: 'grey-light', 'grey-light': 'grey', paper: 'grey-light' };
const PLACEHOLDER = /\[[^\]]+\]/, GOOD_LINK = /^(https?:\/\/\S+|mailto:\S+|\/\S*|#\S*)$/;
const IDEAS = ['Make it slower', 'Bring the points in one at a time', 'Make it simpler'];
const FIELDS = { title: 'Title', summary: 'Short text', body: 'Full text', question: 'Question', answers: 'Answers', entries: 'Entries', links: 'Links', hidden: 'Hidden' };
const $ = id => document.getElementById(id);
const esc = v => String(v ?? '').replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]);
const dark = color => String(color).startsWith('green');
const copy = v => structuredClone(v);

const S = { sel: 'root', tab: 'copy', tries: {}, look: {}, msgs: {}, busy: 0, add: null, sheet: false, confirm: false };
let model, saveTimer, saving = Promise.resolve(), saveError = '', savedAt = null;

async function api(method, path, data) {
  const r = await fetch(path, { method, headers: { 'x-editor': TOKEN, 'content-type': 'application/json' }, body: data && JSON.stringify(data) });
  const j = await r.json().catch(() => ({ error: 'The editor stopped responding. Is it still running?' }));
  if (!r.ok) throw Object.assign(new Error(j.error || 'Something went wrong.'), { conflict: r.status === 409 && j.conflict });
  return j;
}
function load(state) {
  Object.assign(S, { version: state.version, content: state.content, anims: state.animations, base: state.baseline, report: state.report, config: state.config, agent: state.agent, previewPort: state.previewPort });
  if (state.job) S.job = state.job;
  if (!S.content.sections[S.sel]) S.sel = 'root';
  model = createModel(S.content);
}
const sec = (id = S.sel) => S.content.sections[id];
const kind = id => id === 'root' ? 'home' : sec(id).children ? 'split' : 'leaf';
const parentOf = id => Object.keys(S.content.sections).find(k => (sec(k).children || []).includes(id));
const usersOf = name => Object.keys(S.content.sections).filter(k => sec(k).animation === name);
const top = () => new Set(['root', ...sec('root').children, ...model.categories]);

/* ---------- changes since the last publish ---------- */
function changes() {
  const out = [], B = S.base.content, C = S.content, text = v => Array.isArray(v) ? v.map(x => typeof x === 'string' ? x : x.lead ? `${x.lead} ${x.text}` : `${x.label} (${x.href})`).join(' · ') : v === true ? 'Yes' : v === false || v === undefined ? '' : String(v);
  // The caption under the tree is the last line of site.opening.
  const cap = c => (c.site.opening || []).at(-1) || '';
  if (cap(C) !== cap(B)) out.push({ id: 'root', where: 'Home page', what: 'Caption under the tree', before: cap(B), after: cap(C), undo: () => { const o = C.site.opening ||= ['']; o[o.length - 1] = cap(B); } });
  for (const k of ['name', 'tagline', 'email', 'links']) if (JSON.stringify(C.site[k]) !== JSON.stringify(B.site[k])) out.push({ id: 'root', where: 'Home page', what: k === 'links' ? 'Links' : k[0].toUpperCase() + k.slice(1), before: text(B.site[k]), after: text(C.site[k]), undo: () => { C.site[k] = copy(B.site[k]); } });
  for (const id in C.sections) {
    const n = C.sections[id], b = B.sections[id];
    if (!b) { if (!n.children) out.push({ id, where: n.title, what: 'New section', after: `Beside “${sec(sibling(id))?.title ?? ''}”`, undo: () => remove(id, true) }); continue; }
    for (const f in FIELDS) if (JSON.stringify(n[f] ?? null) !== JSON.stringify(b[f] ?? null) && !(f === 'hidden' && !n[f] && !b[f])) {
      if (f === 'question' || f === 'answers') { if (!b.children || !n.children) continue; }
      out.push({ id, where: b.title, what: f === 'hidden' ? (n.hidden ? 'Hidden' : 'Shown again') : FIELDS[f], before: f === 'hidden' ? '' : text(b[f]), after: f === 'hidden' ? '' : text(n[f]) || 'Removed', undo: () => { if (b[f] === undefined) delete n[f]; else n[f] = copy(b[f]); } });
    }
  }
  for (const id in B.sections) if (!C.sections[id] && !B.sections[id].children) out.push({ id: null, where: B.sections[id].title, what: 'Removed', after: '' });
  for (const name of new Set([...Object.keys(S.anims), ...Object.keys(S.base.animations)])) {
    if (S.anims[name] === S.base.animations[name]) continue;
    const users = usersOf(name), id = users[0] || Object.keys(B.sections).find(k => B.sections[k].animation === name);
    if (!id || !C.sections[id]) continue;
    out.push({ id, where: users.map(u => sec(u).title).join(', ') || name, what: S.base.animations[name] === undefined ? 'New animation' : 'Animation', after: '', undo: () => revertAnimation(id) });
  }
  return out;
}
const sibling = id => { const p = parentOf(id); return p && sec(p).children.find(k => k !== id); };

/* ---------- problems that block publishing ---------- */
function shown() {
  const out = new Set();
  (function walk(id) { const n = sec(id); if (n.hidden) return; out.add(id); (n.children || []).forEach(walk); })('root');
  return out;
}
function problems() {
  const list = [], on = shown();
  const look = (id, v, where) => { if (typeof v === 'string') { const m = v.match(PLACEHOLDER); if (m) list.push({ id, text: `${m[0]} in ${where}`, hide: kind(id) === 'leaf' && !model.categories.includes(id) }); } else if (v && typeof v === 'object') for (const k in v) look(id, v[k], where); };
  for (const k of ['name', 'tagline', 'email']) look('root', S.content.site[k], 'the home page');
  look('root', (S.content.site.opening || []).at(-1), 'the caption under the tree');
  for (const id of on) look(id, { ...sec(id), color: '', animation: '', children: '' }, `“${sec(id).title}”`);
  for (const id of on) for (const l of sec(id).links || []) if (!GOOD_LINK.test(l.href || '') || !l.label) list.push({ id, text: `A link in “${sec(id).title}” needs a label and a full address` });
  for (const e of S.report.errors) list.push({ id: null, text: e });
  return list;
}

/* ---------- saving ---------- */
function edited({ form = false, outline = true } = {}) {
  model = createModel(S.content);
  if (outline) renderOutline();
  if (form) renderPanel();
  renderFolded(); renderTop();
  clearTimeout(saveTimer); saveTimer = setTimeout(save, 350);
  $('status').textContent = 'Saving…';
}
function save() {
  const content = copy(S.content);
  saving = saving.then(async () => {
    try { const r = await api('PUT', '/api/content', { content, version: S.version }); S.report = r.report; S.version = r.version; saveError = ''; savedAt = new Date(); tell({ type: 'content', content: visibleContent(content), sel: S.sel }); }
    catch (e) {
      saveError = e.message;
      // Someone changed the file outside the editor: load theirs rather than overwrite it.
      if (e.conflict) { load(await api('GET', '/api/state')); saveError = ''; render(); tell({ type: 'content', content: visibleContent(S.content), sel: S.sel }); $('status').textContent = 'The content file changed outside the editor, so the editor reloaded it. Check your last edit.'; $('status').className = 'status bad'; return; }
    }
    renderTop();
  });
  return saving;
}
// The preview shows what visitors will see, so hidden sections are left out there too.
function visibleContent(c) {
  const out = copy(c), X = out.sections, keep = new Set(['root', ...X.root.children, ...X.root.children.flatMap(k => X[k].children || [])]);
  const gone = id => X[id].children ? X[id].children.every(gone) : !!X[id].hidden;
  (function walk(id) {
    const n = X[id]; if (!n?.children) return; n.children.forEach(walk);
    const left = n.children.filter(k => !gone(k)); if (left.length !== 1) return;
    n.children.filter(gone).forEach(function drop(k) { (X[k].children || []).forEach(drop); delete X[k]; });
    merge(X, id, left[0], keep.has(id));
  })('root');
  return out;
}
function merge(X, id, only, keep) {
  const n = X[id], o = X[only];
  if (!keep) { const up = Object.keys(X).find(k => (X[k].children || []).includes(id)); X[up].children = X[up].children.map(k => k === id ? only : k); delete X[id]; return; }
  const own = { title: n.title, color: n.color, summary: n.summary, animation: n.animation, dots: n.dots, share: n.share };
  for (const k of Object.keys(n)) delete n[k];
  Object.assign(n, o, Object.fromEntries(Object.entries(own).filter(([, v]) => v !== undefined)));
  if (!o.children) { delete n.question; delete n.answers; delete n.share; }
  delete X[only];
}

/* ---------- previews ---------- */
const origin = () => `http://localhost:${S.previewPort}`;
function tell(msg) { for (const f of [$('deskFrame'), $('phoneFrame')]) f.contentWindow?.postMessage(msg, origin()); }
function loadFrames() {
  const hash = '#/' + (S.sel === 'root' ? '' : S.sel), v = '?v=' + Date.now();
  $('deskFrame').src = origin() + '/' + v + hash; $('phoneFrame').src = origin() + '/' + v + hash;
}
function sizeFrames() {
  const w = $('desk').parentElement.clientWidth, s = w / 1360, d = $('deskFrame');
  Object.assign(d.style, { width: '1360px', height: '900px', transform: `scale(${s})` }); $('desk').style.height = 900 * s + 'px'; $('desk').style.width = w + 'px';
  const p = $('phoneFrame'), ps = 0.62; Object.assign(p.style, { width: '390px', height: '844px', transform: `scale(${ps})` }); Object.assign($('phone').style, { width: 390 * ps + 'px', height: 844 * ps + 'px' });
  $('folded').style.height = 844 * ps + 'px';
}
addEventListener('resize', sizeFrames);
addEventListener('message', e => { if (e.origin === origin() && e.data?.type === 'preview-ready') e.source.postMessage({ type: 'open', sel: S.sel, instant: true }, origin()); });

/* ---------- rendering ---------- */
function renderTop() {
  const n = changes().length, st = $('status');
  st.className = 'status' + (saveError || S.report.errors.length ? ' bad' : '');
  if (st.className.includes('bad') && st.textContent.startsWith('The content file changed') && !saveError) return void ($('publish').textContent = n ? `Review and publish (${n})` : 'Review and publish');
  const when = savedAt ? ` at ${savedAt.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit' })}` : '';
  st.textContent = saveError ? 'Not saved: ' + saveError : S.report.errors.length ? S.report.errors[0] : n ? `Saved on this computer${when}. ${n} change${n > 1 ? 's' : ''} not live yet.` : S.base.first ? `Saved on this computer${when}. Not published from here yet.` : 'Matches the live site';
  $('publish').textContent = n ? `Review and publish (${n})` : 'Review and publish';
}
function renderOutline() {
  const dirty = new Set(changes().map(c => c.id)), rows = [['root', 0]];
  (function walk(id, d) { for (const k of sec(id).children || []) { rows.push([k, d]); walk(k, d + 1); } })('root', 0);
  $('outline').innerHTML = rows.map(([id, d]) => {
    const n = sec(id), k = kind(id), cat = model.categories.includes(id);
    return `<button type="button" data-act="pick" data-id="${id}" aria-current="${id === S.sel}" class="${k}${cat ? ' cat' : ''}" style="padding-left:${12 + d * 16}px">${id === 'root' ? '' : `<span class="swatch" style="background:${HEX[n.color]}"></span>`}<span class="name">${esc(id === 'root' ? 'Home page' : n.title)}</span>${n.hidden ? '<span class="tag">Hidden</span>' : dirty.has(id) ? '<span class="tag">Edited</span>' : ''}</button>`;
  }).join('');
}
const field = (label, path, value, { area = 0, hint = '', note = '' } = {}) => {
  const ph = PLACEHOLDER.test(value || '') ? ' placeholder' : '';
  return `<label>${label}${hint ? ` <span class="hint">${hint}</span>` : ''}${area ? `<textarea rows="${area}" data-f="${path}" class="${ph}">${esc(value)}</textarea>` : `<input type="text" data-f="${path}" value="${esc(value)}" class="${ph}">`}${note ? `<div class="field-note">${note}</div>` : ''}</label>`;
};
const linkRows = (links, prefix) => (links || []).map((l, j) => `<div class="pair"><label>Link<input type="text" data-f="${prefix}links.${j}.label" value="${esc(l.label)}" aria-label="Link ${j + 1} label"></label><label>Address<input type="text" data-f="${prefix}links.${j}.href" value="${esc(l.href)}" aria-label="Link ${j + 1} address"></label><button type="button" class="link" data-act="drop" data-list="${prefix}links" data-i="${j}" aria-label="Remove link ${j + 1}">Remove</button></div>${!l.href || GOOD_LINK.test(l.href) ? '' : '<div class="field-note">Use a full address, starting with https://</div>'}`).join('');

function renderPanel() {
  const id = S.sel, n = sec(id), k = kind(id), cat = model.categories.includes(id), canAnimate = k === 'leaf' || cat;
  if (!canAnimate) S.tab = 'copy';
  let h = `<h2>${esc(id === 'root' ? 'Home page' : n.title)}</h2><p class="kind">${id === 'root' ? 'Your name, tagline, contact links and the first question' : k === 'split' ? `A question that splits ${cat ? 'this category' : 'the page'} in two` : cat ? 'A whole category' : 'A section'}</p>`;
  if (canAnimate) h += `<div class="tabs" role="group" aria-label="What to edit"><button type="button" class="button" data-act="tab" data-tab="copy" aria-pressed="${S.tab === 'copy'}">Text and links</button><button type="button" class="button" data-act="tab" data-tab="anim" aria-pressed="${S.tab === 'anim'}">Animation</button></div>`;
  if (S.tab === 'anim') { $('panel').innerHTML = h + animPanel(); drawStage(); return; }
  if (id === 'root') {
    const s = S.content.site;
    h += field('Name', 'site.name', s.name) + field('Tagline', 'site.tagline', s.tagline, { area: 3 }) + field('Caption under the tree', 'site.opening.' + ((s.opening ||= ['']).length - 1), s.opening.at(-1), { area: 4, hint: 'appears once the tree has grown' }) + field('Email', 'site.email', s.email || '', { hint: 'optional; leave empty to hide it' });
    h += `<div class="group"><div class="group-head">Links in the footer</div><p class="note">GitHub, Google Scholar, LinkedIn and X addresses show as their icons. The label is what screen readers say.</p>${linkRows(s.links, 'site.')}<button type="button" class="link" data-act="addLink" data-list="site.links">Add a link</button></div>`;
  } else h += field('Title', 'title', n.title) + field('Short text', 'summary', n.summary || '', { area: 2, hint: 'shown while it’s folded' });
  if (n.children) {
    const [a, b] = n.children;
    h += `<div class="group"><div class="group-head">The question</div>${field('Question', 'question', n.question)}<div class="pair"><label>Answer for “${esc(sec(a).title)}”<input type="text" data-f="answers.0" value="${esc(n.answers?.[0])}"></label><label>Answer for “${esc(sec(b).title)}”<input type="text" data-f="answers.1" value="${esc(n.answers?.[1])}"></label></div></div>`;
  } else {
    h += field('Award', 'award', n.award || '', { hint: 'shown with a trophy; leave empty for none' });
    if (n.body !== undefined || !(n.entries || []).length) h += field('Full text', 'body', n.body || '', { area: 5, hint: 'shown when it’s open; Enter starts a new line, a blank line a new paragraph' });
    h += (n.entries || []).map((e, j) => `<div class="group"><div class="group-head">Entry ${j + 1}<button type="button" class="link" data-act="drop" data-list="entries" data-i="${j}" aria-label="Remove entry ${j + 1}">Remove</button></div><input type="text" data-f="entries.${j}.lead" value="${esc(e.lead)}" aria-label="Entry ${j + 1} heading" class="${PLACEHOLDER.test(e.lead) ? 'placeholder' : ''}" style="font-weight:600"><textarea rows="2" data-f="entries.${j}.text" aria-label="Entry ${j + 1} text" class="${PLACEHOLDER.test(e.text) ? 'placeholder' : ''}">${esc(e.text)}</textarea></div>`).join('');
    h += `<button type="button" class="link" data-act="addEntry">Add an entry</button><div class="group"><div class="group-head">Links</div>${linkRows(n.links, '')}<button type="button" class="link" data-act="addLink" data-list="links">Add a link</button></div>`;
    if (!cat) h += `<label class="check"><input type="checkbox" data-act="hide" ${n.hidden ? 'checked' : ''}> Hide this section from the site</label>`;
    h += `<div class="danger-zone">${cat ? '<p class="note">This is a whole category, so it can’t be removed here.</p>' : S.confirm ? `<p>Remove “${esc(n.title)}” and its text?</p><button type="button" class="button" data-act="remove">Yes, remove it</button> <button type="button" class="link" data-act="noRemove">Keep it</button>` : '<button type="button" class="link danger" data-act="askRemove">Remove this section</button>'}</div>`;
  }
  $('panel').innerHTML = h;
}
function renderFolded() {
  const n = sec(), f = $('folded');
  f.style.background = HEX[n.color] || '#fff'; f.style.color = dark(n.color) ? '#fff' : '#17202a';
  f.innerHTML = S.sel === 'root' ? `<p class="t">${esc(S.content.site.name)}</p><p>${esc(S.content.site.tagline)}</p>` : `<p class="t">${esc(n.title)}</p><p>${esc(n.summary || blurb(n))}</p>`;
}
function render() { renderTop(); renderOutline(); renderPanel(); renderFolded(); }

/* ---------- animation panel ---------- */
const modules = {};
const drawingUrl = () => { const look = S.look[S.sel], name = sec().animation; return look ? `/tries/${look}.js` : name ? `/anim/${name}.js?h=${hash(S.anims[name] || '')}` : null; };
const hash = s => { let h = 0; for (const c of s) h = (h * 31 + c.charCodeAt(0)) | 0; return h >>> 0; };
function animPanel() {
  const n = sec(), tries = S.tries[S.sel] || [], look = S.look[S.sel], name = n.animation, shared = name ? usersOf(name).filter(k => k !== S.sel) : [];
  const versions = [...(name ? [['', 'Current']] : []), ...tries.map((t, j) => [t.id, 'Try ' + (j + 1)])];
  const msgs = [...(S.msgs[S.sel] || []), ...(S.busy && S.busySel === S.sel ? [{ who: 'Agent:', text: `Drawing a new version… ${S.busy}s` }] : [])];
  return `<div class="stage" style="background:${HEX[n.color]};color:${dark(n.color) ? '#fff' : '#17202a'}">${versions.length ? '<svg viewBox="-6 -6 532 192" aria-hidden="true"><path class="guide"/><path class="line"/><path class="dots"/></svg>' : '<p class="empty">No animation here yet</p>'}</div>
  ${versions.length ? `<div class="versions" role="group" aria-label="Versions">${versions.map(([v, label]) => `<button type="button" class="button" data-act="look" data-v="${v}" aria-pressed="${(look || '') === v}">${label}</button>`).join('')}<button type="button" class="link" data-act="replay">Play again</button></div>` : ''}
  ${shared.length ? `<p class="note">This drawing is also used by ${shared.map(k => `“${esc(sec(k).title)}”`).join(' and ')}, so a change shows there too.</p>` : ''}
  <div class="msgs" aria-live="polite">${msgs.map(m => `<p class="${m.error ? 'error' : ''}"><strong>${m.who}</strong> ${esc(m.text)}</p>`).join('')}</div>
  ${look ? `<button type="button" class="button solid" data-act="use">Use try ${tries.findIndex(t => t.id === look) + 1}</button>` : ''}
  ${S.agent ? `<label>What should change?<textarea rows="2" id="ask">${esc(S.draftAsk || '')}</textarea></label>
  <div class="ideas"><button type="button" class="button" data-act="ask" ${S.busy ? 'aria-disabled="true"' : ''}>${S.busy ? 'Working…' : 'Ask the agent'}</button>${S.busy ? '' : IDEAS.map(i => `<button type="button" class="link" data-act="idea">${i}</button>`).join('')}</div>
  <p class="note">The agent can only change this drawing. Each try is checked before you see it, and nothing changes on the site until you choose “Use”.</p>` : '<p class="note">To ask for changes, install Claude Code so the <code>claude</code> command works, then restart the editor.</p>'}`;
}
let raf = 0;
async function drawStage() {
  cancelAnimationFrame(raf);
  const url = drawingUrl(), svg = document.querySelector('.stage svg'); if (!url || !svg) return;
  let draw;
  try { draw = (modules[url] ??= await import(url)).default; } catch { return; }
  if (document.querySelector('.stage svg') !== svg) return;
  const [g, l, d] = svg.querySelectorAll('path'), accent = dark(sec().color) ? '#ffb938' : 'currentColor';
  l.style.stroke = accent;
  const paint = p => { try { const r = draw(p, { large: true }) || {}; g.setAttribute('d', r.guide || ''); l.setAttribute('d', r.line || ''); d.setAttribute('d', r.dots || ''); } catch {} };
  if (matchMedia('(prefers-reduced-motion: reduce)').matches) return paint(1);
  const t0 = performance.now(), step = t => { const p = Math.min(1, (t - t0) / 2600); paint(p); if (p < 1) raf = requestAnimationFrame(step); };
  raf = requestAnimationFrame(step);
}
async function ask(text) {
  if (!text.trim() || S.busy) return;
  const id = S.sel, history = (S.msgs[id] || []).filter(m => !m.error).slice(-6);
  (S.msgs[id] ||= []).push({ who: 'You:', text }); S.draftAsk = ''; S.busy = 1; S.busySel = id;
  const tick = setInterval(() => { S.busy++; if (S.sel === id && S.tab === 'anim') { const m = document.querySelector('.msgs'); if (m) m.lastElementChild.lastChild.textContent = ` Drawing a new version… ${S.busy}s`; } }, 1000);
  renderPanel();
  try {
    const r = await api('POST', '/api/agent', { section: id, request: text, from: S.look[id] || null, history });
    (S.tries[id] ||= []).push({ id: r.id }); S.look[id] = r.id; S.msgs[id].push({ who: 'Agent:', text: r.message });
  } catch (e) { S.msgs[id].push({ who: 'Agent:', text: e.message, error: true }); }
  clearInterval(tick); S.busy = 0;
  if (S.sel === id) renderPanel();
}
async function useTry() {
  const id = S.sel;
  try { load(await api('POST', '/api/animation', { section: id, tryId: S.look[id] })); S.look[id] = ''; (S.msgs[id] ||= []).push({ who: 'Agent:', text: 'Done. The site now uses this version.' }); }
  catch (e) { (S.msgs[id] ||= []).push({ who: 'Agent:', text: e.message, error: true }); }
  render(); loadFrames();
}
async function revertAnimation(id) { load(await api('POST', '/api/animation', { section: id, revert: true })); S.look[id] = ''; render(); loadFrames(); }

/* ---------- structure ---------- */
function slug(title) { let b = String(title).toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '').slice(0, 40) || 'section', id = b, i = 2; while (S.content.sections[id]) id = `${b}-${i++}`; return id; }
function remove(id, quiet) {
  const X = S.content.sections, p = parentOf(id); if (!p || model.categories.includes(id)) return;
  const other = X[p].children.find(k => k !== id);
  (function drop(k) { (X[k].children || []).forEach(drop); delete X[k]; })(id);
  merge(X, p, other, top().has(p));
  S.sel = X[other] ? other : p; S.confirm = false;
  if (!quiet) edited({ form: true });
}
function startAdd() {
  const near = kind(S.sel) === 'leaf' && !model.categories.includes(S.sel) ? S.sel : null, cat = near ? model.categoryOf(near) : model.categoryOf(S.sel) || model.categories[0], leaves = model.leavesOf(cat);
  S.add = { cat, near: near || leaves[leaves.length - 1], title: '', summary: '', link: '', q: 'Earlier or newer?', a1: 'Earlier', a2: 'Newer', group: 'More ' + sec(cat).title.toLowerCase(), hint: '' };
  renderAdd(); document.querySelector('.dialog input[data-a=title]')?.focus();
}
function renderAdd() {
  const a = S.add, box = $('dialog');
  if (!a) { box.innerHTML = ''; return; }
  const near = sec(a.near), bg = HEX[near.color], fg = dark(near.color) ? '#fff' : '#17202a', inp = (k, label, extra = '') => `<input type="text" data-a="${k}" value="${esc(a[k])}" ${label ? `aria-label="${label}"` : ''} ${extra}>`;
  box.innerHTML = `<div class="scrim"><div class="dialog" role="dialog" aria-modal="true" aria-labelledby="addTitle"><h2 id="addTitle">Add a section</h2><div class="cols"><div>
  <div class="choices" role="group" aria-label="Which category">${model.categories.map(c => `<button type="button" class="button" data-act="addCat" data-id="${c}" aria-pressed="${c === a.cat}">${esc(sec(c).title)}</button>`).join('')}</div>
  <label>Title${inp('title')}</label><label>Short text<textarea rows="3" data-a="summary">${esc(a.summary)}</textarea></label><label>Link <span class="hint">optional, a full address</span>${inp('link')}</label></div>
  <div><label>Place it beside<select data-a="near">${model.leavesOf(a.cat).map(id => `<option value="${id}" ${id === a.near ? 'selected' : ''}>${esc(sec(id).title)}</option>`).join('')}</select></label>
  <label>What question tells them apart?${inp('q')}</label>
  <div class="fork"><svg viewBox="0 0 390 64" preserveAspectRatio="none" aria-hidden="true"><path d="M195 12L95 64M195 12L295 64" stroke="#a9b3bd" stroke-width="2.5" fill="none"/></svg><span aria-hidden="true">?</span></div>
  <div class="ends"><div>${inp('a1', 'Answer that leads to the existing section')}<p style="background:${bg};color:${fg}">${esc(near.title)}</p></div><div>${inp('a2', 'Answer that leads to the new section')}<p style="background:${bg};color:${fg}" id="newTitle">${esc(a.title || 'Your new section')}</p></div></div>
  <label>Name for the pair <span class="hint">shown while they’re folded</span>${inp('group')}</label></div></div>
  <div class="actions"><span class="hint" role="status">${esc(a.hint)}</span><button type="button" class="button" data-act="addCancel">Cancel</button><button type="button" class="button solid" data-act="addSave">Add to draft</button></div></div></div>`;
}
function saveAdd() {
  const a = S.add, need = [['title', 'a title'], ['q', 'a question'], ['a1', 'both answers'], ['a2', 'both answers'], ['group', 'a name for the pair']].find(([k]) => !a[k].trim());
  if (need) { a.hint = `It still needs ${need[1]}.`; renderAdd(); return; }
  if (a.link && !GOOD_LINK.test(a.link)) { a.hint = 'The link needs a full address, starting with https://'; renderAdd(); return; }
  const X = S.content.sections, id = slug(a.title), g = slug(a.group), up = parentOf(a.near), color = X[a.near].color;
  X[id] = { title: a.title.trim(), color: PAIR[color], summary: a.summary.trim(), links: a.link ? [{ label: 'Link', href: a.link.trim() }] : [] };
  if (!X[id].summary) delete X[id].summary;
  X[g] = { title: a.group.trim(), color, question: a.q.trim(), answers: [a.a1.trim(), a.a2.trim()], children: [a.near, id] };
  X[up].children = X[up].children.map(k => k === a.near ? g : k);
  S.add = null; S.sel = id; S.tab = 'copy'; renderAdd(); edited({ form: true }); tell({ type: 'open', sel: id });
}

/* ---------- publishing ---------- */
function renderSheet() {
  const box = $('dialog'); if (!S.sheet) { box.innerHTML = ''; return; }
  const job = S.job, list = changes(), probs = problems(), running = job?.state === 'running', url = esc(S.config.url);
  let h;
  if (job && job.state !== 'failed' && (running || job.state === 'done' || job.state === 'undone')) {
    const heading = job.undoing ? 'Undoing the publish' : running ? 'Publishing' : job.state === 'undone' ? 'The publish was undone' : job.nothing ? 'The live site already matches' : 'Your changes are live';
    h = `<h2>${heading}</h2><div class="scroll steps" role="status">${job.undoing ? '' : job.steps.map(s => `<div class="checkline"><span class="dot ${s.done ? 'ok' : s.now ? 'now' : ''}"></span><span class="text">${esc(s.text)}</span></div>`).join('')}
    ${job.state === 'done' && !job.nothing ? `<p class="intro" style="margin-top:16px">GitHub usually takes a minute to put the new pages up at <a href="${url}" target="_blank" rel="noopener">${url}</a>.</p>` : ''}${job.state === 'undone' ? `<p class="intro">The previous version is going back up at ${url}. Your edits are still here as a draft.</p>` : ''}${job.error ? `<div class="error-box">${esc(job.error)}</div>` : ''}</div>
    <div class="footer">${job.state === 'done' && job.commit ? '<button type="button" class="button" data-act="unpublish">Undo this publish</button>' : ''}<button type="button" class="button ${running ? '' : 'solid'}" data-act="closeSheet" ${running ? 'aria-disabled="true"' : ''}>Done</button></div>`;
  } else {
    const blocked = probs.length > 0, empty = !list.length && !S.base.first;
    h = `<h2>${list.length ? `${list.length} change${list.length > 1 ? 's' : ''} to publish` : S.base.first ? 'Ready for the first publish' : 'Nothing to publish yet'}</h2><div class="scroll">
    ${S.base.first ? `<p class="intro">This is the first publish from the editor. It replaces the whole current site at ${url} with this one. ${list.length ? 'These are the changes since you started editing:' : ''}</p>` : ''}
    <h3>${probs.length ? 'Fix these first' : 'Checks'}</h3>${probs.length ? probs.map((p, j) => `<div class="checkline"><span class="dot warn"></span><span class="text">${esc(p.text)}</span>${p.id ? `<button type="button" class="link" data-act="fix" data-i="${j}">Fill in</button>` : ''}${p.hide ? `<button type="button" class="link" data-act="hideFix" data-i="${j}">Hide it</button>` : ''}</div>`).join('') : '<div class="checkline"><span class="dot ok"></span><span class="text">No unfinished text, and every link has a full address</span></div>'}
    <h3>Changes</h3>    ${list.map((c, j) => `<div class="change"><div class="head"><span class="where">${esc(c.where)}</span><span class="what">${esc(c.what)}</span>${c.undo ? `<button type="button" class="link" data-act="undo" data-i="${j}" aria-label="Undo ${esc(c.what.toLowerCase())}: ${esc(c.where)}">Undo</button>` : ''}</div>${c.before ? `<p class="before">${esc(c.before)}</p>` : ''}${c.after ? `<p>${esc(c.after)}</p>` : ''}</div>`).join('')}
    ${job?.state === 'failed' ? `<div class="error-box"><strong>The last try didn’t go through.</strong> ${esc(job.error)}</div>` : ''}</div>
    <div class="footer"><button type="button" class="button solid" data-act="go" ${blocked || empty ? 'aria-disabled="true"' : ''}>Publish to ${url.replace(/^https?:\/\//, '')}</button><button type="button" class="button" data-act="closeSheet">Keep editing</button>${list.length ? '<button type="button" class="link danger" data-act="discard">Discard all changes</button>' : ''}</div>`;
  }
  box.innerHTML = `<div class="sheet"><div role="dialog" aria-modal="true" aria-label="Publish">${h}</div></div>`;
}
async function poll() {
  const r = await api('GET', '/api/publish'); S.job = r.job; if (r.baseline) S.base = r.baseline;
  renderSheet(); renderTop(); renderOutline();
  if (S.job?.state === 'running') setTimeout(poll, 600);
}

/* ---------- events ---------- */
function setPath(obj, path, value) { const keys = path.split('.'); const last = keys.pop(); for (const k of keys) obj = obj[k]; obj[last] = value; }
document.addEventListener('input', e => {
  const t = e.target;
  if (t.dataset.f !== undefined) {
    const path = t.dataset.f; setPath(path.startsWith('site.') ? S.content : sec(), path, t.value);
    t.classList.toggle('placeholder', PLACEHOLDER.test(t.value));
    if (/links\.\d+\.href$/.test(path)) { const note = t.closest('.pair').nextElementSibling, ok = !t.value || GOOD_LINK.test(t.value); if (ok && note?.classList.contains('field-note')) note.remove(); else if (!ok && !note?.classList.contains('field-note')) t.closest('.pair').insertAdjacentHTML('afterend', '<div class="field-note">Use a full address, starting with https://</div>'); }
    if (path === 'title') $('panel').querySelector('h2').textContent = t.value;
    edited();
  } else if (t.dataset.a) {
    S.add[t.dataset.a] = t.value; S.add.hint = '';
    if (t.dataset.a === 'near') renderAdd(); else if (t.dataset.a === 'title') $('newTitle').textContent = t.value || 'Your new section';
  } else if (t.id === 'ask') S.draftAsk = t.value;
});
document.addEventListener('change', e => { if (e.target.dataset.act === 'hide') { if (e.target.checked) sec().hidden = true; else delete sec().hidden; edited(); } });
document.addEventListener('keydown', e => {
  if (e.key === 'Escape' && (S.add || (S.sheet && S.job?.state !== 'running'))) { S.add = null; S.sheet = false; $('dialog').innerHTML = ''; }
  if (e.key === 'Enter' && (e.metaKey || e.ctrlKey) && e.target.id === 'ask') ask(e.target.value);
});
$('add').onclick = startAdd;
// Save now: edits already save as you type; this saves any pending edit at once and says so. Nothing goes live.
async function saveNow() { clearTimeout(saveTimer); $('status').textContent = 'Saving…'; await save(); }
$('save').onclick = saveNow;
document.addEventListener('keydown', e => { if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 's') { e.preventDefault(); saveNow(); } });
$('publish').onclick = async () => { S.sheet = true; if (S.job && S.job.state !== 'running') { await api('POST', '/api/publish/clear'); S.job = null; } renderSheet(); };
document.addEventListener('click', async e => {
  const b = e.target.closest('[data-act]'); if (!b || b.type === 'checkbox' || b.getAttribute('aria-disabled') === 'true') return;
  const act = b.dataset.act, i = Number(b.dataset.i);
  if (act === 'pick') { S.sel = b.dataset.id; S.confirm = false; render(); tell({ type: 'open', sel: S.sel }); $('panel').scrollTop = 0; }
  if (act === 'tab') { S.tab = b.dataset.tab; renderPanel(); }
  if (act === 'addEntry') { (sec().entries ||= []).push({ lead: '', text: '' }); edited({ form: true }); $('panel').querySelectorAll('[data-f$=".lead"]')[sec().entries.length - 1]?.focus(); }
  if (act === 'addLink') { const owner = b.dataset.list.startsWith('site.') ? S.content.site : sec(); (owner.links ||= []).push({ label: '', href: '' }); edited({ form: true }); [...$('panel').querySelectorAll(`[data-f$="links.${owner.links.length - 1}.label"]`)].pop()?.focus(); }
  if (act === 'drop') { const owner = b.dataset.list.startsWith('site.') ? S.content.site : sec(), key = b.dataset.list.replace('site.', ''); owner[key].splice(i, 1); if (!owner[key].length && key === 'entries') delete owner[key]; edited({ form: true }); }
  if (act === 'askRemove') { S.confirm = true; renderPanel(); }
  if (act === 'noRemove') { S.confirm = false; renderPanel(); }
  if (act === 'remove') { remove(S.sel); tell({ type: 'open', sel: S.sel }); }
  if (act === 'look') { S.look[S.sel] = b.dataset.v; renderPanel(); }
  if (act === 'replay') drawStage();
  if (act === 'use') useTry();
  if (act === 'ask') ask($('ask').value);
  if (act === 'idea') ask(b.textContent);
  if (act === 'addCat') { const l = model.leavesOf(b.dataset.id); Object.assign(S.add, { cat: b.dataset.id, near: l[l.length - 1], group: 'More ' + sec(b.dataset.id).title.toLowerCase() }); renderAdd(); }
  if (act === 'addCancel') { S.add = null; renderAdd(); }
  if (act === 'addSave') saveAdd();
  if (act === 'closeSheet') { S.sheet = false; renderSheet(); }
  if (act === 'undo') { const c = changes()[i]; await c.undo(); if (S.content.sections[S.sel] === undefined) S.sel = 'root'; edited({ form: true }); renderSheet(); }
  if (act === 'discard') {
    if (!b.dataset.sure) { b.dataset.sure = 1; b.textContent = 'Click again to discard every change'; return; }
    S.content = copy(S.base.content); for (const c of changes()) if (c.what.includes('nimation')) await revertAnimation(c.id);
    S.sel = 'root'; edited({ form: true }); renderSheet();
  }
  if (act === 'fix' || act === 'hideFix') {
    const p = problems()[i]; S.sheet = false; renderSheet(); S.sel = p.id; S.tab = 'copy';
    if (act === 'hideFix') { sec().hidden = true; edited({ form: true }); } else render();
    tell({ type: 'open', sel: S.sel });
    const target = [...$('panel').querySelectorAll('input, textarea')].find(x => PLACEHOLDER.test(x.value)); target?.focus();
  }
  if (act === 'go') { clearTimeout(saveTimer); await save(); await api('POST', '/api/publish'); poll(); }
  if (act === 'unpublish') { await api('POST', '/api/publish/undo'); poll(); }
});

load(await api('GET', '/api/state'));
render(); sizeFrames(); loadFrames();
if (S.job?.state === 'running') { S.sheet = true; poll(); }
window.editor = { S, changes, problems, get model() { return model; } };
