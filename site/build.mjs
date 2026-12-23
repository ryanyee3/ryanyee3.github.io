// Builds dist/ from content/, animations/, src/ and static/. No dependencies.
import { readFile, writeFile, readdir, mkdir, rm, cp } from 'node:fs/promises';
import { createModel, blurb } from './src/layout.js';
import { iconFor, iconSVG } from './src/icons.js';

const here = new URL('./', import.meta.url), read = p => readFile(new URL(p, here), 'utf8');
const esc = s => String(s).replace(/[&<>"]/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[c]);
const COLORS = ['paper', 'green', 'green-light', 'green-dark', 'amber', 'amber-light', 'sky', 'sky-light', 'grey', 'grey-light'];

// Pages of the old site, and where their visitors should land now.
const REDIRECTS = {
  'about': '', 'research': 'methods', 'teaching': 'education', 'archives': 'methods',
  '2024/11/12/ridgeBART': 'smooth-curves', '2024/11/13/obliqueBART': 'diagonal-cuts', '2024/09/07/nfl-ep': 'expected-points', '2023/09/20/plate-discipline': 'swing-or-take',
};

/**
 * The content people can see: hidden sections are taken out and the tree closes up around them.
 * A category or top-level split keeps its own title when one side disappears.
 */
export function visible(content) {
  const c = structuredClone(content), S = c.sections, top = new Set(['root', ...(S.root?.children || []), ...(S.root?.children || []).flatMap(k => S[k]?.children || [])]);
  const gone = id => !S[id] || (S[id].children ? S[id].children.every(gone) : !!S[id].hidden);
  (function walk(id) {
    const s = S[id]; if (!s?.children) return;
    s.children.forEach(walk);
    const left = s.children.filter(k => !gone(k));
    if (left.length !== 1 || s.children.length !== 2) return;
    s.children.filter(gone).forEach(k => drop(k));
    merge(S, id, left[0], top.has(id));
  })('root');
  function drop(id) { (S[id]?.children || []).forEach(drop); delete S[id]; }
  return c;
}

/** Replaces split `id` with its one remaining child, keeping the split's name when `keep` is set. */
export function merge(S, id, only, keep) {
  const s = S[id], o = S[only];
  if (!keep) {
    const up = Object.keys(S).find(k => (S[k].children || []).includes(id));
    S[up].children = S[up].children.map(k => k === id ? only : k); delete S[id]; return only;
  }
  const own = { title: s.title, color: s.color, summary: s.summary, animation: s.animation, dots: s.dots, share: s.share };
  for (const k of Object.keys(s)) delete s[k];
  Object.assign(s, o, Object.fromEntries(Object.entries(own).filter(([, v]) => v !== undefined)));
  if (!o.children) { delete s.question; delete s.answers; delete s.share; }
  delete S[only]; return id;
}

/** Returns { errors, warnings }. Errors would break the site; warnings are unfinished copy. */
export function validate(content, animations) {
  const errors = [], warnings = [], S = content.sections || {}, seen = new Set();
  if (!S.root) return { errors: ['There is no "root" section.'], warnings };
  (function walk(id, from) {
    const s = S[id];
    if (!s) { errors.push(`"${from}" points to "${id}", which does not exist.`); return; }
    if (seen.has(id)) { errors.push(`"${id}" is used in two places.`); return; }
    seen.add(id);
    if (!/^[a-z0-9-]+$/.test(id)) errors.push(`"${id}": names can use lowercase letters, numbers and dashes.`);
    if (!s.title) errors.push(`"${id}" needs a title.`);
    if (!COLORS.includes(s.color)) errors.push(`"${id}" has an unknown color, "${s.color}".`);
    if (s.animation && !animations.includes(s.animation)) errors.push(`"${id}" uses an animation that does not exist, "${s.animation}".`);
    for (const l of s.links || []) if (!l.label || !/^(https?:\/\/|mailto:|\/|#)/.test(l.href || '')) errors.push(`"${id}" has a link that needs a label and a full address.`);
    if (s.children) {
      if (s.children.length !== 2) errors.push(`"${id}" must split in two, not ${s.children.length}.`);
      if (!s.question || s.answers?.length !== 2) errors.push(`"${id}" splits, so it needs a question and two answers.`);
      s.children.forEach(c => walk(c, id));
    } else if (!s.summary && !s.entries?.length) warnings.push(`"${id}" has no text yet.`);
  })('root');
  for (const id in S) if (!seen.has(id)) errors.push(`"${id}" is not connected to the tree.`);
  (function scan(v, path) {
    if (typeof v === 'string') { const m = v.match(/\[[^\]]+\]/); if (m) warnings.push(`Placeholder ${m[0]} in ${path}.`); }
    else if (v && typeof v === 'object') for (const k in v) scan(v[k], path ? `${path} › ${k}` : k);
  })(content, '');
  return { errors, warnings };
}

// A small Markdown reader for content/making-of.md: headings, paragraphs, lists, links, bold, italics and images.
// A run of image lines becomes a gallery; an image's title becomes its caption.
export function markdown(md) {
  const inline = s => esc(s).replace(/\*\*(.+?)\*\*/g, '<strong>$1</strong>').replace(/\*(.+?)\*/g, '<em>$1</em>').replace(/\[([^\]]+)\]\(([^)\s]+)\)/g, (_, t, u) => `<a href="${/^(https?:|mailto:|\/|#)/.test(u) ? u : '#'}">${t}</a>`);
  const image = l => { const m = l.match(/^!\[([^\]]*)\]\((\S+?)(?:\s+"([^"]*)")?\)$/); return m && `<figure><img src="${esc(m[2])}" alt="${esc(m[1])}" loading="lazy">${m[3] ? `<figcaption>${inline(m[3])}</figcaption>` : ''}</figure>`; };
  let title = '', n = 0;
  const html = md.replace(/\r/g, '').split(/\n{2,}/).map(block => {
    const lines = block.trim().split('\n'); if (!lines[0]) return '';
    if (lines.every(image)) return `<div class="gallery g${Math.min(lines.length, 3)}">${lines.map(image).join('')}</div>`;
    if (/^# /.test(lines[0])) { title = lines[0].slice(2); return `<h1>${inline(title)}</h1>`; }
    if (/^## /.test(lines[0])) return `<h2><b>${++n}</b>${inline(lines[0].slice(3))}</h2>`;
    if (lines.every(l => /^- /.test(l))) return `<ul>${lines.map(l => `<li>${inline(l.slice(2))}</li>`).join('')}</ul>`;
    return `<p>${inline(lines.join(' '))}</p>`;
  }).join('\n');
  return { title, html };
}

// The whole site as plain HTML, for search engines and browsers without JavaScript.
function plain({ site, sections }) {
  const m = createModel({ sections }), links = l => (l || []).map(x => `<a href="${esc(x.href)}">${esc(x.label)}</a>`).join(' · ');
  const br = t => esc(t || '').replace(/\n/g, '<br>'), paras = t => (t || '').split(/\n\s*\n/).map(p => p.trim()).filter(Boolean).map(p => `<p>${br(p)}</p>`).join('');
  const page = id => { const s = sections[id]; return `<h3>${esc(s.title)}</h3>${paras(s.body || s.summary)}${(s.entries || []).map(e => `<p><strong>${esc(e.lead)}</strong> ${br(e.text)}</p>`).join('')}<p>${links(s.links)}</p>${s.award ? `<p>🏆 ${esc(s.award)}</p>` : ''}`; };
  return `<div class="plain"><h1>${esc(site.name)}</h1><p>${esc(site.tagline)}</p><p>${site.email ? `<a href="mailto:${esc(site.email)}">${esc(site.email)}</a> · ` : ''}${links(site.links)}${site.makingOf ? ` · <a href="${site.makingOf}">How I made this site</a>` : ''}</p>${m.categories.map(c => `<h2>${esc(sections[c].title)}</h2><p>${esc(blurb(sections[c]))}</p>${m.leavesOf(c).map(page).join('')}`).join('')}</div>`;
}
const head = (title, site, extra = '') => `<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${esc(title)}</title>
${extra}<link rel="icon" href="/favicon.svg" type="image/svg+xml"><link rel="icon" href="/favicon.ico" sizes="32x32"><link rel="apple-touch-icon" href="/apple-touch-icon.png">
<link rel="preconnect" href="https://fonts.googleapis.com"><link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Archivo:wdth,wght@100..110,400..750&display=swap">
<link rel="stylesheet" href="/styles.css">
</head>`;

export async function build({ strict = false, out = new URL('dist/', here), content: draft, preview = false } = {}) {
  const content = visible(draft || JSON.parse(await read('content/site.json'))), { site } = content;
  const making = await read('content/making-of.md').catch(() => null);
  if (making) site.makingOf = '/making-of/';
  const names = (await readdir(new URL('animations/', here))).filter(f => f.endsWith('.js')).map(f => f.slice(0, -3)).sort();
  const report = validate(content, names);
  if (report.errors.length || (strict && report.warnings.length)) return { ok: false, ...report };

  await rm(out, { recursive: true, force: true }); await mkdir(out, { recursive: true });
  await cp(new URL('static/', here), out, { recursive: true });
  await cp(new URL('animations/', here), new URL('animations/', out), { recursive: true, filter: f => !f.endsWith('.md') });
  if (preview) await cp(new URL('src/preview-bridge.js', here), new URL('preview-bridge.js', out));
  for (const f of ['app.js', 'layout.js', 'icons.js', 'bart-demo.js', 'main.js', 'styles.css']) await cp(new URL('src/' + f, here), new URL(f, out));
  await writeFile(new URL('drawings.js', out), names.map((n, i) => `import d${i} from './animations/${n}.js';`).join('\n') + `\nexport const drawings = { ${names.map((n, i) => `'${n}': d${i}`).join(', ')} };\n`);

  const meta = `<meta name="description" content="${esc(site.tagline)}">
<meta property="og:title" content="${esc(site.name)}"><meta property="og:description" content="${esc(site.tagline)}"><meta property="og:type" content="website"><meta property="og:url" content="${esc(site.url)}"><meta property="og:image" content="${esc(site.url.replace(/\/$/, ''))}/og-image.png"><meta property="og:image:width" content="1200"><meta property="og:image:height" content="630"><meta name="twitter:card" content="summary_large_image">
<link rel="canonical" href="${esc(site.url)}/">
`;
  await writeFile(new URL('index.html', out), `${head(site.name, site, meta)}
<body>
<div id="app"></div>
<noscript>${plain(content)}</noscript>
<script type="application/json" id="content">${JSON.stringify(content).replace(/</g, '\\u003c')}</script>
<script type="module" src="/main.js"></script>
${preview ? '<script type="module" src="/preview-bridge.js"></script>\n' : ''}</body>
</html>
`);
  if (making) {
    const { title, html } = markdown(making), links = [...(site.email ? [`<a href="mailto:${esc(site.email)}">${esc(site.email)}</a>`] : []), ...(site.links || []).map(l => { const i = iconFor(l.href); return i ? `<a class="icon" href="${esc(l.href)}" aria-label="${esc(l.label)}" title="${esc(l.label)}">${iconSVG(i)}</a>` : `<a href="${esc(l.href)}">${esc(l.label)}</a>`; })].join('');
    await mkdir(new URL('making-of/', out), { recursive: true });
    await writeFile(new URL('making-of/index.html', out), `${head(title + ' · ' + site.name, site, `<meta name="description" content="${esc(title)}">\n`)}
<body class="article-page">
<header class="article-top"><a href="/">${esc(site.name)}</a></header>
<main class="article">${html}</main>
<footer class="contact article-foot">${links}</footer>
</body>
</html>
`);
  }
  await writeFile(new URL('404.html', out), `${head('Page not found · ' + site.name, site)}
<body><div class="plain"><h1>No leaf here</h1><p>That page doesn’t exist, or it has moved.</p><p><a href="/">Go to the home page</a></p></div></body></html>
`);
  for (const [from, id] of Object.entries(REDIRECTS)) {
    const to = '/' + (id && content.sections[id] ? '#/' + id : ''), dir = new URL(from + '/', out);
    await mkdir(dir, { recursive: true });
    await writeFile(new URL('index.html', dir), `<!doctype html><html lang="en"><meta charset="utf-8"><title>Moved · ${esc(site.name)}</title><meta http-equiv="refresh" content="0; url=${to}"><link rel="canonical" href="${esc(site.url + to)}"><p>This page has moved to <a href="${to}">${esc(site.name)}</a>.</p></html>\n`);
  }
  return { ok: true, ...report };
}

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split('/').pop())) {
  const r = await build({ strict: process.argv.includes('--strict') });
  r.errors.forEach(e => console.error('Error: ' + e)); r.warnings.forEach(w => console.warn('Unfinished: ' + w));
  console.log(r.ok ? 'Built dist/' : 'Not built.'); process.exitCode = r.ok ? 0 : 1;
}
