// The site editor. Runs only on this computer: npm run edit
import { createServer } from 'node:http';
import { readFile, writeFile, readdir, rm, cp, mkdir, rename, unlink } from 'node:fs/promises';
import { execFile, spawn } from 'node:child_process';
import { randomBytes, createHash } from 'node:crypto';
import { extname, normalize } from 'node:path';
import vm from 'node:vm';
import { build, validate, visible, merge } from './build.mjs';

const here = new URL('./', import.meta.url), at = p => new URL(p, here), WORK = at('.editor/');
const PORT = Number(process.env.EDITOR_PORT || 4330), PREVIEW_PORT = PORT + 1, TOKEN = randomBytes(18).toString('hex');
const config = { ...JSON.parse(await readFile(at('publish.json'), 'utf8')), ...(process.env.PUBLISH_REPO && { repo: process.env.PUBLISH_REPO, url: process.env.PUBLISH_URL || 'the test repository' }) };
const AGENT = process.env.EDITOR_AGENT || 'claude';
const TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css', '.json': 'application/json', '.svg': 'image/svg+xml', '.png': 'image/png', '.pdf': 'application/pdf' };

/* ---------- files ---------- */
const readJSON = async (u, fallback) => { try { return JSON.parse(await readFile(u, 'utf8')); } catch { return fallback; } };
async function writeAtomic(u, text) { const tmp = new URL(u.href + '.tmp'); await writeFile(tmp, text); await rename(tmp, u); }
async function animations() {
  const out = {};
  for (const f of (await readdir(at('animations/'))).filter(f => f.endsWith('.js'))) out[f.slice(0, -3)] = await readFile(at('animations/' + f), 'utf8');
  return out;
}
// version: a fingerprint of the file, so a save never overwrites a change made outside the editor.
const fingerprint = text => createHash('sha256').update(text).digest('hex').slice(0, 16);
const readContentText = () => readFile(at('content/site.json'), 'utf8');
const readContent = () => readContentText().then(JSON.parse);
const saveContent = async c => { const text = JSON.stringify(c, null, 2) + '\n'; await writeAtomic(at('content/site.json'), text); return fingerprint(text); };
await mkdir(new URL('tries/', WORK), { recursive: true });
// What is live. Before the first publish from here, it is the content as it was when editing began.
const BASE = new URL('published.json', WORK), PREV = new URL('published-prev.json', WORK);
if (!(await readJSON(BASE))) await writeFile(BASE, JSON.stringify({ first: true, content: await readContent(), animations: await animations() }));

/* ---------- preview ---------- */
let building = null, again = false, lastReport = { errors: [], warnings: [] };
async function rebuildPreview() {
  if (building) { again = true; return building; }
  building = (async () => {
    do { again = false; const r = await build({ content: await readContent(), out: new URL('preview/', WORK), preview: true }); if (r.ok || r.errors.length) lastReport = r; } while (again);
  })().finally(() => { building = null; });
  return building;
}
await rebuildPreview();

/* ---------- animation checks ---------- */
const FORBIDDEN = /\b(import|require|fetch|document|window|globalThis|self|eval|Function|constructor|setTimeout|setInterval|XMLHttpRequest|WebSocket|localStorage|process|navigator|location|Date)\b/;
export function checkAnimation(code) {
  if (!/export default function\b/.test(code)) return 'It must start its drawing with "export default function".';
  const bad = code.match(FORBIDDEN); if (bad) return `It uses "${bad[0]}", which drawings may not use.`;
  if (code.length > 20000) return 'It is too long for a drawing.';
  const run = p => { const box = vm.createContext(Object.freeze({ Math: Math, Number, Array, Object, String, JSON })); return vm.runInContext(code.replace(/export default function/, 'globalThis.draw = function') + `\n;JSON.stringify([0, .25, .5, .75, 1].map(p => draw(p, { large: ${p} })))`, box, { timeout: 250 }); };
  try {
    for (const large of [true, false]) {
      const a = run(large), b = run(large), frames = JSON.parse(a);
      if (a !== b) return 'It draws something different each time for the same moment, so it must not use randomness.';
      for (const f of frames) { if (!f || typeof f !== 'object') return 'It must return { guide, line, dots }.'; for (const k of Object.keys(f)) if (!['guide', 'line', 'dots'].includes(k) || typeof f[k] !== 'string') return 'It must return only text paths named guide, line and dots.'; if (a.length > 400000) return 'Its drawing is far too detailed.'; }
    }
  } catch (e) { return 'It fails when run: ' + String(e.message).split('\n')[0]; }
  return '';
}

/* ---------- the agent ---------- */
let agentBusy = false;
const agentAvailable = await new Promise(ok => execFile(AGENT, ['--version'], { timeout: 15000 }, e => ok(!e)));
async function askAgent({ section, request, base, history }) {
  const content = await readContent(), s = content.sections[section], rules = await readFile(at('animations/README.md'), 'utf8');
  const prompt = `You are changing one small animation on a statistician's personal website. You can only reply with text.

The rules every drawing file must follow:
${rules}

It belongs to the section "${s.title}"${s.summary ? `: ${s.summary}` : ''}. The background is ${s.color}; lines and dots are drawn in white on green backgrounds and dark ink on light ones, with the bold line in the accent color.
${base ? `The current version:\n\`\`\`js\n${base}\n\`\`\`` : 'There is no drawing yet: make the first one.'}
${history.length ? 'The conversation so far:\n' + history.map(m => `${m.who} ${m.text}`).join('\n') + '\n' : ''}
The person asks: ${request}

Reply with exactly two parts: first one plain sentence, starting "SUMMARY:", that tells the person what you changed, in everyday words; then the whole new file in a single \`\`\`js block. Keep the drawing quiet and clean, and make p = 1 a finished picture.`;
  const once = extra => new Promise((ok, no) => {
    const args = AGENT === 'claude' ? ['-p', '--output-format', 'json', '--tools', '', '--strict-mcp-config', '--no-session-persistence', '--system-prompt', 'You write small, deterministic SVG path animations. You reply only in text, in the format asked for.'] : [];
    const child = spawn(AGENT, args, { cwd: WORK, env: { ...process.env, NO_COLOR: '1' } });
    let out = '', err = ''; const timer = setTimeout(() => { child.kill('SIGTERM'); no(new Error('The agent took longer than three minutes.')); }, 180000);
    child.stdout.on('data', d => { out += d; }); child.stderr.on('data', d => { err += d; });
    child.on('error', e => { clearTimeout(timer); no(e); });
    child.on('close', code => {
      clearTimeout(timer);
      if (code !== 0) return no(new Error('The agent stopped: ' + (err || out).trim().split('\n').slice(-1)[0]));
      let text = out; try { const j = JSON.parse(out); if (j.is_error) return no(new Error(j.result || 'The agent reported an error.')); text = j.result ?? out; } catch {}
      ok(text);
    });
    child.stdin.end(prompt + (extra || ''));
  });
  let text = await once(), code = (text.match(/```(?:js|javascript)?\n([\s\S]*?)```/) || [])[1], problem = code ? checkAnimation(code) : 'There was no code in the reply.';
  if (problem) { text = await once(`\n\nYour last attempt was rejected: ${problem} Try again, following the rules.`); code = (text.match(/```(?:js|javascript)?\n([\s\S]*?)```/) || [])[1]; problem = code ? checkAnimation(code) : 'There was no code in the reply.'; }
  if (problem) throw new Error('The agent’s drawing could not be used. ' + problem);
  const id = (s.animation || section) + '-' + Date.now().toString(36);
  await writeFile(new URL('tries/' + id + '.js', WORK), code);
  return { id, message: ((text.match(/SUMMARY:\s*(.+)/) || [])[1] || 'Here is a new version.').trim() };
}

/* ---------- publishing ---------- */
let job = null;
const git = (args, cwd = new URL('deploy/', WORK)) => new Promise((ok, no) => execFile('git', args, { cwd: cwd.pathname, timeout: 180000, env: { ...process.env, GIT_TERMINAL_PROMPT: '0' } }, (e, out, err) => e ? no(new Error((err || out || e.message).trim().split('\n').slice(-2).join(' '))) : ok(out.trim())));
async function syncDeploy() {
  const dir = new URL('deploy/', WORK);
  const cloned = await readFile(new URL('deploy/.git/HEAD', WORK)).then(() => true, () => false);
  if (!cloned) {
    await rm(dir, { recursive: true, force: true });
    await git(['clone', '--branch', config.branch, '--single-branch', config.repo, dir.pathname], WORK);
  } else { await git(['fetch', 'origin', config.branch]); await git(['reset', '--hard', 'origin/' + config.branch]); await git(['clean', '-fdx']); }
}
async function publish() {
  const step = i => { job.steps.forEach((s, j) => { s.done = j < i; s.now = j === i; }); };
  job = { state: 'running', steps: ['Check the site', 'Build the pages', 'Get the live site from GitHub', 'Send the new pages to GitHub'].map(text => ({ text, done: false, now: false })), error: '', started: Date.now() };
  try {
    step(0);
    const content = await readContent(), names = Object.keys(await animations()), report = validate(visible(content), names);
    if (report.errors.length || report.warnings.length) throw new Error([...report.errors, ...report.warnings].join(' '));
    step(1);
    const out = new URL('publish-dist/', WORK), r = await build({ content, out, strict: true });
    if (!r.ok) throw new Error([...r.errors, ...r.warnings].join(' '));
    step(2);
    await syncDeploy();
    step(3);
    const dir = new URL('deploy/', WORK);
    for (const f of await readdir(dir)) if (!['.git', 'CNAME'].includes(f)) await rm(new URL(f, dir), { recursive: true, force: true });
    await cp(out, dir, { recursive: true }); await writeFile(new URL('.nojekyll', dir), '');
    await git(['add', '-A']);
    if (!(await git(['status', '--porcelain']))) { step(4); Object.assign(job, { state: 'done', nothing: true }); return; }
    await git(['commit', '-q', '-m', 'Update site from the editor']);
    await git(['push', 'origin', 'HEAD:' + config.branch]);
    const commit = await git(['rev-parse', 'HEAD']);
    await rename(BASE, PREV).catch(() => {});
    await writeFile(BASE, JSON.stringify({ first: false, at: new Date().toISOString(), commit, content, animations: await animations() }));
    step(4); Object.assign(job, { state: 'done', commit });
  } catch (e) { Object.assign(job, { state: 'failed', error: e.message }); }
}
async function undoPublish() {
  if (job?.state !== 'done' || !job.commit) throw new Error('There is no publish to undo.');
  job.state = 'running'; job.undoing = true;
  try {
    await git(['fetch', 'origin', config.branch]);
    if ((await git(['rev-parse', 'origin/' + config.branch])) !== job.commit) throw new Error('The live site has changed since this publish, so it was left alone.');
    await git(['reset', '--hard', 'origin/' + config.branch]);
    await git(['revert', '--no-edit', job.commit]); await git(['push', 'origin', 'HEAD:' + config.branch]);
    await rename(PREV, BASE).catch(() => {});
    Object.assign(job, { state: 'undone', undoing: false });
  } catch (e) { Object.assign(job, { state: 'done', undoing: false, error: e.message }); }
}

/* ---------- server ---------- */
async function body(req) { let n = 0; const parts = []; for await (const c of req) { n += c.length; if (n > 4e6) throw new Error('Too large'); parts.push(c); } return JSON.parse(Buffer.concat(parts).toString() || '{}'); }
const send = (res, code, data) => { res.writeHead(code, { 'content-type': 'application/json', 'cache-control': 'no-store' }); res.end(JSON.stringify(data)); };
async function file(res, u, extra = {}) {
  try { const b = await readFile(u); res.writeHead(200, { 'content-type': TYPES[extname(u.pathname)] || 'application/octet-stream', 'cache-control': 'no-store', ...extra }); res.end(b); return true; }
  catch { res.writeHead(404, { 'content-type': 'text/plain' }); res.end('Not found'); return false; }
}
const local = req => /^(localhost|127\.0\.0\.1):\d+$/.test(req.headers.host || '');
const safe = p => { const n = normalize(decodeURIComponent(p)); return n.includes('..') ? null : n; };
async function state() {
  const text = await readContentText();
  return { version: fingerprint(text), content: JSON.parse(text), animations: await animations(), baseline: await readJSON(BASE), report: lastReport, config: { url: config.url, repo: config.repo }, agent: agentAvailable, job, previewPort: PREVIEW_PORT };
}

createServer(async (req, res) => {
  if (!local(req)) { res.writeHead(403); res.end(); return; }
  const url = new URL(req.url, 'http://x'), path = safe(url.pathname);
  try {
    if (path === '/' || path === '/index.html') {
      const html = (await readFile(at('editor/index.html'), 'utf8')).replace('%TOKEN%', TOKEN);
      res.writeHead(200, { 'content-type': TYPES['.html'], 'cache-control': 'no-store', 'content-security-policy': `default-src 'self'; style-src 'self' https://fonts.googleapis.com 'unsafe-inline'; font-src https://fonts.gstatic.com; frame-src http://localhost:${PREVIEW_PORT}; img-src 'self' data:` }); res.end(html); return;
    }
    if (path.startsWith('/editor/') || path.startsWith('/src/')) return void file(res, at(path.slice(1)));
    if (path.startsWith('/anim/')) return void file(res, at('animations/' + path.slice(6)));
    if (path.startsWith('/tries/')) return void file(res, new URL(path.slice(1), WORK));
    if (!path.startsWith('/api/')) return void file(res, at('editor/missing'));
    if (req.headers['x-editor'] !== TOKEN) return send(res, 403, { error: 'Reload the editor page.' });
    const route = req.method + ' ' + path;
    if (route === 'GET /api/state') return send(res, 200, await state());
    if (route === 'PUT /api/content') {
      const { content, version } = await body(req);
      if (!content?.sections?.root || !content.site) return send(res, 400, { error: 'That content is not complete.' });
      // An editor tab opened before a restart sends no version: treat that as out of date too, so it can never overwrite the file.
      if (version !== fingerprint(await readContentText())) return send(res, 409, { conflict: true, error: 'The content file changed outside the editor.' });
      const saved = await saveContent(content); await rebuildPreview();
      return send(res, 200, { report: lastReport, version: saved });
    }
    if (route === 'POST /api/agent') {
      if (!agentAvailable) return send(res, 400, { error: 'The claude command is not installed on this computer.' });
      if (agentBusy) return send(res, 409, { error: 'The agent is already working on something.' });
      agentBusy = true;
      try { const a = await body(req), base = a.from ? await readFile(new URL('tries/' + safe(a.from).replace(/^\//, '') + '.js', WORK), 'utf8') : (await animations())[(await readContent()).sections[a.section]?.animation] || null; return send(res, 200, await askAgent({ ...a, base })); }
      catch (e) { return send(res, 500, { error: e.message }); } finally { agentBusy = false; }
    }
    if (route === 'POST /api/animation') {
      const { section, tryId, revert } = await body(req), content = await readContent(), s = content.sections[section]; if (!s) return send(res, 400, { error: 'No such section.' });
      const base = await readJSON(BASE), name = s.animation || (base.content.sections[section]?.animation) || section;
      if (revert) {
        if (base.animations[name] !== undefined) await writeFile(at('animations/' + name + '.js'), base.animations[name]); else await unlink(at('animations/' + name + '.js')).catch(() => {});
        if (base.content.sections[section]?.animation) s.animation = base.content.sections[section].animation; else delete s.animation;
      } else {
        const code = await readFile(new URL('tries/' + safe(tryId).replace(/^\//, '') + '.js', WORK), 'utf8'), problem = checkAnimation(code); if (problem) return send(res, 400, { error: problem });
        if (!/^[a-z0-9-]+$/.test(name)) return send(res, 400, { error: 'Bad animation name.' });
        await writeFile(at('animations/' + name + '.js'), code); s.animation = name;
      }
      await saveContent(content); await rebuildPreview(); return send(res, 200, await state());
    }
    if (route === 'POST /api/publish') { if (job?.state === 'running') return send(res, 409, { error: 'Already publishing.' }); publish(); return send(res, 200, { job }); }
    if (route === 'POST /api/publish/undo') { undoPublish(); return send(res, 200, { job }); }
    if (route === 'GET /api/publish') return send(res, 200, { job, baseline: job?.state !== 'running' ? await readJSON(BASE) : null });
    if (route === 'POST /api/publish/clear') { if (job?.state !== 'running') job = null; return send(res, 200, {}); }
    send(res, 404, { error: 'Unknown request.' });
  } catch (e) { send(res, 500, { error: e.message }); }
}).listen(PORT, '127.0.0.1', () => {
  console.log(`Site editor: http://localhost:${PORT}\nYour draft is saved as you type. Nothing goes live until you press Publish.`);
  if (process.platform === 'darwin' && !process.env.NO_OPEN) spawn('open', [`http://localhost:${PORT}`], { stdio: 'ignore', detached: true }).unref();
});

// The preview: the real site, built from the draft.
createServer(async (req, res) => {
  if (!local(req)) { res.writeHead(403); res.end(); return; }
  await building;
  let path = safe(new URL(req.url, 'http://x').pathname); if (!path) { res.writeHead(400); res.end(); return; }
  if (path.endsWith('/')) path += 'index.html';
  if (!(await file(res, new URL('.' + path, new URL('preview/', WORK)), { 'content-security-policy': `frame-ancestors http://localhost:${PORT} http://127.0.0.1:${PORT}` }))) return;
}).listen(PREVIEW_PORT, '127.0.0.1');
