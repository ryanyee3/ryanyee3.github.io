// Local preview. Rebuilds on every page load; never touches the live site.
import { createServer } from 'node:http';
import { readFile } from 'node:fs/promises';
import { extname, normalize } from 'node:path';
import { build } from './build.mjs';

const TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json', '.svg': 'image/svg+xml', '.png': 'image/png', '.pdf': 'application/pdf' };
const port = Number(process.env.PORT || 4321), dist = new URL('dist/', import.meta.url);
const first = await build(); if (!first.ok) { console.error(first.errors.join('\n')); process.exit(1); }
first.warnings.forEach(w => console.warn('Unfinished: ' + w));

createServer(async (req, res) => {
  let path = normalize(decodeURIComponent(new URL(req.url, 'http://x').pathname)); if (path.endsWith('/')) path += 'index.html';
  if (path === '/index.html' && !process.env.NO_REBUILD) { const r = await build(); if (!r.ok) { res.writeHead(500, { 'content-type': 'text/plain; charset=utf-8' }); res.end(r.errors.join('\n')); return; } }
  try { const body = await readFile(new URL('.' + path, dist)); res.writeHead(200, { 'content-type': TYPES[extname(path)] || 'application/octet-stream', 'cache-control': 'no-store' }); res.end(body); }
  catch { res.writeHead(404, { 'content-type': 'text/html; charset=utf-8' }); res.end(await readFile(new URL('404.html', dist))); }
}).listen(port, '127.0.0.1', () => console.log(`Preview: http://localhost:${port}`));
