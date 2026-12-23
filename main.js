import { createSite } from './app.js';
import { drawings } from './drawings.js';

const content = JSON.parse(document.getElementById('content').textContent);
const read = () => { const [, view, id] = location.hash.match(/^#\/(?:(menu)\/)?([\w-]*)$/) || []; return { view: view || 'tree', sel: id || 'root' }; };
const url = ({ sel, view }) => '#/' + (view === 'menu' ? 'menu/' : '') + (sel === 'root' ? '' : sel);

const site = createSite(document.getElementById('app'), content, drawings, {
  onChange: s => { if (url(s) !== location.hash) history.pushState(null, '', url(s)); },
});
window.site = site;
addEventListener('popstate', () => site.open(read()));
const start = read();
// A shared link goes straight to its page. Everyone else starts on the landing.
if (start.sel !== 'root' || start.view === 'menu') site.open(start, true); else site.welcome();
