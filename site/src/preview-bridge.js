// Only in the editor's preview: lets the editor swap in draft content without a reload.
import { createSite } from './app.js';
import { drawings } from './drawings.js';

const root = document.getElementById('app');
let ready = null;
// The top of the tree previews as the landing; any other section opens on its own.
const show = (sel, instant) => { if (!window.site.model.sections[sel] || sel === 'root') window.site.welcome(); else window.site.open({ sel }, instant); };
addEventListener('message', e => {
  if (e.source !== window.parent || !/^http:\/\/(localhost|127\.0\.0\.1):\d+$/.test(e.origin) || !window.site) return;
  const { type, content, sel } = e.data || {};
  if (type === 'content') {
    window.site.destroy();
    window.site = createSite(root, content, drawings);
    show(sel, true);
  } else if (type === 'open') {
    show(sel, !!e.data.instant);
  } else return;
  clearTimeout(ready);
  // On a phone the regions stack, so bring the chosen one into view.
  ready = setTimeout(() => {
    const tile = [...document.querySelectorAll('.tile')].find(t => t.dataset.id === sel && t.style.visibility !== 'hidden');
    if (tile && innerWidth <= 1180) scrollTo(0, tile.getBoundingClientRect().top + scrollY);
    else if (innerWidth <= 1180) scrollTo(0, 0);
  }, 50);
});
window.parent.postMessage({ type: 'preview-ready' }, '*');
