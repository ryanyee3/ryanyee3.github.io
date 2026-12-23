// Icons for profile links. A link whose address matches one of these shows the icon, with its label for screen readers.
export const ICONS = [
  { host: /(^|\.)github\.com$/, viewBox: '0 0 16 16', d: 'M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27.68 0 1.36.09 2 .27 1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.01 8.01 0 0 0 16 8c0-4.42-3.58-8-8-8Z' },
  { host: /(^|\.)scholar\.google\./, viewBox: '0 0 24 24', d: 'M12 1.5 0.5 9.5l4.6 3.2A8 8 0 0 1 12 8.5a8 8 0 0 1 6.9 4.2l4.6-3.2Z M12 10.5a6 6 0 1 0 0 12a6 6 0 1 0 0-12Z' },
  { host: /(^|\.)linkedin\.com$/, viewBox: '0 0 24 24', d: 'M3 0h18a3 3 0 0 1 3 3v18a3 3 0 0 1-3 3H3a3 3 0 0 1-3-3V3a3 3 0 0 1 3-3Z M5 9h3.2v10H5Z M6.6 3.8a1.85 1.85 0 1 0 0 3.7a1.85 1.85 0 1 0 0-3.7Z M10.2 9h3.1v1.4c.6-1 1.8-1.7 3.4-1.7c2.6 0 3.8 1.6 3.8 4.5V19h-3.2v-5.3c0-1.5-.5-2.4-1.8-2.4c-1.4 0-2.1 1-2.1 2.6V19h-3.2Z', evenodd: true },
  { host: /(^|\.)(x|twitter)\.com$/, viewBox: '0 0 24 24', d: 'M18.24 2.25h3.31l-7.23 8.26 8.5 11.24h-6.65l-5.21-6.82-5.97 6.82H1.68l7.73-8.84L1.25 2.25h6.83l4.71 6.23Zm-1.16 17.52h1.83L7.08 4.13H5.12Z' },
];
export function iconFor(href) {
  try { const host = new URL(href, 'https://x.invalid').hostname; return ICONS.find(i => i.host.test(host)) || null; } catch { return null; }
}
export const iconSVG = i => `<svg viewBox="${i.viewBox}" aria-hidden="true" focusable="false"><path${i.evenodd ? ' fill-rule="evenodd"' : ''} d="${i.d}"/></svg>`;
