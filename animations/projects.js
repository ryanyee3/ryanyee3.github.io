// Four pitches arrive one after another around a strike zone.
const targets = [[236, 60], [284, 96], [330, 140], [392, 44]];

export default function draw(p) {
  let dots = '', line = '';
  targets.forEach(([x, y], j) => {
    const u = Math.min(1, Math.max(0, p * 4 - j));
    if (!u) return;
    const at = v => `${(8 + (x - 8) * v).toFixed(1)} ${(20 + (y - 20) * v * v).toFixed(1)}`;
    dots += `M${at(u)}h0`;
    if (u < 1) line = 'M' + Array.from({ length: 9 }, (_, s) => at(u * (0.6 + 0.05 * s))).join('L');
  });
  return { guide: 'M190 8H330V172H190ZM237 8V172M283 8V172M190 63H330M190 117H330', line, dots };
}
