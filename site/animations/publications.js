// A step function relaxes into a smooth curve, the idea behind ridgeBART.
const smooth = x => 92 - 70 * Math.sin((x - 60) / 400 * 6.283) * (0.55 + x / 1150);
const step = x => smooth((Math.min(7, Math.floor(x / 65)) + 0.5) * 65);

export default function draw(p, { large }) {
  const e = p * p * (3 - 2 * p);
  const xs = Array.from({ length: 65 }, (_, j) => j * 520 / 64);
  let guide = `M0 ${step(0).toFixed(1)}`;
  for (let j = 0; j < 8; j++) guide += `V${step(j * 65 + 1).toFixed(1)}H${(j + 1) * 65}`;
  let dots = '';
  if (large) for (let j = 0; j < 34; j++) {
    const x = 8 + j * 15.3;
    dots += `M${x.toFixed(1)} ${(smooth(x) + 15 * Math.sin(j * 12.9898) + 9 * Math.sin(j * 4.1)).toFixed(1)}h0`;
  }
  return { guide, dots, line: 'M' + xs.map(x => `${x.toFixed(1)} ${(step(x) + (smooth(x) - step(x)) * e).toFixed(1)}`).join('L') };
}
