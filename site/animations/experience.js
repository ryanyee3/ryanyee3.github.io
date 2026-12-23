// A payment is routed through Stripe: faint lines are the possible paths in and
// out, and the bold line enters the parallelogram, traces it, and leaves again.
const LEFT = 24;
const RIGHT = 496;
const ROWS = [30, 90, 150];

// The parallelogram has upright sides and a top and bottom that rise to the right.
const TL = [208, 66];
const TR = [312, 42];
const BR = [312, 114];
const BL = [208, 138];
const ENTRY = [208, 102];
const EXIT = [312, 78];

const ease = t => t * t * (3 - 2 * t);
const fmt = ([x, y]) => `${x.toFixed(1)} ${y.toFixed(1)}`;
const dist = (a, b) => Math.hypot(b[0] - a[0], b[1] - a[1]);

// A smooth link between two points, sampled so it can be drawn part way.
const link = (a, b) =>
  Array.from({ length: 41 }, (_, j) => {
    const t = j / 40;
    return [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * ease(t)];
  });

const toPath = pts => 'M' + pts.map(fmt).join('L');

const measure = pts =>
  pts.slice(1).reduce((sum, pt, i) => sum + dist(pts[i], pt), 0);

// The first `length` units of a polyline.
const trim = (pts, length) => {
  const out = [pts[0]];
  let left = length;
  for (let i = 1; i < pts.length; i++) {
    const a = pts[i - 1];
    const b = pts[i];
    const d = dist(a, b);
    if (left < d) {
      const t = left / d;
      out.push([a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t]);
      break;
    }
    out.push(b);
    left -= d;
  }
  return out;
};

const wayIn = link([LEFT, 150], ENTRY);
const wayOut = link(EXIT, [RIGHT, 30]);
const lower = [ENTRY, BL, BR, EXIT];

// The main route goes over the top; the lower half is the same length,
// so the two meet again exactly at the exit.
const main = [...wayIn, TL, TR, ...wayOut];

const inLength = measure(wayIn);
const halfLength = measure(lower);
const total = measure(main);

const guide =
  ROWS.map(y => toPath(link([LEFT, y], ENTRY)) + toPath(link(EXIT, [RIGHT, y]))).join('') +
  toPath([TL, TR, BR, BL]) +
  'Z';

const dot = pt => `M${fmt(pt)}h0`;
const nodes = ROWS.map(y => dot([LEFT, y]) + dot([RIGHT, y])).join('');

export default function draw(p) {
  const travelled = total * ease(p);
  const upperPart = trim(main, travelled);

  let line = toPath(upperPart);
  let dots = nodes + dot(upperPart[upperPart.length - 1]);

  const around = travelled - inLength;
  if (around > 0) {
    const lowerPart = trim(lower, Math.min(around, halfLength));
    line += toPath(lowerPart);
    if (around < halfLength) dots += dot(lowerPart[lowerPart.length - 1]);
  }

  return { guide, line, dots };
}
