// A regression line tilts from flat to its least-squares fit, with residuals.
const pts = [[30, 150], [78, 118], [122, 142], [170, 96], [222, 118], [268, 76], [318, 92], [366, 48], [414, 70], [462, 26], [500, 44]];
const mean = k => pts.reduce((a, c) => a + c[k], 0) / pts.length;
const mx = mean(0), my = mean(1);
const slope = pts.reduce((a, c) => a + (c[0] - mx) * (c[1] - my), 0) / pts.reduce((a, c) => a + (c[0] - mx) ** 2, 0);

export default function draw(p) {
  const fit = x => (my + slope * p * p * (3 - 2 * p) * (x - mx)).toFixed(1);
  return {
    guide: pts.map(([x, y]) => `M${x} ${y}V${fit(x)}`).join(''),
    line: `M0 ${fit(0)}L520 ${fit(520)}`,
    dots: pts.map(([x, y]) => `M${x} ${y}h0`).join(''),
  };
}
