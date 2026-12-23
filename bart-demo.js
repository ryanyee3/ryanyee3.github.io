// A small BART sampler on simulated one-dimensional data, with its controls.
class Sampler {
  // Sum-of-trees MCMC. In one dimension a tree is a set of cutpoints, so
  // grow/prune become adding/removing a cut; leaf means are conjugate normal.
  rnd() { this.s = (this.s * 1664525 + 1013904223) >>> 0; return (this.s + 0.5) / 4294967296; }
  norm() { return Math.sqrt(-2 * Math.log(this.rnd())) * Math.cos(6.283185307 * this.rnd()); }
  makeData(seed) {
    this.s = seed;
    const p = this.rnd() * 1.2, jump = 0.5 + this.rnd() * 0.25;
    this.x = []; this.y = [];
    for (let i = 0; i < 90; i++) {
      const x = 0.006 + 0.988 * (i + this.rnd()) / 90;
      this.x.push(x);
      this.y.push(0.27 * Math.sin(6.6 * x + p) + (x > jump ? 0.26 : -0.08) + 0.075 * this.norm());
    }
  }
  initModel(m) {
    const n = this.x.length;
    this.m = m; this.G = 79; this.sig2 = 0.02; this.tau2 = Math.pow(0.5 / (2 * Math.sqrt(m)), 2) * 2;
    this.bin = this.x.map(x => Math.min(79, Math.floor(x * 80)));
    this.forest = Array.from({ length: m }, () => ({ cuts: [], fit: new Array(80).fill(0) }));
    this.res = this.y.slice(); this.draws = []; this.count = 0;
    for (let i = 0; i < 25; i++) this.sweep(false);
    for (let i = 0; i < 12; i++) this.sweep(true);
  }
  stats(cuts, r) {
    const N = new Array(cuts.length + 1).fill(0), S = N.slice(), leaf = [];
    for (let b = 0, l = 0; b < 80; b++) { while (l < cuts.length && b > cuts[l]) l++; leaf.push(l); }
    for (let i = 0; i < r.length; i++) { const l = leaf[this.bin[i]]; N[l]++; S[l] += r[i]; }
    let ll = 0;
    for (let l = 0; l < N.length; l++) ll += -0.5 * Math.log(1 + N[l] * this.tau2 / this.sig2) + 0.5 * this.tau2 * S[l] * S[l] / (this.sig2 * (this.sig2 + N[l] * this.tau2));
    return { N, S, leaf, ll };
  }
  sweep(keep) {
    const rho = 0.45, n = this.y.length;
    for (const t of this.forest) {
      const r = this.res.map((e, i) => e + t.fit[this.bin[i]]);
      let cur = this.stats(t.cuts, r);
      for (let rep = 0; rep < 2; rep++) {
        const k = t.cuts.length; let next = t.cuts.slice(), lr = 0;
        if (k > 0 && this.rnd() < 0.4) next.splice(Math.floor(this.rnd() * k), 1, this.freeCut(t.cuts));
        else if (k === 0 || this.rnd() < 0.5) { next.push(this.freeCut(t.cuts)); lr = Math.log(rho) + (k === 0 ? Math.log(0.3) : 0); }
        else { next.splice(Math.floor(this.rnd() * k), 1); lr = -Math.log(rho) - (k === 1 ? Math.log(0.3) : 0); }
        next.sort((a, b) => a - b);
        const prop = this.stats(next, r);
        if (Math.log(this.rnd()) < prop.ll - cur.ll + lr) { t.cuts = next; cur = prop; }
      }
      const mu = cur.N.map((N, l) => { const v = 1 / (N / this.sig2 + 1 / this.tau2); return v * cur.S[l] / this.sig2 + Math.sqrt(v) * this.norm(); });
      t.fit = cur.leaf.map(l => mu[l]);
      for (let i = 0; i < n; i++) this.res[i] = r[i] - t.fit[this.bin[i]];
    }
    let sse = 0, chi = 0;
    for (const e of this.res) sse += e * e;
    for (let i = 0; i < n + 3; i++) { const z = this.norm(); chi += z * z; }
    this.sig2 = (sse + 0.015) / chi;
    if (keep) {
      const f = new Array(80).fill(0);
      for (const t of this.forest) for (let b = 0; b < 80; b++) f[b] += t.fit[b];
      this.draws.push(f); this.count++;
    }
  }
  freeCut(cuts) { let c; do c = Math.floor(this.rnd() * this.G); while (cuts.includes(c)); return c; }
}

const SVG = 'http://www.w3.org/2000/svg';
const DRAWS = 160;

export function createBartDemo(reducedMotion) {
  const model = new Sampler();
  let seed = 11, trees = 20, timer = null;

  const el = document.createElement('div');
  el.className = 'demo';
  el.innerHTML = `
    <svg viewBox="0 60 1136 290" preserveAspectRatio="none" role="img" aria-label="Simulated data with a fitted line and an uncertainty band">
      <path class="demo-band"></path><path class="demo-dots"></path><path class="demo-line"></path>
    </svg>
    <div class="demo-controls">
      <label for="trees">Trees: <output for="trees">20</output></label>
      <input id="trees" type="range" min="1" max="50" value="20">
      <button type="button" class="button solid">New data</button>
    </div>`;
  const [band, dots, line] = el.querySelectorAll('path');
  const slider = el.querySelector('input'), output = el.querySelector('output');

  function paint() {
    const D = model.draws, lo = [], hi = [], mean = [];
    for (let b = 0; b < 80; b++) {
      const c = D.map(d => d[b]).sort((p, q) => p - q);
      lo.push(c[Math.floor(0.05 * (c.length - 1))]);
      hi.push(c[Math.ceil(0.95 * (c.length - 1))]);
      mean.push(c.reduce((p, q) => p + q, 0) / c.length);
    }
    const Y = v => (200 - v * 300).toFixed(1), X = b => (b * 14.2).toFixed(1);
    const steps = f => f.map((v, b) => (b ? 'V' : 'M0 ') + Y(v) + 'H' + X(b + 1)).join('');
    let back = '';
    for (let b = 79; b >= 0; b--) back += (b === 79 ? 'L1136 ' : 'V') + Y(lo[b]) + 'H' + X(b);
    band.setAttribute('d', steps(hi) + back + 'Z');
    line.setAttribute('d', steps(mean));
    dots.setAttribute('d', model.x.map((x, i) => `M${(x * 1136).toFixed(1)} ${Y(model.y[i])}h0`).join(''));
  }
  function stop() { clearInterval(timer); timer = null; }
  function resume() {
    stop();
    if (reducedMotion()) { while (model.count < DRAWS) model.sweep(true); paint(); return; }
    timer = setInterval(() => { model.sweep(true); paint(); if (model.count >= DRAWS) stop(); }, 90);
  }
  function restart() { model.initModel(trees); paint(); resume(); }

  slider.addEventListener('input', () => { trees = Number(slider.value); output.textContent = trees; restart(); });
  el.querySelector('button').addEventListener('click', () => { seed += 7919; model.makeData(seed); restart(); });
  model.makeData(seed); model.initModel(trees); paint();

  return { el, stop, start() { if (!timer && model.count < DRAWS) resume(); }, get running() { return timer !== null; }, get count() { return model.count; } };
}
