// Pure layout: from sections + selection to rectangles and tree positions.
// No DOM here, so the site, the build and any editor can share it.

export const NAV_WIDTH = 336;

export function createModel({ sections }) {
  const ids = [], parents = {}, anc = {}, number = {};
  (function walk(id, parent) {
    ids.push(id); parents[id] = parent; anc[id] = parent ? [...anc[parent], id] : [id];
    (sections[id].children || []).forEach(c => walk(c, id));
  })('root', null);

  // Questions are numbered top to bottom, left to right, so nobody maintains numbers by hand.
  let n = 0;
  for (const queue = ['root']; queue.length;) {
    const id = queue.shift();
    if (sections[id].children) { number[id] = ++n; queue.push(...sections[id].children); }
  }
  const depth = id => anc[id].length - 1;
  const kids = id => sections[id].children;
  const leavesOf = id => kids(id) ? kids(id).flatMap(leavesOf) : [id];
  const categories = sections.root.children.flatMap(c => kids(c) || [c]);
  const categoryOf = id => anc[id].find(a => categories.includes(a));
  const opening = ['root', ...sections.root.children.filter(kids)];
  // The page the menu shows for a selection: the leaf itself, else its category.
  // Easter egg: opening the oblique-trees paper tips every split into a diagonal, as oblique trees do.
  const oblique = id => sections[id].oblique ?? sections[id].animation === 'diagonal-cuts';
  const pageOf = id => !kids(id) ? id : categoryOf(id) || categories[0];

  function isSplit(id, { sel, cap, view }) {
    if (!kids(id)) return false;
    if (view === 'menu') { const p = pageOf(sel); return id !== p && anc[p].includes(id); }
    if (opening.includes(id)) return cap > opening.indexOf(id);
    return categoryOf(sel) !== undefined && (anc[sel].includes(id) || anc[id].includes(sel));
  }

  // box[id] = x%, y px, w%, h px; node[id] = x, y, opacity.
  function layout(state, height) {
    const { sel, view } = state, menu = view === 'menu', page = pageOf(sel), goal = menu ? page : sel;
    // Deep branches: each split gives the chosen side more, so the open section stays readable.
    const deep = depth(goal) > 4 ? 0.5 ** (1 / (depth(goal) - 1)) : 0;
    const box = {}, node = {}, shown = {}, split = {}, leaves = [];
    (function place(id, r, visible) {
      const d = depth(id), s = visible && isSplit(id, state), [x, y, w, h] = r;
      box[id] = r; split[id] = s; shown[id] = visible && !s && w > 0 && h > 0;
      if (visible && !s) leaves.push(id);
      if (!kids(id)) return;
      let f = 1; // Unsplit: the second child waits at the far edge, so growing sweeps the line in.
      if (s) {
        const on = kids(id).findIndex(c => anc[goal].includes(c)), big = menu ? 1 : deep || (d === 1 ? 0.78 : 0.76);
        const share = sections[id].share || 0.5;
        f = on === 0 ? (d === 0 && !menu ? share : big) : on === 1 ? 1 - big : share;
      }
      const [a, b] = kids(id), across = d % 2 === 1;
      place(a, across ? [x, y, w * f, h] : [x, y, w, h * f], s);
      place(b, across ? [x + w * f, y, w * (1 - f), h] : [x, y + h * f, w, h * (1 - f)], s);
    })('root', [0, 0, 100, height], true);

    let navHeight = 312, scale = 1;
    if (menu) {
      const at = {}, open = categoryOf(page); let y = 26;
      for (const c of categories) {
        at[c] = [15, y, 1]; y += 50;
        if (c === open && kids(c)) for (const l of leavesOf(c)) { at[l] = [49, y - 2, 1]; y += 44; }
        if (c === open) y += 6;
      }
      navHeight = y - 10;
      for (const id of ids) {
        const c = categoryOf(id) || categories.find(k => anc[k].includes(id));
        node[id] = at[id] || [at[c][0], at[c][1], 0];
      }
    } else {
      const deepest = Math.max(...leaves.map(depth)), row = deepest <= 2 ? 100 : deepest <= 4 ? Math.min(64, 256 / deepest) : 224 / deepest, tx = {};
      if (deepest > 4) navHeight = 56 + deepest * row; // Very deep branches: a shorter tree leaves room for the trail of answers.
      scale = Math.min(1, NAV_WIDTH / leaves.length / 36, row / 40);
      leaves.forEach((id, j) => { tx[id] = (j + 0.5) / leaves.length * NAV_WIDTH; });
      (function center(id) { if (!split[id]) return; const [a, b] = kids(id); center(a); center(b); tx[id] = (tx[a] + tx[b]) / 2; })('root');
      for (const id of ids) {
        const near = [...anc[id]].reverse().find(a => shown[a] || split[a]);
        node[id] = [tx[near], 30 + depth(near) * row, shown[id] || split[id] ? 1 : 0];
      }
    }
    return { ...state, box, node, shown, split, page, navHeight, scale, menu: menu ? 1 : 0, tilt: !menu && oblique(goal) ? 1 : 0, height };
  }
  return { ids, sections, parents, anc, number, depth, kids, leavesOf, categories, categoryOf, opening, pageOf, layout };
}

// First sentence-free label of an entry, for lists: "Epic Systems, 2021." -> "Epic Systems".
export const blurb = s => s.summary || (s.entries || []).map(e => e.lead.replace(/[.,].*$/, '')).join(', ') + '.';
