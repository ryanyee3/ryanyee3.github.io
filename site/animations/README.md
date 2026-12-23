# Animations

One file per drawing. A section uses one by name: `"animation": "publications"` in `content/site.json`.

Each file exports `draw(p, { large })` and returns three SVG path strings in a 520 × 180 box:

- `guide`: thin, faint lines (axes, grids, a strike zone)
- `line`: the one bold line, in the accent color
- `dots`: round marks, written as zero-length strokes such as `M40 60h0`

`p` runs from 0 to 1 once, when the section appears or is hovered, over about 2.6 seconds.
`p = 1` is the resting picture, and it is all that people with reduced motion see, so it must look finished.
`large` is true when the region is big enough for extra detail.

Rules: no imports, no DOM access, no timers, no randomness (the same `p` must always draw the same thing).
Colors, line widths and timing belong to the site, not to the drawing.
