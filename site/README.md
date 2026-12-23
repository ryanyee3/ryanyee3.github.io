# Ryan Yee's site

    npm run edit     open the site editor (this computer only)
    npm run dev      preview at http://localhost:4321, rebuilt on every page load
    npm run build    write the finished site to dist/
    npm run check    the same, but fails while any [placeholder] text is left

There is nothing to install; it needs only Node. None of these commands deploy anything.

- `content/site.json`: all the words, links, colors and the shape of the tree
- `animations/`: one small file per drawing (see the README there)
- `src/`: layout, interaction and styles
- `static/`: files copied as they are, such as the CV and older teaching pages

Every section either has text or splits in two. A split has a `question`, two `answers` and two `children`.
Numbers on the tree are worked out from its shape.

## The editor

`npm run edit` opens it in your browser. Edits save to the files here as you type, and the two previews show the draft.
Nothing goes live until you press Publish. Publishing builds the site and pushes it to the repository in `publish.json`. You can undo the last publish from the same panel.

- **Ask the agent** uses the `claude` command with every tool turned off. It can only reply with a new drawing, which is checked before you see it.
- **Hide this section** keeps unfinished work off the site without deleting it.
- `.editor/` holds the preview, the agent's tries and a record of what is live. It is not part of the site.

## The landing and the intro

A visit to the plain address opens on a white landing: the name, the tagline and **Explore my work**. Pressing it turns the button into node 1; a ball breaks off it and opens into question 1, then the tree and the page grow together. The ball, the caption and the **Tree | List** switch come in last. Clicking the name goes back to the landing. A link to a section (such as `/#/publications`) skips the landing. With reduced motion turned on, everything appears at once.

The caption under the tree is the last line of `site.opening` in `content/site.json`. The timings are at the top of "the opening" in `src/app.js`. In the editor, the preview shows the landing while Root is selected.

## Extras

- **How I made this site** is written in `content/making-of.md` and built to `/making-of/`. Its images are in `static/making-of/`. Delete the Markdown file to remove the page and its footer link.
- **Easter egg:** opening a section whose animation is `diagonal-cuts` (or that has `"oblique": true`) tips every split on the page into a diagonal, as oblique trees do. It stays off on phones.
