# How I made this site

I wanted my site to work like a CV you can explore. It should be clear, look like it was made with care, and explain hard ideas simply. This page shows how it came together, from the first sketches to the tool I now use to keep it up to date.

I built it with Claude, an AI model made by Anthropic, working in Claude Code. I wrote the brief, reviewed every round and made the calls. Claude proposed the designs, wrote the code and tested it.

## Three directions

The brief asked for modern and dependable, with quiet animations that relate to my work. The first round tried three different ways to say that.

![The first direction: a home page that runs a small BART model live, with a slider for the number of trees](/making-of/option-a.jpg "A. The live fit: a small BART model runs on the home page.")
![The second direction: a baseball pitch in a strike zone with a swing or take decision](/making-of/option-b.jpg "B. Swing or take: a pitch, a decision and how sure the model is.")
![The third direction: the page split into colored regions like a decision tree](/making-of/option-c.jpg "C. The partition: the page itself splits like a tree.")

The third one stood out. Regression trees answer a question by splitting it into simpler regions, and that is the foundation of most of my research. A site that is itself a partition says that without a word.

## Growing the partition

The next rounds made the idea clearer. Each region now comes from a numbered question, such as “Work or background?”. A small tree beside the page shows where you are, and an orange ball drops to your choice like an observation finding its leaf. When the page first loads, it starts whole and splits one question at a time.

![The finished home page: four colored regions labeled Publications, Projects, Experience and Education, with a tree diagram beside them](/making-of/site-root.jpg "The finished partition.")

Feedback shaped the details. Random dots became small drawings for each topic. A list at the bottom became a menu view that turns the tree into an outline. Two buttons became one smooth switch. Methods and Sports became Publications and Projects, so there is room to grow.

## Choosing colors

Once the layout settled, I tried five palettes on the same working page. Green and amber stayed: approachable, and quietly fitting for both trees and ballparks.

![The site in green and amber](/making-of/palette-green-amber.jpg "Green and amber, the one I kept.")
![The site in cobalt and citron](/making-of/palette-cobalt.jpg "Cobalt and citron.")
![The site in plum and apricot](/making-of/palette-plum.jpg "Plum and apricot.")
![The site in cardinal and steel](/making-of/palette-cardinal.jpg "Cardinal and steel.")
![The site in slate and orange](/making-of/palette-slate.jpg "Slate and orange.")

## Building it

The site is plain HTML, CSS and JavaScript, with no framework. All the words live in one file, and each drawing lives in a small file of its own. The live demo is a real BART sampler that runs in your browser.

![The How BART works section, with a fitted line, an uncertainty band and a slider for the number of trees](/making-of/site-demo.jpg "The BART demo, fitting simulated data as you watch.")

Every change is checked by automated tests. They open each section at five screen sizes, click through the site and look for text that overflows or overlaps.

## A tool to keep it current

A CV changes, so I wanted to edit the site myself. We mocked up three editors, again with real content.

![An editor where you type directly on the page](/making-of/editor-page.jpg "Edit on the page.")
![An editor with a list of sections, a form and a live preview](/making-of/editor-side.jpg "Side by side.")
![An editor built around a diagram of the site's tree](/making-of/editor-tree.jpg "Grow the tree.")

I chose side by side. It runs only on my computer. I edit text on the left, see the site on a computer and a phone on the right, and publish with one button that I can undo.

![The finished editor, with the section list, a form for the home page and two live previews](/making-of/editor-final.jpg "The editor I use now.")

When I want a drawing to change, I can describe it and an agent draws a new version. The agent can only reply with a drawing. Each try is checked to be safe and repeatable before I see it, and nothing changes until I choose to use it.

## One more thing

Readers of the oblique BART paper may find that the page agrees with them. [Back to the site](/)
