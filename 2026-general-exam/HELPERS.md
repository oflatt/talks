# Building a talk with these helpers

The deck is a Rhombus program: every slide is a `pict` that animates, shown by
`show_slides` in `slidehelpers/glide/show.rhm`. This is the vocabulary the slides are written in, and
the few facts about the show that the vocabulary rests on. Files: `slidehelpers/deckstyle.rhm`
(the reusable page, faces and prose), `theme.rhm` (Eggcc sections and artwork),
`palette.rhm` (Eggcc graph meanings), `slidehelpers/main.rhm` (the public entry point
for bubbles, arrows, outlines and layout),
`slidehelpers/write.rhm` + `slidehelpers/ink.rhm` (how things arrive),
`slidehelpers/magicmove.rhm` (presses over keyed
scenes), `egraph.rhm` (nodes, classes, edges).

## 1. Presses, pages and the show

A pict's **epochs are the presses**. Epoch 0 is what the slide opens on; each later
epoch plays on a press and its end is where the slide rests. `pc.switch(a, b, c)`
concatenates epochs; `pc.switch(..., ~join: #'splice)` merges the epochs it joins
into one press (extents add) -- how four small moves become one gesture.

Things the show (glide `staged.rhm`) does for you, so do not code around them:

- **A still followed by an animation that starts on it is one page.** Slideshow
  would page both; glide splices the still away. Open a slide on `Frame()` or a
  bare canvas and write everything on presses -- the common pattern.
- **A slide whose last epoch animates is held** for one more press, so its last
  picture is seen at rest. Do not add your own `sustain`.
- **Hand-overs are cuts.** If a slide comes to rest on the picture the next slide
  opens with, glide drops the hold, cuts to the next slide, and the closing
  animation is the press that moves on. The dividers and the workflow → big-space
  handoff work this way; nothing is declared. "The same picture" is a pixel
  compare (`looks_same` in `slidehelpers/glide/staged.rhm`, colour bytes of every eighth
  pixel, a budget of 24), so the next slide's first frame must draw the shared
  ink *once* -- a copy laid over it, or a mark, is a difference and costs the cut.
- **Pans** otherwise: `set_transitions(#'down)` in `talk.rhm`; a slide asks for its
  own with `p.epoch_set_metadata(0, p.epoch_metadata(0) ++ { #'transition: #'right })`
  (`#'left`, `#'up`, `#'down`, `#'none`). A page travels the whole page to be gone:
  the client area slideshow assembles a slide in, and the margin round it, which a
  slide shown by `show_slides` draws into too (`pan_transition` in `staged.rhm`).
  Moved by the client's size alone, the page coming on hides the foot of the one
  leaving from the pan's first frame, which shows on a page with ink at its foot.
- **A slide is the size of the page, exactly, and nothing is drawn past it.** A
  pict `put` partly off the page grows the slide's bounding box, and a bigger slide
  is centred a little off the others. Keep the canvas's box with `.refocus(canvas)`
  (`title_page` in `exam_title.rhm`, whose logo hangs over the edge). Ink past the
  edge is cut by the screen, and a pan carries what is left of it over the page
  beside. Neither is left to the eye: `make check` fails on both, in any frame
  (section 10), and the show says so on stderr when it is handed a slide of another
  size (`fit` in `slidehelpers/glide/show.rhm`).
- `racket talk.rhm --skip 20` starts at slide 21 without building the twenty
  before; `make`, `make show SKIP=20`, `make frames`, `make check` (below).

## 2. A slide

```rhombus
fun slide_thing():
  def page = titled("Case Study: eggcc")   // white page + title
  def bubble = put(blank_slide, make_bubble(prose([["Questions?", #'bold]])), 1280.0, 130.0)
  reveal(page, bubble)                    // one press, using the bubble's arrival
```

- Coordinates are the slide's, 1920 × 1080. `put(base, p, x, y)` places a pict by
  its top-left; `blank_slide` is a transparent layer that size; `page_canvas()` a
  white one; `title_text(s)`, `title_x`, `title_y` are the title on its own and
  where `titled` puts it.
- `reveal(base, extra)` adds one press that brings `extra` on the way it wants to
  arrive (section 3). `staged(canvas, [layer, ...])` chains those, a press a layer.
  Several things in one press, one after another and overlapping -- a grid of logos
  -- is one layer with all of them on it: `write` staggers a layer's parts in the
  order they were put down (slide_2 in `opening.rhm`).
  Layers align at the top-left by default, with the base's bounds retained;
  `~horiz`/`~vert` can request another alignment. `fade_in` remains an alias.
- `titled(title)` needs only the title. `~at: [x, y]` positions its ink directly.
  The old `~box`/`~nudge` coordinate convention still works; `~tag` is accepted
  for old sources but has never changed the returned pict.
- Anything from the runtime in `slidehelpers/glide/` (`slide_canvas`, `image_pict`, `textbox`) is a Racket
  pict; `as_pict` crosses it over. `pc.animate(~extent: secs, fun (t): ...)` is a
  hand-rolled press; keep `~bend: fun (x): x` when you time things inside it.
- A camera move is such a press: draw the picture scaled by `s` about a point, a
  scene point `q` landing at `(q - c) * s + c'`, and put anything that travels through
  the same transform (`slide_40`'s way into the e-graph in `workflow.rhm`). Keep the
  frame's box the slide's -- `put(...).refocus(page)` after each placement, `.clip()`
  at the end -- since a thing placed part way off the slide grows the box.
- A hand-rolled press can play magic presses inside it: `magic_press(...)` is a
  one-epoch pict, so `press.snapshot(0, u)` is its picture at `u`, and a run of them
  sampled in turn comes on in the order you chose rather than the order a frame's map
  holds its keys (the three steps landing at the end of `slide_40`'s zoom). Two slides
  that must draw one picture the same -- so the show cuts between them -- share it
  from a module of its own (`steps.rhm`).

## 3. How things arrive

Every piece of text or shape carries an *arrival*, and `write(p)` plays a pict's
parts in tree order, each its own way, overlapping. Three arrivals:

| arrival | for | how |
|---|---|---|
| `#'write` | sentences in bubbles, equations, e-node labels, rules | traced letter by letter, shells outlined then filled |
| `#'pop` | big short labels (captions over a picture, stage names, code lines) | grows in from below with a small overshoot |
| `#'fade` | titles, the box round a block of code | fades where it stands |

- `prose_text(s, ~size, ~bold, ~italic, ~color, ~arrive)`, `code_text(...)`,
  `math_text(...)`: all deck text goes through these. `prose([["bold", #'bold], [" plain", #'plain]])`
  and `prose_stack(rows)` set a bubble's sentence. `frame_box(w, h)` fades by
  default; `~arrive: #'write` traces it. `~radius` is pixels, or a fraction of the
  shorter side when negative; `~rounded` still accepts legacy OOXML units.
- Any pict can be tagged: `popped(p)`, `faded(p)`, `already(p)` (a copy laid over
  ink that is already there -- it is simply present at the end of the press, not
  redrawn), `remains(p)` (what a moving copy leaves behind -- present from the
  press's first instant; launder it if it is built from the picts that are moving,
  or the edges' `Find` sees them twice). Shapes: `written_shape(path, ~width, ~height, ~fill, ~line, ...)`,
  `written_stroke(path, ~pen)`; `rounded_path(w, h, r)`. Outlines are traced at a
  hand's pace -- quick along straights, slow round corners -- letters at a constant one.
- Pace lives in `write.rhm`: `write_pace` (0.5 s per unit of weight), `unwrite_pace`
  (an unwrite takes half a write), `write_span` (past it a picture's parts start
  closer together instead of taking longer, so nothing writes for more than ~2 s).
  A press that writes takes what its writing asks for; `extent_for(writer(p).total)`
  is that number if you need it for your own `animate`.
- `unwrite(p)`, `rewrite_between(a, b)` (unwrite then write when the words differ),
  `writer(p).frame(n)` for driving a write by hand -- as the update slide swaps two
  bubbles under a `magic_move`.

## 4. Bubbles and arrows

- `make_bubble(~color, ~padding, ~width, ~height, child, ...)`: pale fill,
  saturated border, 24-pixel padding; written, the shell is traced and filled and then the words pop
  in. `~text: #'write` writes the words out instead, for a bubble whose words are
  the point; `callout`, `multi_callout` and `make_arrow` take the same keyword.
  `make_arrow(...)` the same as a fat arrow; `make_gear(~size, ~teeth)`.
- `callout(~on, ~at: Find, ~spike: #'n/#'s/#'e/#'w, content)` pins a bubble to a
  point. `multi_callout(~on, ~at: [targets], ~place: marker, content)` reaches
  several targets from one body, each spike leaving the side that faces its target.
  `bubble_at(node, ~spot: [x, y], ~body: [bx, by], ~color, ~content)` is the
  slide-sized form for magic frames: the body's corner goes at `~body`, the spike
  finds the node at `~spot`. It defaults to blue and 18-pixel padding, accepts
  `~also: [[pict, [x, y]], ...]`, and forwards options such as `~text` and `~padding`.
  `callout_at(canvas, node, ...)` does the same on a canvas of any size, with
  laundered ghost targets so the layer does not draw the nodes twice.
- `arrow(~on, from, to, ~color, ~line_width, ~gap, ~shift, ~line_style, ~label, ~from_at, ~to_at)`
  joins two picts already placed on `~on`, with a black 4-pixel line and 4-pixel
  clearance at each end, border to border along the line of
  centres, aiming at rounded corners when the node carries `#'corner` metadata
  (`graph_node` does). `arrows(~on, [[a, b], ...])`. `arrow_morph(~on, ~t, ...)`
  draws one arrow becoming another -- a rule's pointer becoming the node's edge.
  An edge spec in a magic frame draws itself; an arrow that is a pict of its own
  (an annotation beside the picture) is `drawn_arrow(~on, from, to, ...)`, which
  `write` then draws from the tail with the head at the nib.
- Colours: `talk_blue`, `talk_light_blue`, `talk_green`, `talk_red`, `pale(c)`;
  the state parts of a graph are `keynote_blue` from Eggcc's `palette.rhm`.

The defaults follow the actual Eggcc calls: most ordinary bubbles requested
24-pixel padding, the graph connectors repeatedly requested width/clearance 4,
every layer reveal selected top-left alignment, and every code frame selected a
fade. The few roomier bubbles now explicitly request 30-pixel padding; touching
connectors explicitly request `~gap: 0`. Text still writes by default, while
bubble contents pop by default: these are different roles, and Eggcc uses both.
Unused compact `callout` and labelled `make_arrow` retain their 14- and 20-pixel
padding defaults rather than inferring a style from absent callers.

## 5. Presses over a scene: magic frames

For a picture of boxes and arrows, describe each press's *scene* and let
`magic_slide` work out the motion:

```rhombus
Frame(~picts: { key: [pict, x, y] or [pict, x, y, band] }, ~edges: [[kind, from_key, to_key], ...])
magic_slide(page, [Frame(), frame_1, frame_2, ...], ~wire: my_wire, ~edge_band: band_wires,
            ~extent: 1.0, ~extent_of: fun (i): if i in quick | 0.4 | 1.0,
            ~press_of: fun (i): i == 3 && a_press_built_by_hand)
```

`~press_of` swaps one press for a picture of your own, by the index of the frame it
lands on; it has to start on the frame before and end on that frame, which
`make check` holds it to (`JUMP`). `in_turn(press, press, ...)` plays presses as
one, each after the one before.

- A key in both frames is *the same thing*: it moves from the one place to the
  other. Drawn differently in the two, it cross-fades in place (a node turning
  green) -- unless its words changed, when it unwrites and rewrites, or it is a
  bubble of the same kind, when the shell stays and the words are reworded. A key
  only the new frame has arrives its own way (section 3); a key only the old one
  has fades. `looks_same` stops a scene rebuilt per press from redrawing what did
  not change, but build a pict once and reuse it where you can.
- `band` orders drawing: `band_below` (class regions) < `band_nodes` (0) <
  `band_wires` < `band_point` < `band_chip` < `band_callout` < `band_flight`
  (from `theme.rhm`). Two things in one band have no order between them.
- Edges are specs, not picts. `~wire: fun (layer, specs, at): ...` is called every
  frame with ghosts of every pict where it is now and the picts by key, and draws
  the specs it is for -- `chain_wire(layer, at, [[from, to]], ~color, ~line_width)`
  is the usual body. Shared edges are solid; an edge only one frame has draws
  itself (new) or fades (gone); `[#'morph, gone, new, t]` is a pointer becoming an
  edge, or one edge changing: a gone and a new spec of the same kind between the
  same two keys with a *number* after them (`[#'op_shift, from, to, 0.0]` becoming
  `[..., -24.0]`) are handed to the wire as one morph, so an arrow that steps aside
  slides rather than redraws. A spec with a colour after the keys is not paired.
  `~under_wire`/`~under_band` is a second edge layer under the
  picture; `~stage: fun (blank, a, b, t)` a layer that changes shape as the press runs.
- `chain_press(page, a, b)` is one press on its own, for a slide that opens some
  other way and carries on with frames; splice presses with `pc.switch(..., ~join: #'splice)`.

## 6. E-graphs

- `graph_node(~width, ~height, ~adj, ~line, ~line_width, ~fill, ~label: node_label("v", ~sub: "1"))`;
  fills `node_white`, `node_green` (picked), `node_fork` (picked twice), `node_match`
  (gold, just matched); `stateful_hex` for the blue border of a stateful node.
- `eclass_region(from_mid, to_mid, ~dash: value_class | state_class)` returns
  `[pict, x, y]` for a frame key: a grey tube with a dashed equality down it.
  `eclass_tube` is the tube itself, `eq_line` just the dashed line (what a rule's
  `→` turns into). `node_middle(node, x, y)`.
- `walk_arrow()` is the pointer an extraction walk moves down a graph;
  `gold_chip(p)` / `chip_at(...)` mark a rule variable as bound.

## 7. Sections

`sections` in `theme.rhm` names them. `divider(k, ~shots: section_shots, ~next: title)`
is the outline slide: the list writes itself the first time and flies down out of
the header after that; its second press puts the list away into the header **and
writes the next slide's title** (pass that slide's exported title constant). Wrap
each content slide in `in_section(k, slide)` for the header bar. The eggcc deck's
`shots.rhm` cut a keepsake out of one slide per section with `crop_pict`; this deck
passes no `~shots`.

The reusable `outline_to_header` and `section_header` accept `~font` and
`~palette` (a nonempty list of colors). Both capture the font for animation,
and both must receive the same options for a seamless handoff. The first
section defaults to an introduction; later sections unfold from the header.
The spine creates one shared bar per gap, with no fixed section-count limit.
Long outlines still need a canvas tall enough for their 172-pixel rows.

## 8. Charts and data

Draw with `pc.dc(fun (dc, dx, dy): ...)` and a knob per series (`perf_chart(~ours: t)`),
then `pc.animate(~extent: 1.2, fun (t): scene(t))` per press. Numbers come from
`plotdata.rhm`, which reads `profile.json` verbatim -- a copy of eggcc's
`eggcc-submission-combined.json`; re-running the benchmarks is a file copy.

## 9. Packaging

Copy the entire `slidehelpers/` folder into the new talk directory. It contains
all reusable code, the vendored runtime and the bundled fonts; its modules have
no local dependencies outside the folder. Each talk keeps its own copy.

Copy `starter.rhm` beside that folder as `talk.rhm` for a ready-to-edit example.
The [folder's README](slidehelpers/README.md) also includes a minimal entry point.
The new talk imports `slidehelpers/deckstyle.rhm` for the page and typography,
and `slidehelpers/main.rhm` for drawing and layout.

Optionally copy `Makefile`, `snapshot.rhm` and `verify.rhm` for building and
checking the deck. Keep `starter.rhm` and `helpers-test.rhm` too if you want the
`make starter` and `make test` targets.

`make starter` runs the two-slide example here. Edit
`slidehelpers/deckstyle.rhm` for fonts, dimensions and title placement, and
`slidehelpers/style.rhm` for bubble colors and borders. Add section names and
content in a new `theme.rhm` as needed. Eggcc's `palette.rhm`, `theme.rhm`,
`egraph.rhm` and slide files are specific to this deck.

The drawing runtime is in `slidehelpers/glide/`: what was the `glide-pptx`
package, cut down to the modules this deck imports. The external requirements
are a Rhombus snapshot and the fonts listed in
[README.md](README.md). Bundled fonts are resolved relative to
`slidehelpers/deckstyle.rhm`, independently of the working directory.

## 10. Checking a change

The helper cleanup was checked against commit `9e51474` on the 2026-10-12
Rhombus snapshot: all 22 slides, 198 epochs, and 16,054 full-resolution frame
samples matched exactly, including the runtime's playback samples. ARGB hashes,
frame bounds, transition metadata and epoch extents were identical. `make check`
reported no dead presses; the helper tests and an isolated copy of the starter
also passed. These comparisons used the same runtime and fonts on both sides.
The move into `slidehelpers/` passed the same 16,054-frame comparison. A copied
folder and starter also rendered identically when launched from another working
directory, with no Eggcc content modules present.

- `make frames` writes every animated epoch at 0%, 25%, 50%, 75% and 100%,
  including epoch 0, and every still once. `FRAMES=/tmp/before` selects the
  directory. Each run also writes `manifest.tsv` with frame dimensions, SHA-256
  hashes of the actual ARGB pixels, slide transition metadata and exact epoch
  extents. Compare the manifests, not PNG compression or file timestamps.
- For a strict refactor comparison, run the following before and after in the
  same font/runtime environment, changing `FRAMES` to `/tmp/after` on the second
  run, then `diff -u /tmp/before/manifest.tsv /tmp/after/manifest.tsv`:

  ```sh
  SNAPSHOT_SCALE=1 SNAPSHOT_FPS=60 SNAPSHOT_HASH_ONLY=1 make frames FRAMES=/tmp/before
  ```

  This hashes full-resolution frames every 1/60 second, both endpoints, and
  every exact playback sample of the pinned Rhombus slideshow (20 steps per
  second, rounded per epoch). It records the timing and bounds too. Finite
  sampling does not prove equality at every real-valued animation time.
  Omit `SNAPSHOT_HASH_ONLY` to retain PNGs. Optional one-based inclusive bounds
  `SNAPSHOT_FROM`/`SNAPSHOT_TO` and `SNAPSHOT_EPOCH_FROM`/`SNAPSHOT_EPOCH_TO`
  restrict a run to particular slides/epochs, useful for inspecting differences
  or running independent render batches. Filenames use zero-based indices.
- `make test` checks helper defaults, outline font capture, long outlines, old
  coordinate compatibility, and the starter's rendered frames.
- `make check` (`verify.rhm`) lists each slide's press durations, then how the show
  gets from each slide to the next, and **fails** (exit status 1) if anything is
  wrong. It needs a display, as the deck itself does: `xvfb-run -a make check`
  where there is none. It takes about a minute and a half. What it looks for:

  | line | what is wrong |
  | --- | --- |
  | `DEAD PRESS` | a press that changes nothing: five frames of it, all alike |
  | `EMPTY OPENING` | a slide that comes to rest on an empty page |
  | `NOT THE PAGE` | a frame that is not 1920 x 1080, which the show would centre off its place |
  | `OFF THE PAGE` | ink past the edge of the page in any frame, at rest or on its way |
  | `CUT OFF` | ink a slide loses off its top to `lifted`, which cuts what it moves past the edge |
  | `JUMP` | a press that starts on a different picture from the one before it ended on |
  | `BAD PAN` | a pan in which the two pages are not whole and side by side all the way across |
  | `SAME PICTURE` | a pan between two pictures that are the same, where a hand-over was meant |

  Every press is looked at five times -- start, end, and three between -- on a
  page drawn at a fifth of its size with 400 units of nothing round it; ink that
  lands there is past the page. That sees anything more than about three units
  over an edge. The turns are found by walking the deck as the show does, with
  `rehearse` in `staged.rhm`: the same code that decides for the show whether a
  slide is cut to or panned to, with `slide` swapped for something that keeps the
  page instead of showing it. A pan is then drawn with the show's own `pan_frame`
  at five places and held against the two pages drawn alone at those places.
  `make frames` never draws a pan, so this is the only thing that does.

  Each of these has been seen to fire. Carrying pages the client area's distance
  instead of the screen's (the bug that cut the title's logo) is a `BAD PAN` on
  every turn; a title page three units too tall is `NOT THE PAGE`; a square hung
  three units off the foot of a page is `OFF THE PAGE`; lifting the update story
  330 instead of 90 is `CUT OFF`; and with hand-overs switched off every divider is
  a `SAME PICTURE`. `JUMP` found two things as soon as it existed: the flying
  copies on the first example, which made their words bolder for the first frame
  of a press, and two overlapping colours in the architecture figure changing
  which was on top.
- Build one slide in a script: `import: file("talk.rhm") open` gives `all_slides`
  and every `slide_*`; slideshow owns the command line, so pass choices through the
  environment, not arguments.

## 11. Additions for the general exam deck

This copy of the helpers has a few things the eggcc deck's does not.

- **Slides without titles.** `show_titles` (in `slidehelpers/deckstyle.rhm`) is a
  parameter read when a slide is built; with it off, `title_text` is a ghost of
  itself, which keeps its place and draws nothing. `untitled(mk)` builds a slide
  that way and `lifted(p, dy)` moves a finished slide up into the room the title
  left, cutting off what goes over the top -- the slide's own white page, and any
  ink there with it, which `make check` builds the slide uncut to look for
  (`cut_to_page`). `reused(mk, ~lift: dy)` in `talk.rhm` does both, for an eggcc
  slide shown in this deck's own running order. A slide that swapped its title on a press of
  its own has to drop that press when titles are off (`slide_update_story`).
- **A divider that writes the next slide's first picture.** `divider(k, ~opens: mk)`
  takes a function building that picture as a transparent layer the size of the
  page. The press that puts the outline away writes it, and the show cuts to the
  slide. The layer has to be the picture the slide's epoch 0 draws, from the same
  picts (`pipeline_opening_layer` in `pipeline.rhm`; `update_code_layer` in
  `updates.rhm`, for the story opened with `slide_update_story(~opened: #true)`).
- **No slide rests on an empty page.** A slide with a title opens on its title. One
  without opens on nothing, and the press that turns to it would show a white page.
  `drawn_in(mk)` (in `slidehelpers/deckstyle.rhm`) moves the slide's first press out
  in front of epoch 0, where the show plays it on the press that lands on the slide
  (`~lead_in:`, `arrive` in `slidehelpers/glide/staged.rhm`): the page pans in and
  then draws. Wrap the outermost function -- `drawn_in(in_section(k, slide))` -- and
  the dividers too, whose outline is then written, or comes down out of the header,
  as the page turns. `make check` says `arrives in ...` for such a slide and flags
  any slide that still comes to rest on an empty page (`EMPTY OPENING`);
  `make frames` renders the arrival as epoch -1. The slide a rehearsal starts on
  (`make show SKIP=n`) is shown already drawn: nothing lands on it, so its arrival
  is not played (`opens_show` in `staged.rhm`).
- **Outline tags.** `outline_to_header(..., ~tags: [...])` puts a small grey note
  after each label in the list. The header strip keeps the label alone.
- **Program notation.** `egg(string)` in `eggmath.rhm` sets a line of an egglog
  program in the paper's notation, a pict per token: keywords in the sans face,
  constructors in the code face, pattern variables in italic. Tokens write at a
  fraction of a word's pace (`token_pace`), so a line takes about a second.
- **One pict, one place.** An edge finds its endpoints by pict, so two frame keys
  must not share one (`Find.in: pict location is ambiguous`). Build a pict per key,
  once, at module level, so that a key also keeps its pict from press to press.
- **Data flows down the page.** In every graph of terms in this deck a term's
  operands are above it and its arrows point up at them. No arrow points down, and
  none sideways. The leaves are the top row and the whole program is at the foot.
  A dashed line between two equal terms goes wherever the two happen to be, since
  equality is not a dependency. A term that stands for an equality -- an `Eq` or a
  `UF` -- is a term like any other, under the two it relates. The rule is stated
  at the top of "the graph" in `intro_example.rhm`, whose `layout` the later
  slides share. With operands above, a term and something equal to it can be
  levels apart, and no layout keeps every line clear of every other; the layout
  there says which lines cross and why those.
- **A graph has one layout for the whole slide.** A node lands in the place it
  keeps, with a place waiting for every node a later press adds. Nothing is
  rearranged on a press that is about something else.
- **Pieces of a program becoming a graph** (`intro_example.rhm`). `egg_segs` sets
  a line in named pieces and `egg_seg_at` says where a piece stands, so a press can
  send a copy of it somewhere. `fly_press(page, a, b, flights, ~merges:)` is the
  press that inserts a term, drawn by hand the way the eggcc talk's first example
  is: a copy of each piece leaves its line and the node it becomes comes up round
  it once the pieces have drawn apart. The arrows are drawn in the first moments
  of the press, between the pieces where they then are or from a piece to a node
  already standing, and go over with them; what an arrow is aimed at is a box
  round the piece that grows from the piece's size to the node's. `~merges` is
  pieces that end up as a node already there -- the term's three 2s are one node
  -- which fly to it and are gone on arrival. Bubbles are drawn over the pieces
  in flight. `union_press` is the ordinary press with a copy of the rule's
  `⇒` laid over it, going to where the dashed line is being drawn and fading
  as it arrives; `~over` bows its path to whichever side is clear. Both sample
  the two frames themselves, so check them with
  `SNAPSHOT_FPS=10 SNAPSHOT_EPOCH_FROM=k SNAPSHOT_EPOCH_TO=k make frames`.
- **A node that changes only its fill is one box changing colour.** `graph_node`
  records how to draw itself in another fill (`refill` in its metadata), and a
  press draws the one box part-way between the two fills. Two boxes, the new one
  fading in over the old, drew the border's soft edge twice and it snapped back
  on the last frame: a flash round the node. Both drawings have to share their
  label, which `node_label` sees to by answering one picture per text and size.
- **What a rule matched is filled in before the rule acts.** A press of its own
  moves the bar to the rule and fills the matched term or terms in the graph
  (`term_node(..., ~matched: #true)`, `running(..., ~matched: [...])`); the next
  press builds what the rule builds. For a rule that matches through an equality
  the term on the far side of the dashed line is filled in too.
- **A rule is one line, and `⇒` means "rewrites to".** The notation is
  arithmetic's: operators are infix (`*`, `/`, `<<`, which are also the nodes'
  labels) and no `union` is written (`x * 2 ⇒ x << 1`); the two rules have a
  line's room between them. `⇒` is only for a rule that unions. A rule that does
  not -- the lowered rules and the maintenance rules in `lowering.rhm` -- is set
  as an inference rule: premises, a line (`rule_line`), and the conclusion under
  it, all left-aligned. The term the program starts from is at the top level, on
  one line. `intro_example.rhm`, `lowering.rhm` and `lean.rhm` each set the
  program at their own size.
- **A piece of a line set on its own** -- a `⇒`, a closing `;` -- is only as tall
  as its own face, and stands too high at the line's top. `drop_of(piece)` in
  `lowering.rhm` is how far down it goes to stand on the line's baseline;
  `egg_segs` answers the same thing for a line cut into named pieces.
- **The code face is asked for in whole points** (`code_size` in `eggmath.rhm`).
  Text is measured at the nearest whole point and drawn at the size asked for.
  Where the nearest point is the one above, a word in the code face is drawn
  narrower than its box and what follows stands off: `ProofTrace (` at 32 pixels.
  That is at the size a 1080p screen shows the deck; drawn at half size, as
  `make frames` draws it, letters are set on a coarser grid and some of the gap is
  back, which is the renderer and not the slide.
- **Things that overlap need a band each.** Two picts in one band have no order
  between them: on the press that brings the second on it may be drawn under the
  first, and at rest over it. The two colours in a box of the architecture figure
  did that (`band_fill`, `band_fill_over`). `make check` reports it as a `JUMP`.
- **A press that does two things does them in turn.** A press of the ordinary kind
  moves, fades and writes everything at once, which is wrong when a thing arrives
  where another is leaving. Give it a frame for half way and play two presses as
  one: `in_turn(press(a, mid), press(mid, b))` (`slidehelpers/magicmove.rhm`). In
  `architecture.rhm` the slotted pass moves up before the congruence pass is
  written into the room it left, and the figure is let go of before the passes
  cross the page. In `lowering.rhm` the second rule's query grows a line
  (`second_rule`): the lines under it go down a row, then the query is written,
  then the union becomes a link -- as one press the new line came up in the row
  the `⇒` line was still leaving, and the two were printed over each other.
- **A program beside its graph is two columns, and neither moves**
  (`lowering.rhm`). The program is as wide as its widest line and no wider: a
  long query wraps, and the word saying which maintenance rule is which is over
  the rule rather than beside it. The bar behind the running line is the width of
  that column. The graph is the one of the slide before put through `graph_at`,
  which is `spread` and `between` from `eq_terms.rhm` at a smaller scale, so that
  the two slides show one shape.
- **A program edited in steps** (`example_program.rhm`). Every piece that moves
  on its own -- a call, a variable's name, the `n = ` that a hoisted expression
  leaves behind -- is a pict of its own at a column of the code grid (`at(col,
  line)`), so a press can rename one variable or lift one expression and leave
  the rest of the line where it is. The size is a whole point with a whole
  number of pixels to a letter (`code_px`), or pieces set side by side show gaps.
  The copy is drawn coming down from over the original (`coming_down`), and the
  hoist is drawn by hand too (`going_up`): the lines open, the two sums rise and
  go across into one.
- **The slide number is there as the slide arrives.** `numbered` in
  `slidehelpers/glide/show.rhm` lays the number over the slide; a still laid over
  a pict that has an arrival is not in the arrival unless it is given that epoch
  too (`.sustain(1).time_pad(~before: -1)`), and without it the number popped in
  once the page had drawn.
- **A thing that changes size is drawn once, at the size it has got to.** Two
  frames that hold a large program and a small one cross-fade them, and every
  line is there twice for the length of the press. `aside` in `eq_terms.rhm`
  draws the one program scaled; `answering` in `pipeline.rhm` builds the one
  bubble wider on every frame, and its words do not move. Either is an
  `animate` whose first and last pictures are the two frames, which `make check`
  holds it to (`JUMP`).
- **A node whose name changes is two pieces**, its box and its name, each one
  pict for the whole slide (`eq_nodes` in `eq_terms.rhm`). As one pict, a press
  that renames it unwrites the whole node and writes it again.
