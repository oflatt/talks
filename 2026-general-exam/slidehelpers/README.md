# Copyable slide helpers

Copy this entire `slidehelpers/` folder into a new talk directory. It contains
the helpers, the Eggcc typography/page preset, the animation code, the vendored
drawing runtime, and the bundled fonts. All local module dependencies stay
inside this folder. Each talk keeps its own copy.

For a ready-to-edit two-slide deck, copy Eggcc's `starter.rhm` next to the folder
as `talk.rhm`. Alternatively, create a small talk like this:

```rhombus
#lang rhombus
import:
  "slidehelpers/deckstyle.rhm" open
  "slidehelpers/main.rhm" open

export:
  all_slides
  slide_width
  slide_height

fun first_slide():
  def message = make_bubble(prose([["One idea at a time.", #'bold]]))
  reveal(titled("A new talk"), put(blank_slide, message, 160.0, 300.0))

def all_slides = [first_slide]

module main:
  import: "slidehelpers/glide/show.rhm" open
  set_slide_numbers(#true)
  set_transitions(#'down)
  show_slides(all_slides, ~width: slide_width, ~height: slide_height)
```

Run it with `racket talk.rhm`. The external requirements are the Rhombus
distribution (tested with the 2026-10-12 snapshot, Racket 9.3.0.10 / Rhombus
1.1.0.2) and Times New Roman or Tinos for the math face. PDF export is
`racket talk.rhm --pdf -o talk.pdf`; no extra package is needed.

PT Mono and Nimbus Sans are in `fonts/`. The preset locates them relative to
its own module, even when the talk is launched from another directory. On
Windows, install those font files first.

| Module | Use |
|---|---|
| `main.rhm` | Bubbles, arrows, callouts, outlines, placement and reveals |
| `deckstyle.rhm` | Fonts, prose/code/math text, titles and the 1920 × 1080 page |
| `write.rhm` | Write, pop, fade, unwrite and other arrival primitives |
| `magicmove.rhm` | Keyed `Frame` scenes and animated moves between them |
| `glide/show.rhm` | Presentation viewer, transitions and slide numbering |

Edit `deckstyle.rhm` for your talk's fonts, dimensions and title position;
edit `style.rhm` for bubble colors and borders. The other drawing modules are
implementations re-exported by `main.rhm`.

The defaults follow Eggcc: 24-pixel bubble padding, 4-pixel connector strokes
and clearance, top-left layer reveals, fading code frames, and popping bubble
contents. `titled` needs only a title string. Shapes and prose carry arrival
metadata, so `reveal` plays each part's chosen arrival.

For build and regression commands, also copy Eggcc's `Makefile`, `snapshot.rhm`
and `verify.rhm` next to your new `talk.rhm`. These are optional deck tools;
they are not dependencies of the helpers.
