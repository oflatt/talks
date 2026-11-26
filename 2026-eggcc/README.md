# build instructions

- Install Rhombus from a nightly snapshot:
  https://users.cs.utah.edu/plt/rhombus-snapshots/ (the deck was last run on
  the 2026-10-12 snapshot, Racket v9.3.0.10 / Rhombus v1.1.0.2). Put the
  install's `bin` (on Windows, the install folder itself) on `PATH`.
- `raco pkg install --auto slideshow-exe`, for `raco slideshow` (the Rhombus
  distribution ships `slideshow-lib` but not the command).
- Fonts: the deck is set in PT Mono, Helvetica Neue (or Nimbus Sans where that
  is not installed) and Times New Roman (or Tinos). PT Mono and Nimbus Sans are
  in `slidehelpers/fonts/`; on Mac and Linux they load from there, on Windows install them
  (right-click, Install) first. Install Times New Roman or Tinos separately for
  the math face. The deck checks that these fonts resolve before rendering.
- `make` builds `talk.pdf`; `make show` (or `rhombus talk.rhm`) runs the talk.

The deck needs nothing else: the drawing runtime it was written against,
formerly the `glide-pptx` package, is vendored in `slidehelpers/glide/`.

The reusable code and bundled assets live in [slidehelpers/](slidehelpers/README.md).
Copy that one folder into a new talk, then copy `starter.rhm` beside it as
`talk.rhm` for a ready-to-edit example. Its main drawing API is
`slidehelpers/main.rhm`; `slidehelpers/deckstyle.rhm` supplies the Eggcc fonts,
typography, page and titles. `theme.rhm` and `palette.rhm` contain this talk's
sections, artwork and graph meanings. `make starter` runs the example here.
See [HELPERS.md](HELPERS.md) for the API defaults and animation conventions.

`make test` checks helper behavior. `make check` checks the deck's presses.
For full-resolution visual regression, use
`SNAPSHOT_SCALE=1 SNAPSHOT_FPS=60 SNAPSHOT_HASH_ONLY=1 make frames FRAMES=/tmp/before`,
repeat into `/tmp/after`, and compare their `manifest.tsv` files. This checks
pixels, bounds and timing, including exact playback samples of the pinned
runtime. On a headless Linux machine, prefix the command with `xvfb-run -a`
(after the environment assignments).
