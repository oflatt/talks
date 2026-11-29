# E-Graphs for Everything

Slides for Oliver Flatt's Ph.D. general exam (December 1, 2026). The outline they
follow, with the audio notes, is [slide-descriptions.md](slide-descriptions.md).

The folder is standalone: it carries its own copy of the `slidehelpers/` library
and of the eggcc talk's slides, which the first section and the backup reuse.

## Build

- Install Rhombus from a nightly snapshot:
  https://users.cs.utah.edu/plt/rhombus-snapshots/ (the deck was last run on
  the 2026-10-12 snapshot, Racket v9.3.0.10 / Rhombus v1.1.0.2). Put the
  install's `bin` on `PATH`.
- Fonts: PT Mono, Nimbus Sans and Times New Roman (or Tinos). PT Mono and
  Nimbus Sans are in `slidehelpers/fonts/` and load from there on every
  platform; nothing needs installing. On Windows and the Mac that only works
  when the deck is run as a module (`racket talk.rhm`, `rhombus talk.rhm`,
  `make`) -- under `raco slideshow talk.rhm` slideshow loads first and only
  installed fonts are seen. The Mac path has not been run on a Mac yet; if
  the deck refuses to start there, install the four Nimbus Sans files with
  Font Book. (All of this is a stand-in for `add-font-file!` in racket/draw.)

| Command | Does |
|---|---|
| `make show` | runs the talk (`racket talk.rhm`) |
| `make show SKIP=20` | runs it from slide 21 |
| `make` | builds `talk.pdf`, one page per press |
| `make check` | lists every press's duration and how the show gets from each slide to the next; fails on a press that changes nothing, a slide that opens on an empty page, a frame that is not the page's size or draws past it, a press that starts on a different picture from the last, and a pan that does not show the two pages whole (see `HELPERS.md`, section 10) |
| `make frames` | renders every press to `frames/` as PNGs |
| `make test` | checks the helper library |

On a headless Linux machine, prefix a command with `xvfb-run -a`.
[HELPERS.md](HELPERS.md) says how the slides are built.

## Running order

`talk.rhm` is the running order and nothing else. The slides, in order:

| Slide | File |
|---|---|
| Title; the same picture at the end with "Questions?" | `exam_title.rhm` |
| The running example: an egglog program and its e-graph | `intro_example.rhm` |
| E-graphs in practice, and what each tool needs | `practice.rhm` |
| One program that needs every extension | `example_program.rhm` |
| The thesis statement | `thesis.rhm` |
| Outline | `divider` in `theme.rhm` |
| The `update` example, the effectful pipeline, two plots (from eggcc) | `updates.rhm`, `workflow.rhm`, `results.rhm` |
| The ideal pipeline; later, "who checks the checker?" | `pipeline.rhm` |
| E-graph landscape in 2025 | `landscape.rhm` |
| Two architectures, then the languages between the passes | `architecture.rhm` |
| Equality edges as `Eq` terms, then `UF` terms | `eq_terms.rhm` |
| The congruence pass: lowering, running, proof traces | `lowering.rhm` |
| Rules as Lean theorems | `lean.rhm` |
| Candidate case studies | `cases.rhm` |
| Timeline | `timeline.rhm` |
| Backup: the eggcc talk, whole | `backup_slides` in `talk.rhm` |

`eggmath.rhm` sets the paper's notation for egglog programs by hand, a pict per
token, so that a line writes itself and a press can move its pieces.

## The examples run

Both examples are fixtures in the egglog-encoding repository
(https://github.com/saulshanabrook/egglog-encoding/pull/234), with checked proofs:

- The running example, `((a * 2) / 2) * 2 = a << 1`, is
  `egglog-experimental/tests/proofs/shift-congruence.egg`. Its proof is two rule
  steps, two congruence steps and one use of transitivity, which is the order the
  graph is built in on the slides.
- The Python program on the example slide is
  `egglog-experimental/tests/slotted/reuse-across-append.egg`: lambdas as slotted
  binders, the append as a memory update, and the alias fact as a disequality.

The lowering on the congruence-pass slide is simplified from the paper's: it
leaves out the links from a term to itself, and links a union's two sides directly
rather than through `min`. The Lean on the last section's slide is a sketch of a
proposed interface; no prototype of it exists.
