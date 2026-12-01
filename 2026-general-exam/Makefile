# The talk, and a PDF of it to fall back on if the show crashes live.
#
#   make               build talk.pdf: slideshow's own printer, one page per press
#   make show          run the talk
#   make show SKIP=20  run it from slide 21, without building the twenty before
#   make show TEMPO=0.6  run it at 0.6 of the slides' own speed (0.7 if not said; 1 is full speed)
#   make frames        render every epoch to frames/ as PNGs, for checking a change
#   make check         list every press and every turn between slides, and fail on anything
#                      wrong: a press that changes nothing, ink past the page, a bad pan
#   make test          check the reusable helpers and starter
#   make starter       show the example to copy for a new talk
#   make clean         drop the PDF and the compiled code
#
# HELPERS.md says how the slides are built.

# The deck depends on nothing outside this folder but a Rhombus snapshot with
# slideshow: its reusable code, drawing runtime and fonts live in `slidehelpers/`.
RACKET ?= racket
FRAMES ?= frames
SOURCES := $(wildcard *.rhm) $(wildcard slidehelpers/*.rhm) $(wildcard slidehelpers/glide/*.rhm) $(wildcard slidehelpers/glide/*.rkt) $(wildcard slidehelpers/fonts/*) $(wildcard media/*)

.PHONY: all show frames check test starter clean

all: talk.pdf

# `-c` condenses each animation to the picture it lands on; `-e` prints at the
# screen's size rather than on paper. The page in the corner carries the same
# number the live show does, which is the one to find after a crash.
talk.pdf: $(SOURCES)
	$(RACKET) talk.rhm --widescreen --pdf -c -e -o $@

# `--no-prefetch`: the viewer otherwise draws the first frame of each press ahead of
# time into a bitmap, and in that bitmap whatever the press is fading out is missing
# -- the bar behind a rule blinked off for a frame as its press began. Drawn
# straight to the screen every frame is right, and the presses keep their time.
show:
	$(if $(TEMPO),TALK_TEMPO=$(TEMPO) )$(RACKET) talk.rhm --no-prefetch $(if $(SKIP),--skip $(SKIP))

frames:
	$(RACKET) snapshot.rhm $(FRAMES)

check:
	$(RACKET) verify.rhm

test:
	$(RACKET) helpers-test.rhm

starter:
	$(RACKET) starter.rhm

clean:
	rm -f talk.pdf
	rm -rf compiled slidehelpers/compiled slidehelpers/glide/compiled
