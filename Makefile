# Engrave every score under bbb-pieces/ into build/, mirroring the folders.
#
#   make          build all PDFs
#   make check    rebuild everything, treating LilyPond warnings as errors
#   make site     build all PDFs plus build/index.html, a page linking to them
#   make clean    delete build/
#
# To use a different LilyPond:  make LILYPOND=/path/to/lilypond

LILYPOND ?= lilypond
LILYFLAGS ?=

LIB    := aaa-makam-inits
SCORES := $(wildcard bbb-pieces/*/*.ly)
PDFS   := $(SCORES:bbb-pieces/%.ly=build/%.pdf)

.PHONY: all check site clean
.DELETE_ON_ERROR:

all: $(PDFS)

# Any change to the shared library rebuilds every score.
build/%.pdf: bbb-pieces/%.ly $(wildcard $(LIB)/*.ly)
	@mkdir -p $(@D)
	$(LILYPOND) --loglevel=WARNING $(LILYFLAGS) -I "$(CURDIR)/$(LIB)" -o "$(basename $@)" "$<"

check:
	$(MAKE) --always-make all LILYFLAGS=-dwarning-as-error

site: all
	python3 scripts/make_index.py

clean:
	rm -rf build
