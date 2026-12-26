ROSE := $(abspath ../..)
BITLAYOUT := python3 $(ROSE)/scripts/bitlayout.py -o build/layouts

# The layouts are checked with the host's GNAT, which lays the records
# out for i686 with -m32 and for x86_64 with -m64, as Rose's compiler
# does: a record's layout doesn't depend on the run-time system.  So the
# check needs no build of Rose, and checks both architectures in any
# tree (#2262).
LAYOUT_CHECK := --check \
	-I $(ROSE)/src/base -I $(ROSE)/src/library/capabilities
I686_CHECK := $(LAYOUT_CHECK) --ada-arg=-m32
X86_64_CHECK := $(LAYOUT_CHECK) --ada-arg=-m64

# The layouts that are the same on both architectures, and those drawn
# for one.
SHARED_LAYOUTS := layouts/capabilities.yaml
I686_LAYOUTS := layouts/invocation-i686.yaml
X86_64_LAYOUTS := layouts/invocation-x86_64.yaml

PROCESS_DIAGRAM := python3 $(ROSE)/scripts/process-diagram.py -o build/layouts

# The book, as PDF (pdflatex) and HTML (make4ht).  rose-book.tex
# includes the chapters.  The packages, on Fedora, are the README's:
# texlive-latex, texlive-lm, texlive-tools, texlive-booktabs,
# texlive-xcolor, texlive-hyperref, texlive-listings, texlive-upquote,
# texlive-make4ht, texlive-tex4ht, and librsvg2-tools for rsvg-convert.
#
# This only builds the book.  The website's copy is published from the
# main branch by the rose-book timer in the rose-os.org repository.

all: pdf html

pdf: build/rose-book.pdf

html: build/html/rose-book.html

# The diagrams are drawn as SVG, which the HTML shows, and converted to
# PDF for pdflatex.
layouts:
	$(BITLAYOUT) layouts/*.yaml
	$(PROCESS_DIAGRAM) diagrams/processes.yaml
	for f in build/layouts/*.svg; do \
	  rsvg-convert -f pdf -o $${f%.svg}.pdf $$f || exit 1; \
	done

check-layouts:
	$(BITLAYOUT) $(I686_CHECK) $(SHARED_LAYOUTS) $(I686_LAYOUTS)
	$(BITLAYOUT) $(X86_64_CHECK) $(SHARED_LAYOUTS) $(X86_64_LAYOUTS)

# The file of each ADR, for \adr: \adrfile{0044}{0044-petal-paths-....md}.
build/adrs.tex: $(wildcard ../adr/[0-9]*.md)
	mkdir -p build
	for f in $^; do \
	  b=$$(basename $$f); echo "\\adrfile{$${b%%-*}}{$$b}"; \
	done > $@

# Each ADR that the book names, with no file in doc/adr.
check-refs: build/adrs.tex
	@grep -ohE '\\adr\{[0-9]{4}\}' *.tex | sort -u | \
	  sed -E 's/\\adr\{([0-9]{4})\}/\1/' | while read -r n; do \
	    grep -q "{$$n}" build/adrs.tex || echo "no file for ADR $$n"; \
	  done

# pdflatex runs until the cross-references and table widths settle.
build/rose-book.pdf: layouts build/adrs.tex $(wildcard *.tex)
	for i in 1 2 3 4; do \
	  pdflatex -interaction=nonstopmode -halt-on-error \
	    -output-directory build rose-book.tex > /dev/null || \
	    { tail -30 build/rose-book.log; exit 1; }; \
	  grep -q 'Rerun' build/rose-book.log || break; \
	done
	@grep -h 'Warning' build/rose-book.log | grep -v 'Rerun' || true

# make4ht writes its own copy of the book, one page for the whole book,
# with the SVG diagrams (see rose-book.cfg).
build/html/rose-book.html: layouts build/adrs.tex rose-book.cfg $(wildcard *.tex)
	mkdir -p build/html build/html-tmp
	cp build/layouts/*.svg build/html/
	make4ht -a warning -f html5-common_domfilters -c rose-book.cfg \
	  -B build/html-tmp rose-book.tex
	sed -e 's|src="build/layouts/|src="|' -e 's|alt="PIC"|alt=""|' \
	  -e '/^width="[0-9]*" height="[0-9]*" *\/>/s|^width="[0-9]*" height="[0-9]*"||' \
	  build/html-tmp/rose-book.html > build/html/rose-book.html
	cp build/html-tmp/rose-book.css build/html/

.PHONY: all pdf html layouts check-layouts check-refs

clean:
	rm -rf build
