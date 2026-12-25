ROOT=../../..
include $(ROOT)/mk/common.mk

all: notes
	cp ./build/$(ARCH)/bin/notes-driver ../../../build/$(ARCH)/drivers/notes

# The spec of Rose.Core.Demos.Notes, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.UI comes from
# src/library/ui/ui.gpr, which the top-level Makefile's ui-library target
# builds first (ADR 0066). The page and its stylesheet, in library/, are
# installed in library/rose-core-demos.

notes:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-demos-notes.idl
	gprbuild $(GPRBUILD_CARGS)
