ROOT=../../..
include $(ROOT)/mk/common.mk

all: leander
	cp ./build/$(ARCH)/bin/leander-driver ../../../build/$(ARCH)/drivers/leander

# The leander command (#1486). Its spec, main and metadata are generated
# from IDL (ADR 0002) for the user target, and it is built with the
# userland run-time system. Leander is the library src/library/leander
# (#1482), which the top-level Makefile's leander-library target builds
# first.

leander:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) language-leander-leander.idl
	gprbuild -P leander.gpr $(GPRBUILD_CARGS)
