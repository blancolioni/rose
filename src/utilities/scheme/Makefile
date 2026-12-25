ROOT=../../..
include $(ROOT)/mk/common.mk

all: scheme
	cp ./build/$(ARCH)/bin/scheme-driver ../../../build/$(ARCH)/drivers/scheme

# The scheme command (#1037). Its spec, main and metadata are generated
# from IDL (ADR 0002) for the user target, and it is built with the
# userland run-time system. Raven is the library src/library/raven
# (#1510), which the top-level Makefile's raven-library target builds
# first.

scheme:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-scheme.idl
	gprbuild -P scheme.gpr $(GPRBUILD_CARGS)
