ROOT=../../..
include $(ROOT)/mk/common.mk

# hac is also the name of the submodule directory, so it must be phony.
.PHONY: all hac

all: hac
	cp ./build/$(ARCH)/bin/hac-driver ../../../build/$(ARCH)/drivers/hac

# The hac command (#1332). Its spec, main and metadata are generated from
# IDL (ADR 0002) for the user target, and it is built with the userland
# run-time system (hac_rose.gpr). HAC itself is the library
# projects/hac_library.gpr (#1473), which the top-level Makefile's
# hac-library target builds first, from HAC's sources in the submodule
# hac/. hac.gpr builds HAC for the host, for "make test-host".

hac:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hac.idl
	gprbuild -P hac_rose.gpr $(GPRBUILD_CARGS)
