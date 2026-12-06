ROOT=../../..
include $(ROOT)/mk/common.mk

# hac is also the name of the submodule directory, so it must be phony.
.PHONY: all hac

all: hac
	cp ./build/bin/hac-driver ../../../build/$(ARCH)/drivers/hac

# The hac command (#1332). Its spec, main and metadata are generated from
# IDL (ADR 0002) for the user target, and it is built with the userland
# run-time system, from HAC's sources in the submodule hac/
# (hac_rose.gpr). hac.gpr builds HAC for the host, for "make test-host".

hac:
	@test -f hac/src/hat.ads || { \
	    echo "hac: no HAC sources in src/utilities/hac/hac:" \
	        "run git submodule update --init"; exit 1; }
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hac.idl
	gprbuild -P hac_rose.gpr $(GPRBUILD_CARGS)
