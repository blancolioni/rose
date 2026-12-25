ROOT=../../..
include $(ROOT)/mk/common.mk

all: aragain
	cp ./build/$(ARCH)/bin/aragain-driver ../../../build/$(ARCH)/drivers/aragain

# The spec of Rose.Core.Games.Aragain, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: aragain is built with
# the userland run-time system. Its core, the Z-machine, is in core/, and
# is tested on the host by "make test-aragain" at the top (#1287).

aragain:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-games-aragain.idl
	gprbuild $(GPRBUILD_CARGS)
