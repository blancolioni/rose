ROOT=../../..
include $(ROOT)/mk/common.mk

all: tail
	cp ./build/$(ARCH)/bin/tail-driver ../../../build/$(ARCH)/drivers/tail

# The spec of Rose.Core.Tail, its main and its metadata are generated from
# IDL (ADR 0002) for the user target: tail is built with the userland
# run-time system. Rose.Core and the interfaces tail uses come from the
# userland library (projects/user_library.gpr, #1067).

tail:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-tail.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101).
include $(ROOT)/mk/host.mk
