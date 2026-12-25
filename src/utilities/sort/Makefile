ROOT=../../..
include $(ROOT)/mk/common.mk

all: sort
	cp ./build/$(ARCH)/bin/sort-driver ../../../build/$(ARCH)/drivers/sort

# The spec of Rose.Core.Sort, its main and its metadata are generated from
# IDL (ADR 0002) for the user target: sort is built with the userland
# run-time system. Rose.Core and the interfaces sort uses come from the
# userland library (projects/user_library.gpr, #1067).

sort:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-sort.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101).
include $(ROOT)/mk/host.mk
