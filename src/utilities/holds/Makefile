ROOT=../../..
include $(ROOT)/mk/common.mk

all: holds
	cp ./build/$(ARCH)/bin/holds-driver ../../../build/$(ARCH)/drivers/holds

# The spec of Rose.Core.Holds, its main, its metadata and its streams are
# generated from IDL (ADR 0002) for the user target: holds is built with
# the userland run-time system. Rose.Core and the interfaces holds uses
# come from the userland library (projects/user_library.gpr, #1067).

holds:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-holds.idl
	gprbuild $(GPRBUILD_CARGS)
