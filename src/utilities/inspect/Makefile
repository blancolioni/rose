ROOT=../../..
include $(ROOT)/mk/common.mk

all: inspect
	cp ./build/$(ARCH)/bin/inspect-driver ../../../build/$(ARCH)/drivers/inspect

# The spec of Rose.Core.Inspect, its main, its metadata and its streams are
# generated from IDL (ADR 0002) for the user target: inspect is built with
# the userland run-time system. Rose.Core and the interfaces inspect uses
# come from the userland library (projects/user_library.gpr, #1067).

inspect:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-inspect.idl
	gprbuild $(GPRBUILD_CARGS)
