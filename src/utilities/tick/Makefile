ROOT=../../..
include $(ROOT)/mk/common.mk

all: tick
	cp ./build/$(ARCH)/bin/tick-driver ../../../build/$(ARCH)/drivers/tick

# The spec of Rose.Core.Tick, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# tick uses come from the userland library (projects/user_library.gpr,
# #1067).

tick:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-tick.idl
	gprbuild $(GPRBUILD_CARGS)
