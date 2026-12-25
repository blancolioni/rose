ROOT=../../..
include $(ROOT)/mk/common.mk

all: ps
	cp ./build/$(ARCH)/bin/ps-driver ../../../build/$(ARCH)/drivers/ps

# The spec of Rose.Core.Ps, its main, its metadata and its streams are
# generated from IDL (ADR 0002) for the user target: ps is built with
# the userland run-time system. Rose.Core and the interfaces ps uses
# come from the userland library (projects/user_library.gpr, #1067).

ps:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-ps.idl
	gprbuild $(GPRBUILD_CARGS)
