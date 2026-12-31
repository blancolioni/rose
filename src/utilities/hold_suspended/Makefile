ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_suspended
	cp ./build/$(ARCH)/bin/hold_suspended-driver ../../../build/$(ARCH)/drivers/hold_suspended

# The spec of Rose.Core.Hold_Suspended, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_suspended uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_suspended:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_suspended.idl
	gprbuild $(GPRBUILD_CARGS)
