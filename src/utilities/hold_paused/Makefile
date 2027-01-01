ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_paused
	cp ./build/$(ARCH)/bin/hold_paused-driver ../../../build/$(ARCH)/drivers/hold_paused

# The spec of Rose.Core.Hold_Paused, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_paused uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_paused:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_paused.idl
	gprbuild $(GPRBUILD_CARGS)
