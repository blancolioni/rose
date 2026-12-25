ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_timer
	cp ./build/$(ARCH)/bin/hold_timer-driver ../../../build/$(ARCH)/drivers/hold_timer

# The spec of Rose.Core.Hold_Timer, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_timer uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_timer:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_timer.idl
	gprbuild $(GPRBUILD_CARGS)
