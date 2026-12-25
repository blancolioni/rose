ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_open_calls
	cp ./build/$(ARCH)/bin/hold_open_calls-driver ../../../build/$(ARCH)/drivers/hold_open_calls

# The spec of Rose.Core.Hold_Open_Calls, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_open_calls uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_open_calls:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I ../hold_open_server rose-core-hold_open_calls.idl ../hold_open_server/open_hold.idl
	gprbuild $(GPRBUILD_CARGS)
