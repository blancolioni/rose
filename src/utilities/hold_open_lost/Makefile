ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_open_lost
	cp ./build/$(ARCH)/bin/hold_open_lost-driver ../../../build/$(ARCH)/drivers/hold_open_lost

# The spec of Rose.Core.Hold_Open_Lost, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_open_lost uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_open_lost:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I ../hold_open_server rose-core-hold_open_lost.idl ../hold_open_server/open_hold.idl
	gprbuild $(GPRBUILD_CARGS)
