ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_open_server
	cp ./build/$(ARCH)/bin/hold_open_server-driver ../../../build/$(ARCH)/drivers/hold_open_server

# The spec of Rose.Core.Hold_Open_Server, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_open_server uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_open_server:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_open_server.idl open_hold.idl
	gprbuild $(GPRBUILD_CARGS)
