ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_threads
	cp ./build/$(ARCH)/bin/hold_threads-driver ../../../build/$(ARCH)/drivers/hold_threads

# The spec of Rose.Core.Hold_Threads, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_threads uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_threads:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I ../hold_open_server rose-core-hold_threads.idl ../hold_open_server/open_hold.idl
	gprbuild $(GPRBUILD_CARGS)
