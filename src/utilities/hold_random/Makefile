ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_random
	cp ./build/$(ARCH)/bin/hold_random-driver ../../../build/$(ARCH)/drivers/hold_random

# The spec of Rose.Core.Hold_Random, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_random uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_random:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_random.idl
	gprbuild $(GPRBUILD_CARGS)
