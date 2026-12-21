ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_caps
	cp ./build/bin/hold_caps-driver ../../../build/$(ARCH)/drivers/hold_caps

# The spec of Rose.Core.Hold_Caps, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_caps uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_caps:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_caps.idl
	gprbuild $(GPRBUILD_CARGS)
