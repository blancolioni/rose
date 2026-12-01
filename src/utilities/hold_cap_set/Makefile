ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_cap_set
	cp ./build/bin/hold_cap_set-driver ../../../build/$(ARCH)/drivers/hold_cap_set

# The spec of Rose.Core.Hold_Cap_Set, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_cap_set uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_cap_set:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_cap_set.idl
	gprbuild $(GPRBUILD_CARGS)
