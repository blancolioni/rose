ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_packages
	cp ./build/$(ARCH)/bin/hold_packages-driver ../../../build/$(ARCH)/drivers/hold_packages

# The spec of Rose.Core.Hold_Packages, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_packages uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_packages:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_packages.idl
	gprbuild $(GPRBUILD_CARGS)
