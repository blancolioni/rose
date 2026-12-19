ROOT=../../..
include $(ROOT)/mk/common.mk

all: input
	cp ./build/bin/input ../../../build/$(ARCH)/drivers/input

# input is built with the userland run-time system, and serves
# Input_Controller through the user-mode IDL target (#1777), whose
# packages come from the userland library (projects/user_library.gpr,
# #1067).

input:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
