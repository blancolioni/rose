ROOT=../../..
include $(ROOT)/mk/common.mk

all: input
	cp ./build/$(ARCH)/bin/input ../../../build/$(ARCH)/drivers/input

# input is built with the userland run-time system, and serves
# Input_Controller through the user-mode IDL target (#1777), whose
# packages come from the userland library (projects/user_library.gpr,
# #1067). It is itself a command, Rose.Core.Input, which the install
# launches, and a replaceable server (#1094): the spec of the command,
# its main and its metadata are generated in build/generated.

input:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-input.idl
	gprbuild $(GPRBUILD_CARGS)
