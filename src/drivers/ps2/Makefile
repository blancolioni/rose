ROOT=../../..
include $(ROOT)/mk/common.mk

all: ps2
	cp ./build/$(ARCH)/bin/ps2 ../../../build/$(ARCH)/drivers/ps2

# ps2 is built with the userland run-time system, and serves
# Input_Controller and its interrupts through the user-mode IDL target
# (#490, #588). They and the interfaces they use come from the userland
# library (projects/user_library.gpr, #1067). It is itself a command,
# Rose.Core.PS2, which the install launches, and a replaceable server
# (#1094): the spec of the command, its main and its metadata are
# generated in build/generated.

ps2:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-ps2.idl
	gprbuild $(GPRBUILD_CARGS)
