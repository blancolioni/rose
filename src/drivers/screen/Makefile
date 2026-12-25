ROOT=../../..
include $(ROOT)/mk/common.mk

all: screen
	cp ./build/$(ARCH)/bin/screen ../../../build/$(ARCH)/drivers/screen

# The screen driver is built with the userland run-time system, and serves
# its interfaces through the user-mode IDL target, whose packages come from
# the userland library (projects/user_library.gpr, #1067). It is a
# command, Rose.Core.Screen, which the install launches, and a replaceable
# server (#1094): the spec of the command, its main and its metadata are
# generated here. It maps its buffer with Rose.Shared_Regions (ADR 0025).

screen:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-screen.idl
	gprbuild $(GPRBUILD_CARGS)
