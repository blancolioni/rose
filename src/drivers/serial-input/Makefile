ROOT=../../..
include $(ROOT)/mk/common.mk

all: serial_input
	cp ./build/$(ARCH)/bin/serial-input ../../../build/$(ARCH)/drivers/serial-input

# serial-input takes keys from COM2 for the boot tests (#2378). It is
# built with the userland run-time system and the user-mode IDL target,
# as usb-hid is. It is itself a command, Rose.Core.Serial_Input, which
# the install launches, so that its launch call can give it input's
# Input_Sources: the spec of the command, its main and its metadata are
# generated in build/generated.

serial_input:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-serial_input.idl
	gprbuild $(GPRBUILD_CARGS)
