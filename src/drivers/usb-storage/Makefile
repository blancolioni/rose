ROOT=../../..
include $(ROOT)/mk/common.mk

all: usb_storage
	cp ./build/bin/usb-storage ../../../build/$(ARCH)/drivers/usb-storage

# usb-storage serves the USB sticks as block arrays (ADR 0070, #1780). It
# is built with the userland run-time system and the user-mode IDL
# target, as usb is.

usb_storage:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
