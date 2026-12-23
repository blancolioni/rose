ROOT=../../..
include $(ROOT)/mk/common.mk

all: usb_probe
	cp ./build/bin/usb_probe ../../../build/$(ARCH)/drivers/usb_probe

# usb_probe is the test install's class process for the USB tests
# (#1778): it takes the stick that usb offers it, and says on the console
# what it does with it; usb-hid takes the keyboard and the mouse (#1779).
# It is built with
# the userland run-time system and the user-mode IDL target, as usb is.

usb_probe:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
