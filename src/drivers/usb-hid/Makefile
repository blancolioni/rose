ROOT=../../..
include $(ROOT)/mk/common.mk

all: usb_hid
	cp ./build/$(ARCH)/bin/usb-hid ../../../build/$(ARCH)/drivers/usb-hid

# usb-hid reads the USB keyboards and mice (ADR 0070, #1779). It is built
# with the userland run-time system and the user-mode IDL target, as usb
# is. It is itself a command, Rose.Core.USB_HID, which the install
# launches, so that its launch call can give it input's Input_Sources:
# the spec of the command, its main and its metadata are generated in
# build/generated.

usb_hid:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-usb_hid.idl
	gprbuild $(GPRBUILD_CARGS)
