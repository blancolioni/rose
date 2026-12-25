ROOT=../../..
include $(ROOT)/mk/common.mk

all: usb_uhci
	cp ./build/$(ARCH)/bin/usb-uhci ../../../build/$(ARCH)/drivers/usb-uhci

# usb-uhci runs every UHCI controller (ADR 0070, #1778). It is built with
# the userland run-time system and the user-mode IDL target, as
# virtio_net is, with the USB library in src/library/usb. It is itself a
# command, Rose.Core.USB_UHCI, which the install launches, and a
# replaceable server (#1094): the spec of the command, its main and its
# metadata are generated in build/generated.

usb_uhci:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-usb_uhci.idl
	gprbuild $(GPRBUILD_CARGS)
