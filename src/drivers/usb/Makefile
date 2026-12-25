ROOT=../../..
include $(ROOT)/mk/common.mk

all: usb
	cp ./build/$(ARCH)/bin/usb ../../../build/$(ARCH)/drivers/usb

# usb matches USB interfaces to the class processes that take them (ADR
# 0070, #2012). It is built with the userland run-time system and the
# user-mode IDL target, with Rose.USB.Matching from src/library/usb.

usb:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild $(GPRBUILD_CARGS)
