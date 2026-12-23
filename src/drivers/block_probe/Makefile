ROOT=../../..
include $(ROOT)/mk/common.mk

all: block_probe
	cp ./build/bin/block_probe ../../../build/$(ARCH)/drivers/block_probe

# block_probe is the test install's user of usb-storage's block arrays
# (#1780): it reads and writes the test stick through the block array of
# each stick that usb-storage tells it of, and says on the console what it
# finds. It is built with the userland run-time system and the user-mode
# IDL target, as usb-storage is.

block_probe:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
