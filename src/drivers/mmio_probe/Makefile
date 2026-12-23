ROOT=../../..
include $(ROOT)/mk/common.mk

all: mmio_probe
	cp ./build/bin/mmio_probe ../../../build/$(ARCH)/drivers/mmio_probe

# mmio_probe is a test driver for PCI memory BARs (#1776), which only a
# test install launches. It is built with the userland run-time system,
# as process_probe is.

mmio_probe:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
