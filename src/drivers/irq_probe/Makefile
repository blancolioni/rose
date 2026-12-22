ROOT=../../..
include $(ROOT)/mk/common.mk

all: irq_probe
	cp ./build/bin/irq_probe ../../../build/$(ARCH)/drivers/irq_probe

# irq_probe is a test driver for shared interrupt lines (#1965), which
# only a test install launches. It is built with the userland run-time
# system, as process_probe is.

irq_probe:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
