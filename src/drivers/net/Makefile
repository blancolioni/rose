ROOT=../../..
include $(ROOT)/mk/common.mk

all: net
	cp ./build/bin/net ../../../build/$(ARCH)/drivers/net

# net, the network stack (ADR 0007, #296), is built with the userland
# run-time system, and serves Network.Configuration through the user-mode
# IDL target, as virtio_net serves Network_Device. Its protocol code, in
# src, needs nothing from Rose, and tests/ tests it on the host
# ("make test-net" at the top).

net:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
