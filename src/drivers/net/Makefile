ROOT=../../..
include $(ROOT)/mk/common.mk

all: net
	cp ./build/$(ARCH)/bin/net ../../../build/$(ARCH)/drivers/net

# net, the network stack (ADR 0007, #296), is built with the userland
# run-time system, and serves Network.Stack through the user-mode IDL
# target, as virtio_net serves Network_Device. Its protocol code, in
# src, needs nothing from Rose, and tests/ tests it on the host
# ("make test-net" at the top). It is itself a command, Rose.Core.Net,
# which the install launches, and a replaceable server (#1262): the spec
# of the command, its main and its metadata are generated in
# build/generated.

net:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-net.idl
	gprbuild $(GPRBUILD_CARGS)
