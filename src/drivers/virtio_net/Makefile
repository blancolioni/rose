ROOT=../../..
include $(ROOT)/mk/common.mk

all: virtio_net
	cp ./build/$(ARCH)/bin/virtio_net ../../../build/$(ARCH)/drivers/virtio_net

# virtio_net is built with the userland run-time system, and serves
# Network_Device through the user-mode IDL target (#295), as ps2 does.
# It is itself a command, Rose.Core.Virtio_Net, which the install
# launches, and a replaceable server (#1094): the spec of the command,
# its main and its metadata are generated in build/generated.

virtio_net:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-virtio_net.idl
	gprbuild $(GPRBUILD_CARGS)
