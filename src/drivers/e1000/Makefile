ROOT=../../..
include $(ROOT)/mk/common.mk

all: e1000
	cp ./build/$(ARCH)/bin/e1000 ../../../build/$(ARCH)/drivers/e1000

# e1000 is built with the userland run-time system, and serves
# Network_Device through the user-mode IDL target (#1760), as virtio_net
# does. It is itself a command, Rose.Core.E1000, which the install
# launches, and a replaceable server (#1094): the spec of the command,
# its main and its metadata are generated in build/generated.

e1000:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-e1000.idl
	gprbuild $(GPRBUILD_CARGS)
