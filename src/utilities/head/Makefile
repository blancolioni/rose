ROOT=../../..
include $(ROOT)/mk/common.mk

all: head
	cp ./build/$(ARCH)/bin/head-driver ../../../build/$(ARCH)/drivers/head

# The spec of Rose.Core.Head, its main and its metadata are generated from
# IDL (ADR 0002) for the user target: head is built with the userland
# run-time system. Rose.Core and the interfaces head uses come from the
# userland library (projects/user_library.gpr, #1067).

head:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-head.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101).
include $(ROOT)/mk/host.mk
