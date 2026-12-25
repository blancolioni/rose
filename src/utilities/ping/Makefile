ROOT=../../..
include $(ROOT)/mk/common.mk

all: ping
	cp ./build/$(ARCH)/bin/ping-driver ../../../build/$(ARCH)/drivers/ping

# The spec of Rose.Core.Ping, its main and its metadata are generated from
# IDL (ADR 0002) for the user target. Rose.Core and the interfaces ping
# uses come from the userland library (projects/user_library.gpr, #1067).

ping:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-ping.idl
	gprbuild $(GPRBUILD_CARGS)

