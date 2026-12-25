ROOT=../../..
include $(ROOT)/mk/common.mk

all: zone
	cp ./build/bin/zone-driver ../../../build/$(ARCH)/drivers/zone

# The spec of Rose.Core.Zone, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# zone uses come from the userland library (projects/user_library.gpr,
# #1067).

zone:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-zone.idl
	gprbuild $(GPRBUILD_CARGS)
