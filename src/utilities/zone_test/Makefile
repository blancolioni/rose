ROOT=../../..
include $(ROOT)/mk/common.mk

all: zone_test
	cp ./build/$(ARCH)/bin/zone_test-driver ../../../build/$(ARCH)/drivers/zone_test

# The spec of Rose.Core.Zone_Test, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# zone_test uses come from the userland library (projects/user_library.gpr,
# #1067).

zone_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-zone_test.idl
	gprbuild
