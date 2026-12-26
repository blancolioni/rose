ROOT=../../..
include $(ROOT)/mk/common.mk

all: optional_argument_test
	cp ./build/$(ARCH)/bin/optional_argument_test-driver ../../../build/$(ARCH)/drivers/optional_argument_test

# A test of an interface argument whose default is null (idle#191,
# #2301), for test-boot and the host tests. The spec of
# Rose.Core.Optional_Argument_Test, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067).

optional_argument_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-optional_argument_test.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101).
include $(ROOT)/mk/host.mk
