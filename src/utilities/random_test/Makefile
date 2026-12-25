ROOT=../../..
include $(ROOT)/mk/common.mk

all: random_test
	cp ./build/$(ARCH)/bin/random_test-driver ../../../build/$(ARCH)/drivers/random_test

# The spec of Rose.Core.Random_Test, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# random_test uses come from the userland library (projects/user_library.gpr,
# #1067).

random_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-random_test.idl
	gprbuild
