ROOT=../../..
include $(ROOT)/mk/common.mk

all: fixed_random
	cp ./build/$(ARCH)/bin/fixed_random-driver ../../../build/$(ARCH)/drivers/fixed_random

# The spec of Rose.Core.Fixed_Random, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# fixed_random uses come from the userland library (projects/user_library.gpr,
# #1067).

fixed_random:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-fixed_random.idl
	gprbuild
