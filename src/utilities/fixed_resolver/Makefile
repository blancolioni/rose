ROOT=../../..
include $(ROOT)/mk/common.mk

all: fixed_resolver
	cp ./build/$(ARCH)/bin/fixed_resolver-driver ../../../build/$(ARCH)/drivers/fixed_resolver

# The spec of Rose.Core.Fixed_Resolver, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# fixed_resolver uses come from the userland library (projects/user_library.gpr,
# #1067).

fixed_resolver:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-fixed_resolver.idl
	gprbuild
