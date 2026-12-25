ROOT=../../..
include $(ROOT)/mk/common.mk

all: kind
	cp ./build/$(ARCH)/bin/kind-driver ../../../build/$(ARCH)/drivers/kind

# The spec of Rose.Core.Kind, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# kind uses come from the userland library (projects/user_library.gpr,
# #1067).

kind:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-kind.idl
	gprbuild $(GPRBUILD_CARGS)
