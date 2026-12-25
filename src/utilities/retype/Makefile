ROOT=../../..
include $(ROOT)/mk/common.mk

all: retype
	cp ./build/$(ARCH)/bin/retype-driver ../../../build/$(ARCH)/drivers/retype

# The spec of Rose.Core.Retype, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# retype uses come from the userland library (projects/user_library.gpr,
# #1067).

retype:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-retype.idl
	gprbuild $(GPRBUILD_CARGS)
