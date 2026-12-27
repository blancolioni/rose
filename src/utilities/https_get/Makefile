ROOT=../../..
include $(ROOT)/mk/common.mk

all: https_get
	cp ./build/$(ARCH)/bin/https_get-driver ../../../build/$(ARCH)/drivers/https_get

# The spec of Rose.Core.Https_Get, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# https_get uses come from the userland library (projects/user_library.gpr,
# #1067).

https_get:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-https_get.idl
	gprbuild
