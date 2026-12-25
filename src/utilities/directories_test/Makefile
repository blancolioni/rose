ROOT=../../..
include $(ROOT)/mk/common.mk

all: directories_test
	cp ./build/$(ARCH)/bin/directories_test-driver ../../../build/$(ARCH)/drivers/directories_test

# The spec of Rose.Core.Directories_Test, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067). It checks Ada.Directories (ADR 0056)
# for the boot test.

directories_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-directories_test.idl
	gprbuild $(GPRBUILD_CARGS)
