ROOT=../../..
include $(ROOT)/mk/common.mk

all: state_test
	cp ./build/$(ARCH)/bin/state_test-driver ../../../build/$(ARCH)/drivers/state_test

# The spec of Rose.Core.Tests.State_Test, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core.Tests and
# the interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067). It checks //state and //cache (ADR
# 0060) for the boot test. Its library files, in library/, are installed
# in library/rose-core-tests by the top Makefile.

state_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-tests-state_test.idl
	gprbuild $(GPRBUILD_CARGS)
