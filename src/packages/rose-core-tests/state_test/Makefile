ROOT=../../../..
include $(ROOT)/mk/common.mk

all: state_test

# State_Test, a command of the package Rose.Core.Tests (#2336), whose IDL,
# ../rose-core-tests.idl, is in the package's directory, not in
# interfaces/: idle generates its spec here, with the command's. The top
# Makefile's tests-package puts the executable in the package's archive,
# with the package's library files, ../library and the rest of the test
# install's files; it is never copied to build/ARCH/drivers, so that it
# reaches a system only in its package.
#
# The spec of Rose.Core.Tests.State_Test, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067). It checks //state and //cache (ADR
# 0060) for the boot test.

state_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I .. ../rose-core-tests.idl rose-core-tests-state_test.idl
	gprbuild $(GPRBUILD_CARGS)
