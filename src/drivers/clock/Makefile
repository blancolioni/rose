ROOT=../../..
include $(ROOT)/mk/common.mk

all: clock
	cp ./build/$(ARCH)/bin/clock ../../../build/$(ARCH)/drivers/clock

# clock is built with the userland run-time system, and serves its
# interfaces through the user-mode IDL target (#367), whose packages come
# from the userland library (projects/user_library.gpr, #1067). It is
# itself a command, Rose.Core.Clock, which the install launches, and a
# replaceable server (#1094): the spec of the command, its main and its
# metadata are generated in build/generated.

clock:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-clock.idl
	gprbuild $(GPRBUILD_CARGS)

# The calendar arithmetic is plain Ada, so it is tested on the host.

.PHONY: test

test:
	mkdir -p build/test
	cd build/test && gnatmake -gnata -I../../src -I../../../../base \
	    -I../../../../library/capabilities \
	    ../../test/clock_calendar_test.adb && ./clock_calendar_test
