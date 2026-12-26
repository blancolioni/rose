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

# The calendar arithmetic and the rules for Clock_Sync's corrections
# (ADR 0072, section 4) are plain Ada, so they are tested on the host
# ("make test-clock" at the top).

.PHONY: test

test:
	mkdir -p build/test
	cd build/test && gnatmake -gnata -I../../src -I../../../../base \
	    -I../../../../library/capabilities \
	    ../../test/clock_calendar_test.adb && ./clock_calendar_test
	cd build/test && gnatmake -gnata -gnatwae -I../../src \
	    -I../../../../base -I../../../../library/capabilities \
	    ../../test/clock_sync_rules_test.adb && ./clock_sync_rules_test
