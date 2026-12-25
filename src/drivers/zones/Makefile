ROOT=../../..
include $(ROOT)/mk/common.mk

all: zones
	cp ./build/$(ARCH)/bin/zones ../../../build/$(ARCH)/drivers/zones

# zones serves the time zones (ADR 0079, section 4; #2156). It is built
# with the userland run-time system, and is a command, Rose.Core.Zones,
# which init launches with the library, and a replaceable server: the spec
# of the command, its main and its metadata are generated here. It reads
# //library/time-zones, a zip archive, with Zip_Trees (src/library/zip), which the
# top-level Makefile's zip-library target builds first, and each zone's
# file with Rose.Time_Zones, from the userland library.

zones:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-zones.idl
	gprbuild $(GPRBUILD_CARGS)
