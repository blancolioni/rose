ROOT=../../..
include $(ROOT)/mk/common.mk

all: ntp
	cp ./build/$(ARCH)/bin/ntp ../../../build/$(ARCH)/drivers/ntp

# ntp, the NTP client (ADR 0072, #1883), is built with the userland
# run-time system and the user-mode IDL target, as dns is. Its protocol
# code, in src, needs nothing from Rose, and tests/ tests it on the host
# ("make test-ntp" at the top). It is itself a command, Rose.Core.NTP,
# which the install launches (#1884), and a replaceable server (#1094):
# the spec of the command, its main and its metadata are generated in
# build/generated.

ntp:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-ntp.idl
	gprbuild $(GPRBUILD_CARGS)
