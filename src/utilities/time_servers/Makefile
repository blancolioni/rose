ROOT=../../..
include $(ROOT)/mk/common.mk

all: time_servers
	cp ./build/$(ARCH)/bin/time_servers-driver ../../../build/$(ARCH)/drivers/time_servers

# The spec of Rose.Core.Time_Servers, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces that time_servers uses come from the userland library
# (projects/user_library.gpr, #1067).

time_servers:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-time_servers.idl
	gprbuild $(GPRBUILD_CARGS)
