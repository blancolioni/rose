ROOT=../../..
include $(ROOT)/mk/common.mk

all: stats
	cp ./build/bin/stats-driver ../../../build/$(ARCH)/drivers/stats

# The spec of Rose.Core.Stats, its main, its metadata and its streams are
# generated from IDL (ADR 0002) for the user target: stats is built with
# the userland run-time system. Rose.Core and the interfaces stats uses
# come from the userland library (projects/user_library.gpr, #1067).

stats:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-stats.idl
	gprbuild $(GPRBUILD_CARGS)
