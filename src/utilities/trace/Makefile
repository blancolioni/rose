ROOT=../../..
include $(ROOT)/mk/common.mk

all: trace
	cp ./build/$(ARCH)/bin/trace-driver ../../../build/$(ARCH)/drivers/trace

# The spec of Rose.Core.Trace, its main and its metadata are generated
# from IDL (ADR 0002) for the user target: trace is built with the
# userland run-time system. Rose.Core and the interfaces trace uses come
# from the userland library (projects/user_library.gpr, #1067). It sets
# and shows a process's trace flags (ADR 0083, section 4; #2430).

trace:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-trace.idl
	gprbuild $(GPRBUILD_CARGS)
