ROOT=../../..
include $(ROOT)/mk/common.mk

all: trace_probe
	cp ./build/$(ARCH)/bin/trace_probe-driver ../../../build/$(ARCH)/drivers/trace_probe

# trace_probe is a test command: only a test install installs it
# (src/servers/restore/install.list), for the boot tests' checks of the
# tracer roles (ADR 0083, section 2; #2429). The spec of
# Rose.Core.Trace_Probe, its main and its metadata are generated from IDL
# (ADR 0002) for the user target. Rose.Core and the interfaces it uses
# come from the userland library (projects/user_library.gpr, #1067).

trace_probe:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-trace_probe.idl
	gprbuild $(GPRBUILD_CARGS)
