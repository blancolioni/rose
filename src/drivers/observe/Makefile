ROOT=../../..
include $(ROOT)/mk/common.mk

all: observe
	cp ./build/$(ARCH)/bin/observe ../../../build/$(ARCH)/drivers/observe

# observe serves what the system is doing (ADR 0054, section 6, #198). It
# is a command, Rose.Core.Observe, which init launches once with the
# kernel's Process_Readings cap and the read-only interfaces of mem and
# the store. It is built with the userland run-time system, and serves
# its interfaces through the user-mode IDL target. It is a replaceable
# server (#1094), which an update replaces with its new version.

observe:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-observe.idl
	gprbuild $(GPRBUILD_CARGS)
