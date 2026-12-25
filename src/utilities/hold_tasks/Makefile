ROOT=../../..
include $(ROOT)/mk/common.mk

all: hold_tasks
	cp ./build/$(ARCH)/bin/hold_tasks-driver ../../../build/$(ARCH)/drivers/hold_tasks

# The spec of Rose.Core.Hold_Tasks, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces hold_tasks uses come from the userland library
# (projects/user_library.gpr, #1067).

hold_tasks:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-hold_tasks.idl
	gprbuild $(GPRBUILD_CARGS)
