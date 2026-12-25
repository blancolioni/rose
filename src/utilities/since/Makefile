ROOT=../../..
include $(ROOT)/mk/common.mk

all: since
	cp ./build/$(ARCH)/bin/since-driver ../../../build/$(ARCH)/drivers/since

# The spec of Rose.Core.Since, its main, its metadata and the view of its
# bound are generated from IDL (ADR 0002, idle#142) for the user target:
# since is built with the userland run-time system. Rose.Core and the
# interfaces since uses come from the userland library
# (projects/user_library.gpr, #1067). It isn't built for the host, since
# idle gives a command with a bound only to the user target: the shell
# passes it its view.

since:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-since.idl
	gprbuild $(GPRBUILD_CARGS)
