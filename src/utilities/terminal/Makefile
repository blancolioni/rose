ROOT=../../..
include $(ROOT)/mk/common.mk

all: terminal
	cp ./build/$(ARCH)/bin/terminal-driver ../../../build/$(ARCH)/drivers/terminal

# The spec of Rose.Core.Terminal, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# terminal uses come from the userland library (projects/user_library.gpr,
# #1067).

terminal:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-terminal.idl
	gprbuild $(GPRBUILD_CARGS)
