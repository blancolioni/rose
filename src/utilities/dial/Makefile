ROOT=../../..
include $(ROOT)/mk/common.mk

all: dial
	cp ./build/$(ARCH)/bin/dial-driver ../../../build/$(ARCH)/drivers/dial

# The spec of Rose.Core.Dial, its main and its metadata are generated from
# IDL (ADR 0002) for the user target. Rose.Core and the interfaces dial
# uses come from the userland library (projects/user_library.gpr, #1067),
# and Rose.Drawing from src/library/drawing, as window-terminal has it.

dial:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-dial.idl
	gprbuild $(GPRBUILD_CARGS)

