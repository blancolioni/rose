ROOT=../../..
include $(ROOT)/mk/common.mk

all: button
	cp ./build/$(ARCH)/bin/button-driver ../../../build/$(ARCH)/drivers/button

# The spec of Rose.Core.Button, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.UI comes from
# src/library/ui/ui.gpr, which the top-level Makefile's ui-library target
# builds first (ADR 0066). The page is in the program, so button has no
# library directory of its own.

button:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-button.idl
	gprbuild $(GPRBUILD_CARGS)
