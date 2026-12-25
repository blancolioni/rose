ROOT=../../..
include $(ROOT)/mk/common.mk

all: label
	cp ./build/$(ARCH)/bin/label-driver ../../../build/$(ARCH)/drivers/label

# The spec of Rose.Core.Label, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# label uses come from the userland library (projects/user_library.gpr,
# #1067), and Rose.Drawing from src/library/drawing, as dial has it.

label:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-label.idl
	gprbuild $(GPRBUILD_CARGS)

# What label makes of a line is plain Ada, so it is tested on the host.

.PHONY: test

test:
	mkdir -p build/test
	cd build/test && gnatmake -q -gnata -gnatwa -gnatyabcefhiklmnoprst \
	    -gnatyM79 -I../../src ../../test/label_lines_test.adb \
	    && ./label_lines_test
