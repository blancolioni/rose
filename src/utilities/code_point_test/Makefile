ROOT=../../..
include $(ROOT)/mk/common.mk

all: code_point_test
	cp ./build/$(ARCH)/bin/code_point_test-driver ../../../build/$(ARCH)/drivers/code_point_test

# The spec of Rose.Core.Code_Point_Test, its main, its metadata and its
# streams are generated from IDL (ADR 0002) for the user target. Its
# standard output is a stream of Code_Point (#1724, idle#177), which the
# boot test checks reaches the consoles as the same bytes as UTF-8 text.

code_point_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-code_point_test.idl
	gprbuild $(GPRBUILD_CARGS)
