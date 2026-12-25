ROOT=../../..
include $(ROOT)/mk/common.mk

all: line_editor_test
	cp ./build/$(ARCH)/bin/line_editor_test-driver ../../../build/$(ARCH)/drivers/line_editor_test

# The terminal front end's editing at the console, with an interpreter in
# the same process, for test-boot (#1554). The spec of
# Rose.Core.Line_Editor_Test, its main and its metadata are generated from
# IDL (ADR 0002) for the user target.

line_editor_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-line_editor_test.idl
	gprbuild $(GPRBUILD_CARGS)
