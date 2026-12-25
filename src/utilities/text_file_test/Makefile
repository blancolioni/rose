ROOT=../../..
include $(ROOT)/mk/common.mk

all: text_file_test
	cp ./build/$(ARCH)/bin/text_file_test-driver ../../../build/$(ARCH)/drivers/text_file_test

# The spec of Rose.Core.Text_File_Test, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067). It opens files by name with
# Ada.Text_IO (ADR 0045), for the boot test.

text_file_test:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-text_file_test.idl
	gprbuild $(GPRBUILD_CARGS)
