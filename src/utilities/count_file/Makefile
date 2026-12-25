ROOT=../../..
include $(ROOT)/mk/common.mk

all: count_file
	cp ./build/$(ARCH)/bin/count_file-driver ../../../build/$(ARCH)/drivers/count_file

# The spec of Rose.Core.Count_File, its main and its metadata are
# generated from IDL (ADR 0002) for the user target, with its own test
# interface, Counted_File (#1932). Rose.Core and the interfaces
# count_file uses come from the userland library
# (projects/user_library.gpr, #1067).

count_file:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-count_file.idl counted_file.idl
	gprbuild $(GPRBUILD_CARGS)
