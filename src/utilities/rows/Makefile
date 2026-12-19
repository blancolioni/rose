ROOT=../../..
include $(ROOT)/mk/common.mk

all: rows
	cp ./build/bin/rows-driver ../../../build/$(ARCH)/drivers/rows

# The spec of Rose.Core.Rows, its main and its metadata are generated
# from IDL (ADR 0002) for the user target. Rose.Core and the interfaces
# rows uses come from the userland library (projects/user_library.gpr,
# #1067).

rows:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-rows.idl
	gprbuild $(GPRBUILD_CARGS)
