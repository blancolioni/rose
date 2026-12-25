ROOT=../../..
include $(ROOT)/mk/common.mk

all: records
	cp ./build/$(ARCH)/bin/records ../../../build/$(ARCH)/drivers/records

# records is built with the userland run-time system, and serves a record
# file through the user-mode IDL target (ADR 0047, section 5). It is a
# command, Rose.Core.Records, which a directory launches for a file of the
# Records.Sequence kind, and a replaceable server: the spec of the command,
# its main and its metadata are generated here. It shares the file
# command's store of bytes, readers and writers (src/library/file_store).
# Rose.Core and the interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067).

records:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-records.idl
	gprbuild $(GPRBUILD_CARGS)
