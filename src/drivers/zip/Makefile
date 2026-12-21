ROOT=../../..
include $(ROOT)/mk/common.mk

all: zip
	cp ./build/bin/zip ../../../build/$(ARCH)/drivers/zip

# zip is built with the userland run-time system, and serves a zip
# archive through the user-mode IDL target (ADR 0074). It is a command,
# Rose.Core.Zip, which a directory launches for a file of the
# Archives.Zip_Archive kind, and a replaceable server: the spec of the
# command, its main and its metadata are generated here. It shares the
# file command's store of bytes, readers and writers
# (src/library/file_store), and reads the archive with Zip_Trees
# (src/library/zip), which the top-level Makefile's zip-library target
# builds first.

zip:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-zip.idl
	gprbuild $(GPRBUILD_CARGS)
