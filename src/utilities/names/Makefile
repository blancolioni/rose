ROOT=../../..
include $(ROOT)/mk/common.mk

all: names
	cp ./build/$(ARCH)/bin/names-driver ../../../build/$(ARCH)/drivers/names

# names serves a session's named directories, the Files.Named_Directories
# role (ADR 0045, section 3; #1396). The spec of Rose.Core.Names, its main
# and its metadata are generated from IDL (ADR 0002) for the user target:
# names is built with the userland run-time system. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067).

names:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-names.idl
	gprbuild $(GPRBUILD_CARGS)
