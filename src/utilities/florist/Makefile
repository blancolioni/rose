ROOT=../../..
include $(ROOT)/mk/common.mk

all: florist
	cp ./build/$(ARCH)/bin/florist-driver ../../../build/$(ARCH)/drivers/florist

# Florist installs, removes and lists the system's packages (ADR 0077,
# sections 4 to 6; #2082). The spec of Rose.Core.Florist, its main and
# its metadata are generated from IDL (ADR 0002) for the user target.
# It reads a package's archive with Zip_Trees (src/library/zip), which
# the top-level Makefile's zip-library target builds first, and the
# interfaces and Rose's userland packages come from the userland library
# (projects/user_library.gpr, #1067).

florist:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-florist.idl
	gprbuild $(GPRBUILD_CARGS)
