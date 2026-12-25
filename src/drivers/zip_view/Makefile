ROOT=../../..
include $(ROOT)/mk/common.mk

all: zip_view
	cp ./build/$(ARCH)/bin/zip_view ../../../build/$(ARCH)/drivers/zip_view

# zip_view is the zip kind's viewer (ADR 0074, section 9): a transient
# command, Rose.Core.Zip_View, that serves another file's bytes as a zip
# archive, read-only. It shares the zip command's tree
# (src/drivers/zip/shared), reads the archive with Zip_Trees
# (src/library/zip), and serves its tree with Read_Only_Trees.Services
# (src/library/trees), which the top-level Makefile's zip-library and
# trees-library targets build first.

zip_view:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-zip_view.idl
	gprbuild $(GPRBUILD_CARGS)
