ROOT=../../..
include $(ROOT)/mk/common.mk

all: serve
	cp ./build/$(ARCH)/bin/serve-driver ../../../build/$(ARCH)/drivers/serve

# Serve answers HTTP GET and HEAD with the files of a directory, and
# builds /status from the system's totals and the user's processes
# (#1441). The spec of Rose.Core.Serve, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. The HTTP code, in
# the Http packages, needs nothing from Rose, and tests/ tests it on the
# host ("make test-http" at the top). Http and Http.Messages are
# http_reader's.

serve:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-serve.idl
	gprbuild $(GPRBUILD_CARGS)
