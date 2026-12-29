ROOT=../../..
include $(ROOT)/mk/common.mk

all: http_writer
	cp ./build/$(ARCH)/bin/http_writer-driver ../../../build/$(ARCH)/drivers/http_writer

# http_writer writes one URL for the http scheme with a PUT (ADR 0057,
# section 7, #1431). The spec of Rose.Core.Http_Writer, its main and its
# metadata are generated from IDL (ADR 0002) for the user target. The
# HTTP code and the connection are http_reader's, and the HTTP code is
# tested there ("make test-http" at the top).

http_writer:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-http_writer.idl
	gprbuild $(GPRBUILD_CARGS)
