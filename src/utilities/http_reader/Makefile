ROOT=../../..
include $(ROOT)/mk/common.mk

all: http_reader
	cp ./build/$(ARCH)/bin/http_reader-driver ../../../build/$(ARCH)/drivers/http_reader

# http_reader makes one HTTP transfer for the http scheme (ADR 0057,
# section 4, #1382). The spec of Rose.Core.Http_Reader, its main and its
# metadata are generated from IDL (ADR 0002) for the user target. The
# HTTP code, in the Http packages, needs nothing from Rose, and tests/
# tests it on the host ("make test-http" at the top).

http_reader:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-http_reader.idl
	gprbuild $(GPRBUILD_CARGS)
