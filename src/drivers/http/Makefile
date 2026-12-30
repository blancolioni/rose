ROOT=../../..
include $(ROOT)/mk/common.mk

all: http
	cp ./build/$(ARCH)/bin/http ../../../build/$(ARCH)/drivers/http

# http serves the http scheme (ADR 0057, section 3, #1382). It is a
# command, Rose.Core.Http, which init launches with the launch interface
# of http_reader, and it launches http_reader for each transfer through
# the client generated here. It is built with the userland run-time
# system, and serves its interfaces through the user-mode IDL target.
# Its URL parsing, in Http.URLs, needs nothing from Rose, and tests/ tests
# it on the host ("make test-http" at the top). The Http root package is
# http_reader's. It is a replaceable server (#1094), which an update
# replaces with its new version.

http:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-http.idl
	$(USER_IDLE) --command-client \
	    ../../utilities/http_reader/rose-core-http_reader.idl \
	    rose-core-http.idl
	$(USER_IDLE) --command-client \
	    ../../utilities/http_writer/rose-core-http_writer.idl \
	    rose-core-http.idl
	gprbuild $(GPRBUILD_CARGS)
