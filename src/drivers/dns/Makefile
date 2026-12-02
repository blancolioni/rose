ROOT=../../..
include $(ROOT)/mk/common.mk

all: dns
	cp ./build/bin/dns ../../../build/$(ARCH)/drivers/dns

# dns, the resolver (ADR 0007, section 4, #300), is built with the
# userland run-time system, and serves Network.Resolver through the
# user-mode IDL target, as net serves Network.Stack. Its protocol code,
# in src, needs nothing from Rose but net's Net package, and tests/ tests
# it on the host ("make test-dns" at the top).

dns:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild $(GPRBUILD_CARGS)
