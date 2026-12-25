ROOT=../../..
include $(ROOT)/mk/common.mk

all: dns
	cp ./build/$(ARCH)/bin/dns ../../../build/$(ARCH)/drivers/dns

# dns, the resolver (ADR 0007, section 4, #300), is built with the
# userland run-time system, and serves Network.Resolver through the
# user-mode IDL target, as net serves Network.Stack. Its protocol code,
# in src, needs nothing from Rose but net's Net package, and tests/ tests
# it on the host ("make test-dns" at the top). It is itself a command,
# Rose.Core.DNS, which the install launches, and a replaceable server
# (#1094): the spec of the command, its main and its metadata are
# generated in build/generated.

dns:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-dns.idl
	gprbuild $(GPRBUILD_CARGS)
