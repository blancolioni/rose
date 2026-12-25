ROOT=../../..
include $(ROOT)/mk/common.mk

all: random
	cp ./build/$(ARCH)/bin/random ../../../build/$(ARCH)/drivers/random

# random (ADR 0016) is built with the userland run-time system, and serves
# its interfaces through the user-mode IDL target (#367), whose packages
# come from the userland library (projects/user_library.gpr, #1067). Its
# pool and generator, in src/random-engines.*, need only Rose.Crypto, and
# tests/ tests them on the host ("make test-random" at the top). It is
# itself a command, Rose.Core.Random, which the install launches, and a
# replaceable server (#1094): the spec of the command, its main and its
# metadata are generated in build/generated.

random:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-random.idl
	gprbuild $(GPRBUILD_CARGS)
