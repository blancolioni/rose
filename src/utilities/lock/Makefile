ROOT=../../..
include $(ROOT)/mk/common.mk

all: lock
	cp ./build/$(ARCH)/bin/lock-driver ../../../build/$(ARCH)/drivers/lock

# The spec of Rose.Core.Lock, its main and its metadata are generated from
# IDL (ADR 0002) for the user target: lock is built with the userland
# run-time system (#507). So is the client of login, which it launches for
# the lock prompt, and which names what it sends (ADR 0052). Rose.Core and
# the interfaces lock uses come from the userland library
# (projects/user_library.gpr, #1067).

lock:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-lock.idl
	$(USER_IDLE) --command-client ../login/rose-core-login.idl
	gprbuild $(GPRBUILD_CARGS)
