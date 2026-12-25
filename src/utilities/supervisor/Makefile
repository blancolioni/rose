ROOT=../../..
include $(ROOT)/mk/common.mk

all: supervisor
	cp ./build/$(ARCH)/bin/supervisor-driver ../../../build/$(ARCH)/drivers/supervisor

# The spec of Rose.Core.Supervisor, its main and its metadata are generated
# from IDL (ADR 0002) for the user target: supervisor is built with the
# userland run-time system (#526). So are the clients of the commands it
# launches, login, petal and prompt, which name what they send (ADR 0052).
# Rose.Core and the interfaces supervisor uses come from the userland
# library (projects/user_library.gpr, #1067).

supervisor:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-supervisor.idl
	$(USER_IDLE) --command-client ../login/rose-core-login.idl
	$(USER_IDLE) --command-client ../petal/rose-core-petal.idl
	$(USER_IDLE) --command-client ../prompt/rose-core-prompt.idl
	gprbuild $(GPRBUILD_CARGS)
