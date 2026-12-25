ROOT=../../..
include $(ROOT)/mk/common.mk

all: login
	cp ./build/$(ARCH)/bin/login-driver ../../../build/$(ARCH)/drivers/login

# The spec of Rose.Core.Login, its main and its metadata are generated
# from IDL (ADR 0002) for the user target: login is built with the
# userland run-time system (#457). Rose.Core and the interfaces login uses
# come from the userland library (projects/user_library.gpr, #1067), and
# Rose.UI from src/library/ui/ui.gpr, which the top-level Makefile's
# ui-library target builds first (ADR 0066). The sign-in page and its
# stylesheet, in library/, are installed in library/rose-core (ADR 0067).

login:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-login.idl
	gprbuild $(GPRBUILD_CARGS)
