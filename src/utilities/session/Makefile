ROOT=../../..
include $(ROOT)/mk/common.mk

all: session
	cp ./build/bin/session-driver ../../../build/$(ARCH)/drivers/session

# The spec of Rose.Core.Session, its main and its metadata are generated
# from IDL (ADR 0002) for the user target, and so are the clients of
# petal's command and prompt's, which it launches (#586, #1576). Rose.Core
# and the interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067).

session:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-session.idl
	$(USER_IDLE) --command-client ../petal/rose-core-petal.idl
	$(USER_IDLE) --command-client ../prompt/rose-core-prompt.idl
	gprbuild $(GPRBUILD_CARGS)
