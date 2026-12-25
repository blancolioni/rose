ROOT=../../..
include $(ROOT)/mk/common.mk

all: script
	cp ./build/$(ARCH)/bin/script-driver ../../../build/$(ARCH)/drivers/script

# The script front end (ADR 0063, #1575) as a command (#1632). The spec of
# Rose.Core.Script, its main and its metadata are generated from IDL (ADR
# 0002) for the user target: script is built with the userland run-time
# system. The front end is Rose.Script_Runners, in the userland library
# (projects/user_library.gpr, #1067), with Commands.Interpreter and the
# other interfaces it uses.

script:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-script.idl
	gprbuild $(GPRBUILD_CARGS)
