ROOT=../../..
include $(ROOT)/mk/common.mk

all: prompt
	cp ./build/$(ARCH)/bin/prompt-driver ../../../build/$(ARCH)/drivers/prompt

# The terminal front end (ADR 0063, #1554). The spec of Rose.Core.Prompt,
# its main and its metadata are generated from IDL (ADR 0002) for the user
# target: prompt is built with the userland run-time system. The editing
# is Rose.Line_Editors, in the userland library (projects/user_library.gpr,
# #1067), with Commands.Interpreter and the other interfaces it uses.

prompt:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-prompt.idl
	gprbuild $(GPRBUILD_CARGS)
