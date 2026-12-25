ROOT=../../..
include $(ROOT)/mk/common.mk

all: kinds
	cp ./build/$(ARCH)/bin/kinds ../../../build/$(ARCH)/drivers/kinds

# kinds is built with the userland run-time system, and serves a table of
# the kinds of file through the user-mode IDL target (ADR 0047, section
# 1). It is a command, Rose.Core.Kinds, which init launches for the table
# of kinds (#1157), and a replaceable server: the spec of the command, its main and its metadata are
# generated here. Rose.Core and the interfaces it uses come from the
# userland library (projects/user_library.gpr, #1067).

kinds:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-kinds.idl
	gprbuild $(GPRBUILD_CARGS)
