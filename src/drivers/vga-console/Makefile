ROOT=../../..
include $(ROOT)/mk/common.mk

all: vga_console
	cp ./build/$(ARCH)/bin/vga-console ../../../build/$(ARCH)/drivers/vga-console

# vga-console is built with the userland run-time system, and serves its
# interfaces through the user-mode IDL target (#367), whose packages come
# from the userland library (projects/user_library.gpr, #1067). It uses
# its own Process interface to keep what is typed in unsaved memory
# (Rose.Unsaved_Memory, #1132). It is itself a command,
# Rose.Core.VGA_Console, which the install launches, and a replaceable
# server (#1094): the spec of the command, its main and its metadata are
# generated in build/generated.

vga_console:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-vga_console.idl
	gprbuild $(GPRBUILD_CARGS)
