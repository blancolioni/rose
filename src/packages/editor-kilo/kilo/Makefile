ROOT=../../../..
include $(ROOT)/mk/common.mk

all: kilo

# Kilo, the editor (#735), the command of the package Editor.Kilo
# (#2247), whose IDL, ../editor-kilo.idl, is in the package's directory,
# not in interfaces/: idle generates its spec here, with the command's.
# The top Makefile's kilo-package puts the executable in the package's
# archive; it is never copied to build/ARCH/drivers, so that it reaches a
# system only in its package.
#
# The spec of Editor.Kilo.Kilo, its main and its metadata are generated
# from IDL (ADR 0002) for the user target: kilo is built with the
# userland run-time system. Editor and the interfaces kilo uses come from
# the userland library (projects/user_library.gpr, #1067).

kilo:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I .. ../editor-kilo.idl editor-kilo-kilo.idl
	gprbuild $(GPRBUILD_CARGS)
