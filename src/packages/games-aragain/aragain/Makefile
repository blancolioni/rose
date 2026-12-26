ROOT=../../../..
include $(ROOT)/mk/common.mk

all: aragain

# aragain, the Z-code interpreter (#1039), the command of the package
# Games.Aragain (#2079, #2271), whose IDL, ../games-aragain.idl, is in the
# package's directory, not in interfaces/: idle generates its spec here,
# with the command's. The top Makefile's aragain-package puts the
# executable in the package's archive; it is never copied to
# build/ARCH/drivers, so that it reaches a system only in its package.
#
# The spec of Games.Aragain.Aragain, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: aragain is built with
# the userland run-time system. Games and the interfaces aragain uses come
# from the userland library (projects/user_library.gpr, #1067). Its core,
# the Z-machine, is in core/, and is tested on the host by "make
# test-aragain" at the top (#1287).

aragain:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I .. ../games-aragain.idl games-aragain-aragain.idl
	gprbuild $(GPRBUILD_CARGS)
