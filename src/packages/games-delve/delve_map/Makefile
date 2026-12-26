ROOT=../../../..
include $(ROOT)/mk/common.mk

all: delve_map

# Delve_map writes a level of delve, the roguelike (#1040), as text
# (#1271). It is a command of the package Games.Delve (#2239), whose IDL,
# ../games-delve.idl, is in the package's directory, not in interfaces/:
# idle generates its spec here, with the command's. The top Makefile's
# delve-package puts the executable in the package's archive; it is
# never copied to build/ARCH/drivers, so that it reaches a system only in
# its package. Its src also has the packages of delve that don't draw on
# the screen, Delve and its children, which the game shares.
#
# The spec of Games.Delve.Delve_Map, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: delve_map is built
# with the userland run-time system. Games and the interfaces delve_map
# uses come from the userland library (projects/user_library.gpr, #1067).

delve_map:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I .. ../games-delve.idl games-delve-delve_map.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101). Its IDL is named
# for its package, not rose-core-*, and the package's IDL is in the
# package's directory, which mk/host.mk searches as well as interfaces/.
HOST_IDL = games-delve-delve_map.idl
HOST_IDL_DIRS = ..
include $(ROOT)/mk/host.mk
