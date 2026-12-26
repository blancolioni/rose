ROOT=../../../..
include $(ROOT)/mk/common.mk

all: delve

# Delve, the roguelike (#1040), a command of the package Games.Delve
# (#2239), whose IDL, ../games-delve.idl, is in the package's directory,
# not in interfaces/: idle generates its spec here, with the command's.
# The top Makefile's delve-package puts the executable in the package's
# archive; it is never copied to build/ARCH/drivers, so that it reaches
# a system only in its package. The packages that don't draw on the
# screen, Delve and its children, are in ../delve_map/src, shared with
# delve_map, which writes a level as text and is tested on the host.
#
# The spec of Games.Delve.Delve, its main and its metadata are generated
# from IDL (ADR 0002) for the user target: delve is built with the
# userland run-time system. Games and the interfaces delve uses come from
# the userland library (projects/user_library.gpr, #1067). Delve isn't
# built for the host, which has no terminal (#1285).

delve:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) -I .. ../games-delve.idl games-delve-delve.idl
	gprbuild $(GPRBUILD_CARGS)
