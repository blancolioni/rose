ROOT=../../..
include $(ROOT)/mk/common.mk

all: delve_map
	cp ./build/$(ARCH)/bin/delve_map-driver ../../../build/$(ARCH)/drivers/delve_map

# Delve_map writes a level of delve, the roguelike (#1040), as text
# (#1271). Its src also has the packages of delve that don't draw on the
# screen, Delve and its children, which the game shares.
#
# The spec of Rose.Core.Games.Delve_Map, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: delve_map is built
# with the userland run-time system. Rose.Core.Games and the interfaces
# delve_map uses come from the userland library (projects/user_library.gpr,
# #1067).

delve_map:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-games-delve_map.idl
	gprbuild $(GPRBUILD_CARGS)

# Built for the host, to test it without Rose (#1101).
include $(ROOT)/mk/host.mk
