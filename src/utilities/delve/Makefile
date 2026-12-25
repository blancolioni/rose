ROOT=../../..
include $(ROOT)/mk/common.mk

all: delve
	cp ./build/$(ARCH)/bin/delve-driver ../../../build/$(ARCH)/drivers/delve

# Delve, the roguelike (#1040). The packages that don't draw on the
# screen, Delve and its children, are in ../delve_map/src, shared with
# delve_map, which writes a level as text and is tested on the host.
#
# The spec of Rose.Core.Games.Delve, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: delve is built with
# the userland run-time system. Rose.Core.Games and the interfaces delve
# uses come from the userland library (projects/user_library.gpr, #1067).
# Delve isn't built for the host, which has no terminal (#1285).

delve:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-games-delve.idl
	gprbuild $(GPRBUILD_CARGS)
