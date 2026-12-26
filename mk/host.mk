# Building a command for the host's own Ada run-time, to test it without
# booting Rose (#1101): "make host" in the command's directory, whose
# Makefile includes this after its own rules. The command is the one
# rose-core-*.idl beside the Makefile, unless the Makefile sets HOST_IDL
# to its command's IDL, as a command of a package that keeps its own IDL
# does (#2239). Its spec, main and metadata are generated with idle
# --target host and the host backings (interfaces/host-backings.txt,
# idle#133), and its executable is build/host/bin/NAME, where NAME is the
# directory's name.

HOST_IDL ?= $(wildcard rose-core-*.idl)
HOST_MAIN := $(HOST_IDL:.idl=_main.adb)
HOST_NAME := $(notdir $(CURDIR))

# The directories, besides interfaces/, that hold the IDL of the packages
# that the command is in: a package that keeps its IDL in its own
# directory, such as src/packages/games-delve (#2239), has its Makefile
# set HOST_IDL_DIRS to it.
HOST_IDL_DIRS ?=

# The IDL of the packages that the command is in, whose specs idle makes
# for the host too, since the host has no userland library: rose-core.idl
# for Rose.Core.Echo, and games.idl and games-delve.idl for
# Games.Delve.Delve_Map (#1271, #2239). Each one of the command's name
# with its last part taken off that has a file in interfaces/ or in one
# of HOST_IDL_DIRS is one.

HOST_PARENT_IDL := $(shell name=$(basename $(HOST_IDL)); \
    while [ "$${name%-*}" != "$$name" ]; do \
        name=$${name%-*}; \
        for dir in $(INTERFACES) $(HOST_IDL_DIRS); do \
            if [ -f $$dir/$$name.idl ]; then \
                echo $$dir/$$name.idl; \
            fi; \
        done; \
    done)

.PHONY: host
host:
	$(MAKE) -C $(ROOT)/src/library/host
	mkdir -p build/host/generated build/host/obj build/host/bin
	$(IDLE) --target host --host-backings $(INTERFACES)/host-backings.txt \
	    -I $(INTERFACES) $(addprefix -I ,$(HOST_IDL_DIRS)) \
	    -o build/host/generated $(HOST_IDL) $(HOST_PARENT_IDL)
	gprbuild -q -p -P $(ROOT)/projects/host_command.gpr \
	    -XHOST_COMMAND_DIR=$(CURDIR) -XHOST_MAIN=$(HOST_MAIN)
	cp build/host/bin/$(HOST_MAIN:.adb=) build/host/bin/$(HOST_NAME)
