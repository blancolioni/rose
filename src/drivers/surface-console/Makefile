ROOT=../../..
include $(ROOT)/mk/common.mk

all: surface_console
	cp ./build/$(ARCH)/bin/surface-console ../../../build/$(ARCH)/drivers/surface-console

# The persistent console on the screen's surface (#653). It is built with
# the userland run-time system, and serves its interfaces through the
# user-mode IDL target, like vga-console, whose packages come from the
# userland library (projects/user_library.gpr, #1067). It holds the
# surface's client, and maps its buffer with Rose.Shared_Regions. It
# launches the display server, trellis, through the command's client,
# which is generated in build/generated (#655), and opens windows with
# window-terminal, whose client is generated there too (#586, #1270). It
# runs the user's display start script with session, whose client is
# generated there as well (#1327). It is itself a command,
# Rose.Core.Surface_Console, which the install launches, and a replaceable
# server (#1094): the spec of the command, its main and its metadata are
# generated here too.

surface_console:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) --command-client ../trellis/rose-core-trellis.idl
	$(USER_IDLE) --command-client ../window-terminal/rose-core-window_terminal.idl
	$(USER_IDLE) --command-client ../../utilities/session/rose-core-session.idl
	$(USER_IDLE) rose-core-surface_console.idl
	gprbuild $(GPRBUILD_CARGS)
