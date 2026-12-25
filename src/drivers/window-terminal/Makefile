ROOT=../../..
include $(ROOT)/mk/common.mk

all: window-terminal
	cp ./build/$(ARCH)/bin/window-terminal ../../../build/$(ARCH)/drivers/window-terminal

# A text terminal in a window of the display server (#586): the console's
# drawing and line discipline, from src/drivers/surface-console and
# src/drivers/text-console, on the surface it is given. It is built with
# the userland run-time system, and serves its Terminal through the
# user-mode IDL target. It launches session through the command's client,
# which is generated in build/generated.

window-terminal:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-window_terminal.idl
	$(USER_IDLE) --command-client ../../utilities/session/rose-core-session.idl
	gprbuild $(GPRBUILD_CARGS)
