ROOT=../../..
include $(ROOT)/mk/common.mk

all: render
	cp ./build/bin/render-driver ../../../build/$(ARCH)/drivers/render

# render writes a list of records as text (ADR 0049), for the console or
# for a command that reads text: it is petal's text adapter (#1217). The
# spec of Rose.Core.Render, its main and its metadata are generated from
# IDL (ADR 0002) for the user target: render is built with the userland
# run-time system. Rose.Core and the interfaces it uses come from the
# userland library (projects/user_library.gpr, #1067).

render:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-render.idl
	gprbuild $(GPRBUILD_CARGS)
