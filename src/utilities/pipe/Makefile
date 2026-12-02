ROOT=../../..
include $(ROOT)/mk/common.mk

all: pipe
	cp ./build/bin/pipe-driver ../../../build/$(ARCH)/drivers/pipe

# pipe carries a stream from one command to the next in a pipeline (ADR
# 0055, #341). The spec of Rose.Core.Pipe, its main and its metadata are
# generated from IDL (ADR 0002) for the user target: pipe is built with
# the userland run-time system. Rose.Core and the interfaces it uses come
# from the userland library (projects/user_library.gpr, #1067).

pipe:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-pipe.idl
	gprbuild $(GPRBUILD_CARGS)
