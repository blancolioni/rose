ROOT=../../..
include $(ROOT)/mk/common.mk

all: stage
	cp ./build/bin/stage-driver ../../../build/$(ARCH)/drivers/stage

# stage runs one command of a pipeline for petal (ADR 0055, #341). Its
# metadata is generated from IDL (ADR 0002) for the user target, so that
# the command registry can launch it, but its main is its own,
# stage_main.adb: the generated main replies to one launch call when the
# command ends, and stage answers three calls (Stage_Runner). It is built
# with the userland run-time system, and the interfaces it uses come from
# the userland library (projects/user_library.gpr, #1067).

stage:
	mkdir -p build/obj
	mkdir -p build/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-stage.idl
	gprbuild $(GPRBUILD_CARGS)
