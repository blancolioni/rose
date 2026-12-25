ROOT=../..
include $(ROOT)/mk/common.mk

# The run-time system for the servers (the boot modules), KERNEL_RTS in
# mk/common.mk.  The kernel itself links no run-time system.  The
# drivers and the utilities have the other one, in rts/user.
#
# The servers are processes in the low 4 GB, so it is compiled with the
# userland switches (Arch.Target_Switches), not the kernel's (#1764).

BUILD=./build/$(ARCH)
ADAINCLUDE=$(BUILD)/adainclude
ADALIB=$(BUILD)/adalib
OBJ=$(BUILD)/obj

all: clean config copy rts

# Only this architecture's run-time system is rebuilt: the other's stays
# (#2205). GNAT's own sources are copied below BUILD too, so that
# building one architecture's doesn't touch the other's.

clean:
	rm -rf $(BUILD)

config:
	mkdir -p $(ADAINCLUDE)
	mkdir -p $(ADALIB)
	mkdir -p $(OBJ)

copy:
	sh ./copy-runtime.sh

rts:
	gprbuild -v rts.gpr
