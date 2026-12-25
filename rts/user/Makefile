ROOT=../..
include $(ROOT)/mk/common.mk

# The userland run-time system, USER_RTS in mk/common.mk, for the drivers and the
# utilities.  The kernel and the servers have the other one, in rts/kernel.

OS=rose
TARGET=$(ARCH)-$(OS)
BUILD=./build/$(TARGET)
ADAINCLUDE=$(BUILD)/adainclude
ADALIB=$(BUILD)/adalib
OBJ=$(BUILD)/obj

all: clean config copy support init rts

# Only this architecture's run-time system is rebuilt: the other's stays
# (#2205). Everything built for it is below BUILD, the start-up object
# and the support library's objects too.

clean:
	rm -rf $(BUILD)

config:
	mkdir -p $(ADAINCLUDE)
	mkdir -p $(ADALIB)
	mkdir -p $(OBJ)

copy:
	sh ./create-sources.sh

# gnatbind names libgnarl, the tasking run-time library, in every program
# whose closure has System.Tasking (#363), and every unit with an access
# type to a limited class-wide type has it, for the access type's task
# master. The tasking units are in libgnat with the rest, because some of
# libgnat needs them; libgnarl is empty.

rts:
	gprbuild -v rts.gpr
	ar r $(ADALIB)/libgnat.a $(BUILD)/support/*.o
	ar cr $(ADALIB)/libgnarl.a

init:
	gcc -c $(ARCH_CFLAGS) start/start.c -o $(BUILD)/start.o

.PHONY: support

support:
	$(MAKE) -C support
