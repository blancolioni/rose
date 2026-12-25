ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/checkpoint.reloc.o
OBJECTS= \
	$(BUILDDIR)/checkpoint.o \
	$(BUILDDIR)/checkpoint-driver.o \
	$(BUILDDIR)/checkpoint-server.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-interfaces.o \
	$(BUILDDIR)/rose-interfaces-caps-cap.o \
	$(BUILDDIR)/rose-interfaces-caps-cap-client.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-interfaces-time-timer.o \
	$(BUILDDIR)/rose-interfaces-time-timer-client.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-checkpointer.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-checkpointer-server.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-storage_checkpoint.o \
	$(BUILDDIR)/rose-interfaces-processes-heap.o \
	$(BUILDDIR)/rose-interfaces-processes-heap-client.o \
	$(BUILDDIR)/rose-interfaces-processes-heap_growth.o \
	$(BUILDDIR)/rose-interfaces-processes-heap_growth-client.o \
	$(BUILDDIR)/rose-interfaces-processes-signalled.o \
	$(BUILDDIR)/rose-interfaces-processes-signalled-server.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o

all: checkpoint $(RELOC)
	$(GCC) -Wl,-Tlinker.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/checkpoint $(BUILDDIR)/b__checkpoint-driver.o $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

checkpoint:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g
