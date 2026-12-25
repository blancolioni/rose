ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/partition.reloc.o
BLOCK_DEVICE_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-storage-block_array.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array-client.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array-server.o

PARTITION_SETUP_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-storage-partition_setup.o \
	$(BUILDDIR)/rose-interfaces-storage-partition_setup-server.o

OBJECTS= \
	$(BUILDDIR)/partition.o \
	$(BUILDDIR)/partition-driver.o \
	$(BUILDDIR)/partition-server.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o \
	$(BLOCK_DEVICE_OBJECTS) \
	$(PARTITION_SETUP_OBJECTS)

all: partition $(RELOC)
	$(GCC) -Wl,-Tlinker.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/partition $(BUILDDIR)/b__partition-driver.o $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

partition:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g
