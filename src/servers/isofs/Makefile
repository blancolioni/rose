ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/isofs.reloc.o
OBJECTS= \
	$(BUILDDIR)/ada_rts.o \
	$(BUILDDIR)/b__isofs-driver.o \
	$(BUILDDIR)/isofs-directories.o \
	$(BUILDDIR)/isofs-driver.o \
	$(BUILDDIR)/isofs.o \
	$(BUILDDIR)/isofs-server.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-containers.o \
	$(BUILDDIR)/rose-containers-bounded_hashed_maps.o \
	$(BUILDDIR)/rose-containers-queues.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array-client.o \
	$(BUILDDIR)/rose-interfaces-files-directory-server.o \
	$(BUILDDIR)/rose-interfaces-common-tree.o \
	$(BUILDDIR)/rose-interfaces-core.o \
	$(BUILDDIR)/rose-interfaces-core-units.o \
	$(BUILDDIR)/rose-interfaces-files-file_system-server.o \
	$(BUILDDIR)/rose-interfaces-files-file.o \
	$(BUILDDIR)/rose-interfaces-files-file-server.o \
	$(BUILDDIR)/rose-interfaces-streams-seekable_reader.o \
	$(BUILDDIR)/rose-interfaces-streams-seekable_reader-server.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o

all: isofs $(RELOC)
	$(GCC) -Wl,-T$(ROOT)/projects/linker/boot-module.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/isofs $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

isofs:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g

$(BUILDDIR)/ada_rts.o: ../../library/asm/$(ARCH)/ada_rts.s
	$(GCC) -c $(ARCH_CFLAGS) ../../library/asm/$(ARCH)/ada_rts.s -o $(BUILDDIR)/ada_rts.o
