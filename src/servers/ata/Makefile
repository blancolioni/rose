ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/ata.reloc.o
OBJECTS= \
	$(BUILDDIR)/ada_rts.o \
	$(BUILDDIR)/b__ata-driver.o \
	$(BUILDDIR)/ata-commands.o \
	$(BUILDDIR)/ata-dma.o \
	$(BUILDDIR)/ata-driver.o \
	$(BUILDDIR)/ata-drives.o \
	$(BUILDDIR)/ata.o \
	$(BUILDDIR)/ata-server.o \
	$(BUILDDIR)/ata-timings.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-devices.o \
	$(BUILDDIR)/rose-devices-pci.o \
	$(BUILDDIR)/rose-devices-port_io.o \
	$(BUILDDIR)/rose-interfaces.o \
	$(BUILDDIR)/rose-interfaces-devices.o \
	$(BUILDDIR)/rose-interfaces-devices-interrupt_handler.o \
	$(BUILDDIR)/rose-interfaces-devices-interrupt_handler-server.o \
	$(BUILDDIR)/rose-interfaces-devices-pci_bus-client.o \
	$(BUILDDIR)/rose-interfaces-devices-pci_device-client.o \
	$(BUILDDIR)/rose-interfaces-entropy.o \
	$(BUILDDIR)/rose-interfaces-entropy-timings.o \
	$(BUILDDIR)/rose-interfaces-entropy-timings-server.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array-server.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o

all: ata $(RELOC)
	$(GCC) -Wl,-Tlinker.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/ata $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

ata:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g

$(BUILDDIR)/ada_rts.o: ../../library/asm/$(ARCH)/ada_rts.s
	$(GCC) -c $(ARCH_CFLAGS) ../../library/asm/$(ARCH)/ada_rts.s -o $(BUILDDIR)/ada_rts.o
