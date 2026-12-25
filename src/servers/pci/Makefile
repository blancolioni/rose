ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/pci.reloc.o
OBJECTS= \
	$(BUILDDIR)/ada_rts.o \
	$(BUILDDIR)/b__pci-driver.o \
	$(BUILDDIR)/pci-devices.o \
	$(BUILDDIR)/pci-driver.o \
	$(BUILDDIR)/pci.o \
	$(BUILDDIR)/pci-server.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-devices.o \
	$(BUILDDIR)/rose-devices-pci.o \
	$(BUILDDIR)/rose-devices-pci-server.o \
	$(BUILDDIR)/rose-devices-port_io.o \
	$(BUILDDIR)/rose-interfaces.o \
	$(BUILDDIR)/rose-interfaces-devices.o \
	$(BUILDDIR)/rose-interfaces-devices-pci_bus-server.o \
	$(BUILDDIR)/rose-interfaces-devices-pci_device-server.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o

all: pci $(RELOC)
	$(GCC) -Wl,-T$(ROOT)/projects/linker/boot-module.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/pci $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

pci:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g

$(BUILDDIR)/ada_rts.o: ../../library/asm/$(ARCH)/ada_rts.s
	$(GCC) -c $(ARCH_CFLAGS) ../../library/asm/$(ARCH)/ada_rts.s -o $(BUILDDIR)/ada_rts.o
