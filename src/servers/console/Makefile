ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/$(ARCH)/obj
RELOC=$(BUILDDIR)/console.reloc.o
OBJECTS= \
	$(BUILDDIR)/ada_rts.o \
	$(BUILDDIR)/b__console-driver.o \
	$(BUILDDIR)/console-calls.o \
	$(BUILDDIR)/console-driver.o \
	$(BUILDDIR)/console-io.o \
	$(BUILDDIR)/console.o \
	$(BUILDDIR)/console-server.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-build.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-interfaces.o \
	$(BUILDDIR)/rose-interfaces-streams-output_redirect.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-server.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-server.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-version.o \
	$(BUILDDIR)/rose-words.o

all: console $(RELOC)
	$(GCC) -Wl,-T$(ROOT)/projects/linker/boot-module.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/console $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

console:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g

$(BUILDDIR)/ada_rts.o: ../../library/asm/$(ARCH)/ada_rts.s
	$(GCC) -c $(ARCH_CFLAGS) ../../library/asm/$(ARCH)/ada_rts.s -o $(BUILDDIR)/ada_rts.o
