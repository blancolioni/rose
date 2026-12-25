ROOT=../../..
include $(ROOT)/mk/common.mk

OS=rose
TARGET=$(ARCH)-$(OS)
BUILD=../build/$(TARGET)
ADAINCLUDE=$(BUILD)/adainclude
ADALIB=$(BUILD)/adalib
OBJ=$(BUILD)/obj
# The objects are built for one architecture, below its run-time
# system's build directory (#2205).
SUPPORT=$(BUILD)/support
SOURCES=memchr.c memcmp.c memcpy.c memmove.c memset.c strlen.c rose-time.c rose-unwind.c rose-thread-switch.c \
    rose-libm.c rose-tasking.c
OBJECTS=$(addprefix $(SUPPORT)/,$(SOURCES:%.c=%.o) raise-gcc.o \
    $(UNWIND_OBJECTS) $(DIVISION_OBJECTS))

# Exception propagation (#170): GNAT's personality routine, from GCC's
# sources (gcc/README), and the unwinder from the installed GCC.

GCC_INCLUDE=$(shell $(GCC) $(ARCH_CFLAGS) -print-file-name=include)
LIBGCC_EH=$(shell $(GCC) $(ARCH_CFLAGS) -print-file-name=libgcc_eh.a)
UNWIND_OBJECTS=unwind-dw2.o unwind-dw2-fde-dip.o

# Division of integers twice the word's size (#497): the compiler calls
# these for the Duration and Time arithmetic of Ada.Calendar, and the
# installed GCC's libgcc has them, with nothing else that they need. On
# i686 they are the 64-bit divisions (__divdi3 and the rest); on x86_64 the
# same objects hold the 128-bit ones (__divti3 and the rest, #1765).

LIBGCC=$(shell $(GCC) $(ARCH_CFLAGS) -print-libgcc-file-name)
DIVISION_OBJECTS=_divdi3.o _moddi3.o _divmoddi4.o _udivdi3.o _umoddi3.o \
    _udivmoddi4.o
RAISE_OPTS=-isystem $(GCC_INCLUDE) -Igcc -DIN_RTS -DSTANDALONE -DGXX_EH_INTEROP=0

all: $(SUPPORT)/librose-util.a

clean:
	rm -rf $(SUPPORT)

$(SUPPORT)/librose-util.a: $(OBJECTS)
	ar cr $@ $(OBJECTS)
	ranlib $@

$(OBJECTS): | $(SUPPORT)

$(SUPPORT):
	mkdir -p $@

$(SUPPORT)/%.o: %.c
	$(GCC) -c $(GCC_OPTS) $< -o $@

# Every array assignment in userland comes through these, so they are
# optimised (#787). Without -fno-tree-loop-distribute-patterns, GCC can
# turn their loops into calls to memcpy and memset, which would then call
# themselves.

$(addprefix $(SUPPORT)/,memchr.o memcmp.o memcpy.o memmove.o memset.o \
    strlen.o): GCC_OPTS += -O2 -fno-tree-loop-distribute-patterns

# The rest of the RTS's C is optimised too (#789): the clock, the
# unwinder's glue, the maths library and the personality routine.

$(addprefix $(SUPPORT)/,rose-time.o rose-unwind.o rose-libm.o \
    raise-gcc.o): GCC_OPTS += -O2

$(SUPPORT)/raise-gcc.o: gcc/raise-gcc.c
	$(GCC) -c $(GCC_OPTS) $(RAISE_OPTS) gcc/raise-gcc.c -o $@

$(addprefix $(SUPPORT)/,$(UNWIND_OBJECTS)):
	cd $(SUPPORT) && ar x $(LIBGCC_EH) $(@F)

$(addprefix $(SUPPORT)/,$(DIVISION_OBJECTS)):
	cd $(SUPPORT) && ar x $(LIBGCC) $(@F)
