# Settings that the Makefiles share.  A Makefile sets ROOT to the path from
# its own directory to the top of the tree, and includes this:
#
#   ROOT=../../..
#   include $(ROOT)/mk/common.mk
#
# This only sets variables, so it can go before a Makefile's first rule.

# A Makefile that includes this runs its steps in order, even when make -j is
# passed down to it, because they depend on each other through the files they
# make and not through prerequisites.  The top-level Makefile, which does have
# prerequisites, sets PARALLEL.
ifndef PARALLEL
.NOTPARALLEL:
endif

# The architecture (#1790, ADR 0069): make ARCH=... chooses it, and it is
# exported so that the scripts and gprbuild (projects/arch.gpr) see it.
ARCH ?= x86_64
export ARCH

# Compiling and linking C and assembler for the architecture.
ifeq ($(ARCH),i686)
ARCH_CFLAGS=-m32
else ifeq ($(ARCH),x86_64)
ARCH_CFLAGS=-m64
else
$(error unknown ARCH $(ARCH))
endif
GCC=gcc

# How each part of the build is optimised (#789). Each is built with -g
# as well, so that a fault's address can be traced to its source.
#
#   kernel                 -O3   projects/kernel_i686.gpr; its C and
#                                assembler (src/asm/i686/Makefile), and
#                                src/library/util.c, which the kernel and
#                                the servers link, -O3
#   kernel RTS             -O2   rts/kernel/rts.gpr
#   servers (boot modules) -O3   each server's project (src/servers/*)
#   userland RTS, Ada      -O3   rts/user/rts.gpr
#   userland RTS, C        -O2   rts/user/support/Makefile
#   userland programs      -O3   projects/checks.gpr, Optimisation_Switches
#   _start                 -     rts/user/start/start.c is assembler
#
# GCC_OPTS below has no -O: the servers only link with it.

# What the servers' C is compiled with, and the library's util.c, which
# they link.
GCC_OPTS=-std=gnu99 -ffreestanding -g -finline-limit=3000 -fno-strict-aliasing -Wall -Winline -Wno-format -Wno-char-subscripts -Werror $(ARCH_CFLAGS) -nostdinc -nostdlib
UTIL=$(ROOT)/src/library/util.c

# The IDL compiler, and the interfaces it compiles.  IDLE can be set in the
# environment, to use one that isn't on the path.
IDLE ?= idle
INTERFACES=$(ROOT)/interfaces

# The compiler records its own command line in the debug information, and
# gprbuild puts its process id in the names of the temporary files on it, so
# a program built twice from the same sources comes out different, and
# nothing can tell that it hasn't changed.  This leaves the command line out.
# It goes last, after gprbuild's other arguments.
GPRBUILD_CARGS=-cargs -gno-record-gcc-switches

# The run-time system that the servers are built with, and the userland
# one, which the other programs name in their project files.
KERNEL_RTS=$(ROOT)/rts/kernel/build/$(ARCH)
USER_RTS=$(ROOT)/rts/user/build/$(ARCH)-rose

# How a userland program runs idle for its own IDL files, such as its
# command's, with the user target, into build/generated. Give it any other
# options and the IDL files. The interfaces in interfaces/ are generated
# once, into the library that every userland program imports
# (projects/user_library.gpr, #1067), so a program doesn't name them: a unit
# can belong to only one project.
USER_IDLE=$(IDLE) --target user -I $(INTERFACES) -o build/generated
