ROOT=../../..
include $(ROOT)/mk/common.mk

all: media
	cp ./build/$(ARCH)/bin/media ../../../build/$(ARCH)/drivers/media

# media serves the file systems on the USB sticks, read-only, as //media
# (ADR 0078, #2035). It is a command, Rose.Core.Media, which the install
# saves and init launches once, after zones, so that its launch call can
# give it the clock and zones's Time.Zones (#2160), and its first result
# is its root directory, which init links into the system directory: the
# spec of the command, its main and its metadata are
# generated in build/generated. It reads FAT with Fat_Trees
# (src/library/fat) and serves each file system's tree with
# Read_Only_Trees.Services (src/library/trees), which the top-level
# Makefile's fat-library and trees-library targets build first.

media:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-media.idl
	gprbuild $(GPRBUILD_CARGS)
