ROOT=../../..
include $(ROOT)/mk/common.mk

all: packages
	cp ./build/$(ARCH)/bin/packages ../../../build/$(ARCH)/drivers/packages

# packages serves the packages installed for everyone (ADR 0077, section
# 2; #2192). It is built with the userland run-time system, and is a
# command, Rose.Core.Packages, which init launches with exec, the command
# registry's lookup and system/packages, and a replaceable server: the
# spec of the command, its main and its metadata are generated here.

packages:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-packages.idl
	gprbuild $(GPRBUILD_CARGS)
