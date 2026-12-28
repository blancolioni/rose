ROOT=../../..
include $(ROOT)/mk/common.mk

all: package_probe

# The command of the test package's second major, Rose.Core.Package_Test
# 2.0.0 (#2084). scripts/make-test-packages puts its executable,
# build/$(ARCH)/bin/package_probe-driver, in that major's archive, which
# test-boot installs beside major 1 with florist. Its IDL finds the
# package here first, rose-core-package_test.idl, whose version is 2.0.0,
# so that the command's metadata names major 2, as petal reads it; the
# userland library's copy, in interfaces/, is major 1's.

package_probe:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(IDLE) --target user -I . -I $(INTERFACES) -o build/generated \
	    rose-core-package_test-package_probe.idl
	gprbuild $(GPRBUILD_CARGS)
