ROOT=../../..
include $(ROOT)/mk/common.mk

all: package_probe

# The command of the test package, Rose.Core.Package_Test (#2078). It is
# never installed with the base system: scripts/make-test-packages puts
# its executable, build/$(ARCH)/bin/package_probe-driver, in the test
# package's archive, which the packages server's tests install. Its spec,
# main and metadata are generated from IDL (ADR 0002) for the user
# target; Rose.Core.Package_Test and the interfaces it uses come from the
# userland library (projects/user_library.gpr, #1067).

package_probe:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-package_test-package_probe.idl
	gprbuild $(GPRBUILD_CARGS)
