ROOT=../../..
include $(ROOT)/mk/common.mk

all: packages
	cp ./build/$(ARCH)/bin/packages ../../../build/$(ARCH)/drivers/packages

# packages serves the packages installed for everyone (ADR 0077, section
# 2; #2192, #2193). It is built with the userland run-time system, and is
# a command, Rose.Core.Packages, which init launches with exec, the
# command registry's lookup, system/packages and the library, and a
# replaceable server: the spec of the command, its main and its metadata
# are generated here.
#
# The keys that it trusts, and the target it was built for, are built
# into it (Packages_Build, which make-trusted-keys writes): PACKAGE_KEYS,
# the public keys (ADR 0077, section 7; #2242). Every build trusts the
# release keys in keys/, the current one and the next. A build that
# isn't a release (RELEASE=yes) also trusts its own test key, which the
# top-level Makefile makes first; a release trusts the keys in keys/
# alone. A nightly build (NIGHTLY=yes) trusts the nightly key as well,
# NIGHTLY_KEY, whose packages its florist installs from rose-nightly
# (ADR 0077, section 7; #2087); a path that isn't absolute is from the
# top of the tree, as the top-level Makefile takes it.

RELEASE_KEYS = $(sort $(wildcard $(ROOT)/keys/*.public))
NIGHTLY_PUBLIC = $(if $(filter /%,$(NIGHTLY_KEY)),$(NIGHTLY_KEY),\
    $(ROOT)/$(NIGHTLY_KEY))
ifeq ($(RELEASE),yes)
PACKAGE_KEYS ?= $(RELEASE_KEYS)
else ifeq ($(NIGHTLY),yes)
ifeq ($(strip $(NIGHTLY_KEY)),)
$(error a nightly build's packages server trusts the nightly key: NIGHTLY_KEY names its public file)
endif
PACKAGE_KEYS ?= $(ROOT)/build/package-keys/test.public \
    $(NIGHTLY_PUBLIC) $(RELEASE_KEYS)
else
PACKAGE_KEYS ?= $(ROOT)/build/package-keys/test.public $(RELEASE_KEYS)
endif

packages:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	mkdir -p build/$(ARCH)/generated
	python3 $(ROOT)/scripts/make-trusted-keys --target $(ARCH) \
	    --output build/$(ARCH)/generated/packages_build.ads $(PACKAGE_KEYS)
	$(USER_IDLE) rose-core-packages.idl
	gprbuild $(GPRBUILD_CARGS)
