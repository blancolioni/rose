ROOT=.
PARALLEL=yes
include $(ROOT)/mk/common.mk

# Everything a build makes is below its architecture (#2205), so a tree
# holds the i686 and the x86_64 builds at once: the install in
# INSTALL_DIR, and the ISO and its parts in IMAGES.
INSTALL_DIR=build/$(ARCH)/install
IMAGES=images/$(ARCH)

TARGET=$(ARCH)-unknown-rose
ROSE=./build/$(TARGET)
BUILDDIR=./build/$(ARCH)/kernel/obj
MODULEDIR=./build/$(ARCH)/modules
DRIVERDIR=./build/$(ARCH)/drivers
RELOC=$(BUILDDIR)/rose.reloc.o
PROJECT=projects/kernel_$(ARCH).gpr
PROJDRIVERS=projects/drivers_$(ARCH).gpr

DRIVERS=command ps2 input exec file records zip zip_view directory null_stream kinds vga-console clock random caps screen surface-console process_probe memory_surface trellis window-terminal virtio_net e1000 net dns ntp http zones packages observe usb usb-hid serial-input usb-storage media block_probe usb-uhci mmio_probe
# The files that the installer copies to //library (ADR 0050), each by
# its path from the top of the tree, which is its path in the library.
LIBRARY=stories/zork1.z3 display/README \
    display/settings/background/colour \
    display/settings/background/placement \
    display/settings/layouts \
    display/settings/scripts/keys \
    display/settings/scripts/library/layouts \
    display/settings/scripts/layouts/full \
    display/settings/scripts/layouts/grid \
    display/settings/scripts/layouts/tall \
    display/settings/scripts/layouts/wide \
    display/settings/toolbar/edge \
    display/settings/toolbar/height \
    display/settings/sign-in/width \
    display/settings/sign-in/height
# The library's files that the build makes, each at its library path below
# build/library-generated: the display's default image is GRUB's splash,
# converted to QOI (ADR 0051, sections 3 and 4).
# The files of the package Rose.Core.Tests (#2336) are made below
# build/library-generated/rose/core/tests, at their paths in its
# library, and go in its archive, not in the library: TESTS_GENERATED
# below. The state test's files are the package's own (ADR 0060),
# copied from src/packages/rose-core-tests/library.
STATE_TEST_LIBRARY=Notes.txt modules/Greeting.txt modules/deep/Inner.txt
# The files of petal lines that test-boot runs with petal's run (#1642),
# and the Haskell program it runs with leander, in
# rose/core/tests/boot-checks, copied from scripts/boot-checks.
# The site that test-boot serves with serve (#1441), in
# rose/core/tests/serve, copied from serve's tests/site.
SERVE_TEST_SITE=index.html served.txt docs/notes.txt
BOOT_CHECKS=all network self-tests records pipelines observe \
    display-settings system files paths languages jobs nightly Smoke.hs \
    utf8
# Raven's Scheme libraries are in the directory of the package
# Language.Raven, language/raven, which the library role
# Language.Raven_Library binds (ADR 0062, #1524), copied from the raven
# submodule's share/raven/libraries.
RAVEN_LIBRARY=scheme/base.scm scheme/cxr.scm scheme/inexact.scm \
    scheme/lazy.scm scheme/write.scm raven/base.scm raven/base-impl.scm
# Raven's own Scheme test suite, from the raven submodule's raven_tests,
# is a test file of the package Rose.Core.Tests, which the boot test
# pipes into the scheme command (#1037).
RAVEN_TEST_SUITE=src/library/raven/raven/raven_tests/share/raven_tests/test-suite.scm
# Leander's standard library is in the directory of the leander command's
# package, Language.Leander (#1483, ADR 0060), copied from the Leander
# submodule's share/leander/modules.
LEANDER_MODULES_DIR=src/library/leander/leander/share/leander/modules
LEANDER_MODULES=$(patsubst $(LEANDER_MODULES_DIR)/%,%,\
    $(wildcard $(LEANDER_MODULES_DIR)/*.hs $(LEANDER_MODULES_DIR)/*/*.hs))
# Each module has its image beside it (#1560), which leander_precompile
# writes on the build machine, so that the leander command needn't compile
# the Prelude on its first run.
LEANDER_IMAGES=$(LEANDER_MODULES:.hs=.skix)
LEANDER_IMAGE_DIR=build/leander-images
LEANDER_PRECOMPILE=build/host/leander/leander_precompile
LEANDER_BINDING=build/host/leander/leander_binding
# Trellis's boundary with its scripts (ADR 0065): the modules
# Trellis.Host and Trellis, installed in Leander's library beside its
# own, with their images, and the Ada binding of Trellis.Host, which
# leander_binding writes in TRELLIS_HOST_BINDING_DIR. Trellis.Host is
# first, since Trellis imports it.
TRELLIS_MODULES_DIR=src/drivers/trellis/haskell
TRELLIS_MODULES=Trellis/Host.hs Trellis.hs
TRELLIS_IMAGES=$(TRELLIS_MODULES:.hs=.skix)
TRELLIS_HOST_BINDING_DIR=build/trellis-host
LIBRARY_GENERATED=display/settings/background/image \
    $(addprefix language/raven/,$(RAVEN_LIBRARY)) \
    $(addprefix language/leander/modules/,$(LEANDER_MODULES)) \
    $(addprefix language/leander/modules/,$(LEANDER_IMAGES)) \
    $(addprefix language/leander/modules/,$(TRELLIS_MODULES)) \
    $(addprefix language/leander/modules/,$(TRELLIS_IMAGES)) \
    ui/html/default.css \
    rose/core/demos/notes.html \
    rose/core/demos/notes.css \
    rose/core/login.html \
    rose/core/login.css \
    rose/core/ntp-servers \
    rose/core/roots.pem \
    time/zones
GENERATED_LIBRARY_DIR=build/library-generated
# The files of the package Rose.Core.Tests (#2336), which a test install
# has in //library/rose/core/tests/1: those that the build makes, below
# GENERATED_LIBRARY_DIR/rose/core/tests, and the samples, from the
# tree. tests-package puts them in the package's archive, at the same
# paths in its library.
TESTS_GENERATED=$(STATE_TEST_LIBRARY) \
    $(addprefix boot-checks/,$(BOOT_CHECKS)) \
    sample.zip contract.zip tls-fixture-ca.pem \
    $(PACKAGE_TESTS) \
    $(addprefix serve/,$(SERVE_TEST_SITE)) \
    raven/test-suite.scm leander/RunTests.hs
TESTS_SAMPLES=samples/files.list $(wildcard samples/hac/*.ad[sb])
# The tz database (ADR 0079, section 2; #2155): the source release that
# the build fetches from IANA, checked against its SHA-512, which was
# taken from the release whose PGP signature by the tz maintainer
# checked. To move to a new release, change both. TZDATA_TARBALL can
# name a copy of the release that is already on the build machine.
TZDATA_VERSION=2026f
TZDATA_SHA512=26189803c8b3e903dcc467404e2feefb7d190cb1870249a23577ce31e9dcbf187e4704e0b45c8d1366d1c501bb5b53a2e80f8e2828b2163be15e532f6acab52d
TZDATA_TARBALL=build/tzdata/tzdata$(TZDATA_VERSION).tar.gz
# Leander's package (ADR 0077, section 1; #2071): the leander command and
# Leander's own modules with their images, which are stored rather than
# deflated, since they are read often. Trellis's modules are trellis's
# (#2081). The build makes it beside the install, which still installs
# Leander from the install list until #2079. Builds that aren't releases
# sign it with a test key, which the build makes the first time.
LEANDER_VERSION := $(shell sed -n 's/^version = "\(.*\)"$$/\1/p' \
    src/library/leander/leander/alire.toml)
LEANDER_PACKAGE=build/packages/$(ARCH)/language-leander-$(LEANDER_VERSION).zip
PACKAGE_TEST_KEY=build/package-keys/test
# The packages that init's packages test installs, the first, and refuses,
# the others (#2193), the two that test-boot gives florist (#2082), the
# test package's second major, which florist installs beside the first
# (#2084), its next version and a package that needs it, for updates
# (#2086), the source fixture's withdrawn version, which florist update
# replaces (#2086), three whose names meet the test package's (#2341),
# and the key that the packages server doesn't trust, which signs one of
# them.
PACKAGE_TESTS=rose-core-package-test-1.0.0.zip package-test-changed.zip \
    package-test-other-key.zip package-test-other-target.zip \
    rose-core-package-needs-test-1.0.0.zip \
    rose-core-package-missing-test-1.0.0.zip \
    rose-core-package-test-1.1.0.zip \
    rose-core-package-needs-later-test-1.0.0.zip \
    rose-core-package-test-2.0.0.zip \
    rose-core-package-source-test-2.1.0.zip \
    package-test-case.zip package-test-dotted.zip package-test-short.zip \
    package-huge-entry.zip package-damaged.zip \
    index-1 index-1.signature index-2 index-2.signature \
    index-2-other index-2-other.signature \
    index-elsewhere index-elsewhere.signature \
    index-other-target index-other-target.signature
PACKAGE_OTHER_KEY=build/package-keys/other
# $(call idl_version,FILE) is the Version that the package in the IDL
# file FILE gives. A package's archive has its package's version, so that
# petal, which reads a command's package and version from its metadata,
# finds its major.
idl_version = $(shell sed -n 's/.*Version *=> *"\(.*\)".*/\1/p' $(1))
# $(call idl_summary,FILE) and $(call idl_keywords,FILE) are the Summary
# and the Keywords, as words, of the package in the IDL file FILE, and
# $(call package_description,FILE) gives them to make-package, which
# refuses a package without both (ADR 0077, section 1; #2420).
idl_summary = $(shell sed -n 's/.*Summary *=> *"\(.*\)".*/\1/p' $(1))
idl_keywords = $(subst $(comma), ,$(shell \
    sed -n 's/.*Keywords *=> *"\(.*\)".*/\1/p' $(1)))
comma := ,
package_description = --summary "$(call idl_summary,$(1))" \
    $(foreach k,$(call idl_keywords,$(1)),--keyword $(k))
# A nightly build's packages, make NIGHTLY=yes, have nightly versions:
# their IDL's version with -dev.YYYYMMDD, the build's date (ADR 0077,
# section 9; #2087), which rose-nightly publishes. NIGHTLY_DATE is
# today's date in UTC, unless it is given. $(call package_version,FILE)
# is the version of the package in the IDL file FILE: its Version, with
# the nightly suffix in a nightly build, and empty if it has none.
NIGHTLY_DATE ?= $(shell date -u +%Y%m%d)
NIGHTLY_SUFFIX := $(if $(filter yes,$(NIGHTLY)),-dev.$(NIGHTLY_DATE))
package_version = $(addsuffix $(NIGHTLY_SUFFIX),$(call idl_version,$(1)))
# A package that keeps its sources in a directory of its own (#2239),
# src/packages/NAME, has its package's IDL there, NAME.idl, rather than in
# interfaces/, so that the userland library never has it, and each of its
# commands in a directory of that one, src/packages/NAME/COMMAND, whose
# Makefile generates the package's spec with the command's. These are
# PACKAGE_COMMANDS, which reach a system only in their package's archive,
# and so are neither UTILITIES nor in the install list. (The test
# package's command, in src/packages/package_test, is package-probe's.)
# Each package's archive has the version that its IDL gives.
PACKAGE_COMMAND_DIRS := $(sort $(patsubst %/Makefile,%,\
    $(wildcard src/packages/*/*/Makefile)))
PACKAGE_COMMANDS := $(notdir $(PACKAGE_COMMAND_DIRS))
package_command_dir = $(filter %/$(1),$(PACKAGE_COMMAND_DIRS))
# delve's package, Game.Delve (ADR 0077, section 8; #2239): the first
# that the install media installs, since aragain's left the core for its
# own repository (#2243), and the first with two commands, delve and
# delve_map.
DELVE_DIR=src/packages/game-delve
DELVE_VERSION := $(call package_version,$(DELVE_DIR)/game-delve.idl)
DELVE_PACKAGE=build/packages/$(ARCH)/game-delve-$(DELVE_VERSION).zip
# kilo's package, Editor.Kilo (ADR 0077, section 8; #2247): the second
# that the install media installs, with the command kilo alone.
KILO_DIR=src/packages/editor-kilo
KILO_VERSION := $(call package_version,$(KILO_DIR)/editor-kilo.idl)
KILO_PACKAGE=build/packages/$(ARCH)/editor-kilo-$(KILO_VERSION).zip
# The test install's package, Rose.Core.Tests (#2336): its files, with
# the command state_test. The install media carries it, and the install
# list installs it test_only. It isn't one of MEDIA_PACKAGES, which
# the nightly build publishes: it is for the boot test alone.
TESTS_DIR=src/packages/rose-core-tests
TESTS_VERSION := $(call package_version,$(TESTS_DIR)/rose-core-tests.idl)
TESTS_PACKAGE=build/packages/$(ARCH)/rose-core-tests-$(TESTS_VERSION).zip
# Where a command of a package is put, stripped, for its archive: never
# in build/ARCH/install, so that it reaches a system only in its package.
PACKAGED_DIR=build/$(ARCH)/packaged
# A directory of a target's published packages: make-package checks
# each package against the previous release in its major there, and
# refuses one that breaks the major's promise (ADR 0077, section 9;
# #2072). Empty, the default, checks nothing.
PREVIOUS_PACKAGES ?=
PREVIOUS_RELEASE=$(if $(PREVIOUS_PACKAGES),--previous-from $(PREVIOUS_PACKAGES))
# The packages that the install media carries (ADR 0077, section 8;
# #2079), each NAME=ARCHIVE: install-packages copies ARCHIVE to
# build/ARCH/install/packages/NAME.zip, which the install list's line
# "NAME package install" installs. MEDIA_PACKAGE_TARGETS are the targets
# that make the archives.
MEDIA_PACKAGES=game-delve=$(DELVE_PACKAGE) \
    editor-kilo=$(KILO_PACKAGE)
MEDIA_PACKAGE_TARGETS=delve-package kilo-package
MEDIA_PACKAGE_NAMES=$(foreach p,$(MEDIA_PACKAGES),$(firstword $(subst =, ,$(p))))
# What install-packages puts on the media: MEDIA_PACKAGES, and the test
# install's package (#2336).
INSTALL_PACKAGES=$(MEDIA_PACKAGES) rose-core-tests=$(TESTS_PACKAGE)
INSTALL_PACKAGE_TARGETS=$(MEDIA_PACKAGE_TARGETS) tests-package
INSTALL_PACKAGE_NAMES=$(MEDIA_PACKAGE_NAMES) rose-core-tests
# A release build (ADR 0077, section 7; #2242): make RELEASE=yes. Its
# packages server trusts only the release keys in keys/, so every package
# that its ISO installs has to be signed by the release key, which never
# comes to a build machine. RELEASE_SIGNED_ARCHIVES are those packages: the
# install media's, with the test install's. The test packages that the
# self tests install are archives in the test install's package (#2336):
# sign-packages signs again each of them that the build's test key
# signed, and then the package that holds them. (package-test-other-key
# stays signed by a key nobody trusts, and package-test-changed, which
# doesn't match its manifest, can't be signed again: both are still
# refused.)
# packages-for-signing collects them in FOR_SIGNING; the maintainer signs
# them with scripts/sign-packages into RELEASE_PACKAGES; and the release
# build checks them and puts them on the ISO in place of its own.
RELEASE ?= no
RELEASE_KEYS=$(sort $(wildcard keys/*.public))
# The system's package sources, which florist reads (ADR 0077, section
# 7; #2389): make-sources writes them in the library directory of
# florist's package, rose/core/florist/settings/sources, and the paths
# that it wrote in FLORIST_SOURCES_FILES, which go on the install list
# that the build installs, GENERATED_INSTALL_LIST. A release lists
# rose, with the release keys. A nightly build, make NIGHTLY=yes
# NIGHTLY_KEY=PATH, lists rose-nightly, with the nightly key in the
# public key file PATH (#2087), and then rose. Other builds list the
# boot tests' source fixture alone, with the test key, whose indexes
# init's packages test checks (#2390).
NIGHTLY ?= no
NIGHTLY_KEY ?=
FLORIST_SOURCES_FILES=build/florist-sources.files
# Each line of FLORIST_SOURCES_FILES is a library path, and then
# " test_only" for a test source's: cut takes the path.
GENERATED_INSTALL_LIST=build/$(ARCH)/install.list
ifeq ($(RELEASE),yes)
FLORIST_SOURCES=--release $(RELEASE_KEYS)
else ifeq ($(NIGHTLY),yes)
FLORIST_SOURCES=--nightly $(NIGHTLY_KEY) \
    $(if $(RELEASE_KEYS),--release $(RELEASE_KEYS))
else
FLORIST_SOURCES=--test $(PACKAGE_TEST_KEY).public
FLORIST_SOURCES_KEY=$(PACKAGE_TEST_KEY).key
endif
FOR_SIGNING=build/packages-for-signing/$(ARCH)
RELEASE_PACKAGES=build/release-packages/$(ARCH)
RELEASE_SIGNED_ARCHIVES=$(foreach p,$(INSTALL_PACKAGES),$(lastword $(subst =, ,$(p))))
RELEASE_TAKE=python3 ./scripts/release-packages take \
    --signed $(RELEASE_PACKAGES) $(addprefix --key ,$(RELEASE_KEYS))
# The command of the test package, which is built for it alone, and never
# installed with the base system (#2078).
PACKAGE_PROBE=build/$(ARCH)/package-probe/package_probe
# The command of the test package's second major, built for it alone
# (#2084).
PACKAGE_PROBE_2=build/$(ARCH)/package-probe/package_probe_2
# Every directory in src/utilities with a Makefile is a utility (#1295).
# check-install-list makes sure install.list names each one.
UTILITIES := $(sort $(patsubst src/utilities/%/Makefile,%,\
    $(wildcard src/utilities/*/Makefile)))
# The boot modules are the ones boot.yaml lists (#374), which is also where
# the GRUB menus' module2 lines come from.
BOOT_MODULES := $(shell python3 scripts/make-init --list-modules src/servers/init/boot.yaml)
ifeq ($(BOOT_MODULES),)
$(error no boot modules: scripts/make-init --list-modules printed nothing)
endif

# The default target builds a bootable ISO.  The hard disk image (hdd), the
# book (doc) and publishing (publish-iso) are separate; all does the lot.
# It checks the tools first: a stale idle builds a system that fails at
# random (#1172).

rose: check-env check-release config interfaces $(ROSE) check-targets check-endpoint-ids check-machine-code check-arch-dirs check-sdk-boundary install-list programs copy-test-images library leander-package install-packages stripped bootdisk iso finished

programs: $(BOOT_MODULES) $(DRIVERS) $(UTILITIES) leander-library \
    raven-library ui-library dcf-library zip-library trees-library \
    fat-library

# The kernel and the boot modules, and nothing that runs on the userland
# run-time system: the x86_64 build in CI makes these (#1968).
boot-modules: $(BOOT_MODULES)

all:
	$(MAKE) idl
	$(MAKE) rts
	$(MAKE) rose
	$(MAKE) hdd
	$(MAKE) doc

# None of these targets is a file.  Three of them (rts, interfaces and doc)
# are also directory names, so without this make thinks they are up to date
# and skips their recipes.

.PHONY: \
    all \
    rose \
    programs \
    package-probe \
    package-probe-2 \
    copy-test-images \
    library \
    check-env \
    check-targets \
    check-endpoint-ids \
    check-machine-code \
    check-arch-dirs \
    check-sdk-boundary \
    sdk \
    test-sdk \
    check-release \
    florist-sources \
    packages-for-signing \
    nightly-packages \
    publish-packages \
    check-install-list \
    install-list \
    install-packages \
    delve-package \
    kilo-package \
    tests-package \
    user-library \
    leander-library \
    leander-package \
    raven-library \
    ui-library \
    dcf-library \
    zip-library \
    trees-library \
    fat-library \
    hac-library \
    host-commands \
    host-hac \
    host-leander \
    host-raven \
    host-dcf \
    host-zip \
    host-fat \
    host-packages \
    test-host \
    test \
    test-screen \
    test-lists \
    test-restore \
    restore-fixture \
    test-drawing \
    test-text-console \
    test-ui \
    test-launch-manifests \
    test-command-help \
    test-configuration \
    test-package-sources \
    test-package-fetch \
    test-qoi \
    test-time-zones \
    test-crypto \
    test-tls \
    test-tls-live \
    test-x509 \
    test-random \
    test-random-boot \
    test-ntp-boot \
    test-store \
    test-ps2 \
    test-net \
    test-clock \
    test-dns \
    test-ntp \
    test-http \
    test-scheme-forms \
    test-line-editor \
    test-usb \
    test-usb-matching \
    test-heap-blocks \
    test-elf \
    test-surfaces \
    trellis-host-binding \
    prove \
    rts \
    interfaces \
    idl \
    config \
    kernel \
    boot \
    exports \
    stripped \
    bootdisk \
    hdd \
    iso \
    finished \
    doc \
    clean \
    publish-iso \
    version \
    boot-modules \
    $(BOOT_MODULES) \
    $(DRIVERS) \
    $(UTILITIES) \
    $(PACKAGE_COMMANDS)

# Check the tools before building anything; clean-build.sh does this first.
check-env:
	sh ./scripts/check-env

# Check that every program built with the userland run-time system uses the
# user IDL target (#490), before building them.
check-targets:
	sh ./scripts/check-targets

# Check that no endpoint id has changed (#736): a changed id breaks the
# restore of a checkpoint taken before it. scripts/check-endpoint-ids
# --update writes the list after a deliberate change. Within a release
# series, every id of the series' first tag must still be there (#827).
# It checks interfaces/record-fields.txt the same way: within a series a
# record only gains fields, each with a default (ADR 0048, #1209).
check-endpoint-ids:
	sh ./scripts/check-endpoint-ids

# Check that inline assembly is only in the architectures' directories
# (#1767, ADR 0069), apart from the uses that scripts/check-machine-code
# lists as the same on every architecture.
check-machine-code:
	sh ./scripts/check-machine-code

# Check that every project built for Rose builds below its architecture,
# as build/$(ARCH)/obj and build/$(ARCH)/bin beside its sources (#2205), so
# that a tree holds both architectures' builds.
check-arch-dirs:
	sh ./scripts/check-arch-dirs

# Check that the applications in projects/applications.txt keep to the SDK
# (ADR 0076, #2240): each withs only projects/sdk.gpr, takes its sources
# from its own directory, and withs only its own units and the public ones
# in projects/sdk-units.txt. It reads only sources, so it needs no build.
check-sdk-boundary:
	python3 ./scripts/check-sdk-boundary

# The rose-sdk archive for ARCH (ADR 0076, #2241), from the built tree:
# build/sdk/rose-sdk-VERSION-ARCH.tar.xz, which a program outside the
# tree is built against. A release makes it for each architecture and
# attaches both to its GitHub release. test-sdk builds delve outside the
# tree against it, and checks that it is identical to the tree's build.
sdk:
	IDLE=$(IDLE) sh ./scripts/make-sdk

test-sdk:
	IDLE=$(IDLE) sh ./scripts/test-sdk

# The install list (#1100): the programs an install puts on a system, in
# order, which restore-install reads from /rose/install/list. It is checked
# against DRIVERS and UTILITIES, then copied to build/ARCH/install, which
# scripts/rose-iso-install puts on the ISO. The copy is only made again
# when one of these changes, so a line added to build/ARCH/install/list by
# hand, for a program from outside Rose, stays until then.
INSTALL_LIST=src/servers/restore/install.list
INSTALL_FLAGS=src/servers/restore/src/restore-installer.ads

check-install-list: florist-sources
	python3 ./scripts/make-sources list $(INSTALL_LIST) \
	    $(FLORIST_SOURCES_FILES) $(GENERATED_INSTALL_LIST)
	python3 ./scripts/check-install-list $(GENERATED_INSTALL_LIST) \
	    $(INSTALL_FLAGS) "$(DRIVERS)" "$(UTILITIES)" \
	    "$(LIBRARY) $(LIBRARY_GENERATED) $$(cut -d' ' -f1 $(FLORIST_SOURCES_FILES))" \
	    "$(INSTALL_PACKAGE_NAMES)"

install-list: $(INSTALL_DIR)/list

# The list is made each time, since the package sources that it names
# depend on how the build is made (RELEASE, NIGHTLY), not only on files.
$(INSTALL_DIR)/list: florist-sources $(INSTALL_LIST) $(INSTALL_FLAGS) \
    scripts/check-install-list scripts/make-sources Makefile
	$(MAKE) check-install-list
	mkdir -p $(INSTALL_DIR)
	cp $(GENERATED_INSTALL_LIST) $@

florist-sources: $(FLORIST_SOURCES_KEY)
	python3 ./scripts/make-sources settings \
	    --output $(GENERATED_LIBRARY_DIR) --files $(FLORIST_SOURCES_FILES) \
	    $(FLORIST_SOURCES)

# Boot the ISO under QEMU, run the self tests, and check the checkpoint log.
# This doesn't build anything, so run "make" first.  It takes about ten
# minutes.
test:
	sh ./scripts/test-boot

# The restore test (#737): this build has to restore the checkpoint of a
# disk installed by the release where its series froze, X.Y.0-rc1 (0.4.1
# for 0.4, scripts/frozen-release), whose fixture is on the GitHub release.
# Until that release is out there is no fixture, and it passes with a
# message.  CI runs it.
test-restore:
	sh ./scripts/test-restore-fixture

# Three boots from one install, each restoring the checkpoint of the boot
# before, with hold_pages' 96 MiB checked each time (#975).  It needs
# images/ARCH/rose.iso, so run "make" first.  It takes about fifteen minutes,
# and isn't part of CI.
test-restores:
	sh ./scripts/test-restores

# The update test (#830): this build's install media has to update the
# same fixture, keeping its checkpoint and replacing its replaceable
# servers, and then hd0 has to boot the new set and Previous.  It needs
# images/ARCH/rose.iso, so run "make" first, and passes with a message while
# there is no fixture.  It takes about fifteen minutes.  CI runs it.
test-update:
	sh ./scripts/test-update-fixture

# The fixture for test-restore: install images/ARCH/rose.iso, edit a file, and
# keep the disk, compressed, in images/fixtures.  At a release, upload it
# to the release (scripts/make-restore-fixture).
restore-fixture:
	sh ./scripts/make-restore-fixture

# The same with a framebuffer: the console on the screen's surface, and
# the screen driver's keys and redraw after a restore (#582, #653).  It
# isn't part of "make test", or of CI.
test-screen:
	sh ./scripts/test-screen

# The tests of the drawing library and its text (#579, #580), built and
# run on the host, in a few seconds.  CI runs them.
test-drawing:
	cd src/library/drawing/tests && gprbuild -q -P drawing_tests.gpr \
	    && ./build/test_drawing

# The tests of the consoles' UTF-8 decoder and code page 437 table
# (#742), built and run on the host.  CI runs them.
test-text-console:
	cd src/drivers/text-console/tests \
	    && gprbuild -q -P text_console_tests.gpr \
	    && ./build/test_text_console

# The tests of Rose.UI, user interfaces in HTML and CSS (ADR 0066,
# #1668), built and run on the host.  Rose.UI's text fields edit with
# Rose.Line_Editors.Lines (#1675), whose parent needs the user target's
# interface packages, which idle generates first, as for
# test-line-editor.  CI runs them.

UI_TESTS=src/library/ui/tests

test-ui:
	rm -rf $(UI_TESTS)/build/generated
	mkdir -p $(UI_TESTS)/build/generated
	$(IDLE) --target user -I interfaces \
	    -o $(UI_TESTS)/build/generated interfaces/*.idl
	cd $(UI_TESTS) && gprbuild -q -p -P ui_tests.gpr \
	    && ./build/test_ui

# The tests of the names of a launch call (ADR 0052, #1324), built and
# run on the host, in a few seconds.  CI runs them.
test-launch-manifests:
	cd src/library/rose/tests 	    && gprbuild -q -P launch_manifests_tests.gpr 	    && ./build/test_launch_manifests

# The tests of the text of a command's --help (#1529), built and run on
# the host, in a few seconds.  CI runs them.
test-command-help:
	cd src/library/rose/tests && gprbuild -q -P command_help_tests.gpr \
	    && ./build/test_command_help

# The tests of the paths and value spellings of a configuration
# (ADR 0042, #732), built and run on the host, in a few seconds.  CI
# runs them.
test-configuration:
	cd src/library/rose/tests \
	    && gprbuild -q -P configuration_text_tests.gpr \
	    && ./build/test_configuration_text

# The tests of the leaves of a package source's entry, which florist
# reads (ADR 0077, section 7; #2389), built and run on the host, in a few
# seconds.  CI runs them.
test-package-sources:
	cd src/library/rose/tests \
	    && gprbuild -q -P package_sources_tests.gpr \
	    && ./build/test_package_sources

# The tests of what florist install is asked for, and of the checks of a
# source's index against the last one read and its longest age (ADR
# 0077, section 7; #2390), built and run on the host, in a few seconds.
# CI runs them.
test-package-fetch:
	cd src/library/rose/tests \
	    && gprbuild -q -P package_fetch_tests.gpr \
	    && ./build/test_package_fetch

# The tests of the QOI decoder (ADR 0051, #705), built and run on the
# host, in a few seconds: small images written by hand, and GRUB's splash,
# converted by scripts/png-to-qoi.py, decoded and compared pixel by pixel.
# CI runs them.
QOI_TESTS=src/library/rose/tests/build
test-qoi:
	cd src/library/rose/tests && gprbuild -q -P qoi_tests.gpr
	python3 scripts/png-to-qoi.py --pixels $(QOI_TESTS)/rose-splash.pixels \
	    boot/iso/images/rose-splash.png $(QOI_TESTS)/rose-splash.qoi
	$(QOI_TESTS)/test_qoi $(QOI_TESTS)/rose-splash.qoi \
	    $(QOI_TESTS)/rose-splash.pixels

# The tests of Rose.Time_Zones, the reader of the tz database's zone files
# (ADR 0079, section 4; #2156), built and run on the host, on the zones of
# the build's //library/time/zones.  CI runs them.
TIME_ZONES_TESTS=src/library/rose/tests
test-time-zones: $(GENERATED_LIBRARY_DIR)/time/zones
	rm -rf build/time-zones-test
	python3 -c 'import sys, zipfile; zipfile.ZipFile(sys.argv[1]).extractall(sys.argv[2])' \
	    $(GENERATED_LIBRARY_DIR)/time/zones build/time-zones-test
	cd $(TIME_ZONES_TESTS) && gprbuild -q -P time_zones_tests.gpr
	$(TIME_ZONES_TESTS)/build/test_time_zones build/time-zones-test

# The tests of the store's block map and free map (ADR 0038, #504), built
# and run on the host, in a few seconds.  CI runs them.
# Commands built for the host's own Ada run-time, to test them without
# booting Rose (#1101): each with "make host" in its directory (mk/host.mk),
# and idle --target host. They need idle, and nothing else that Rose
# builds. test-host runs them (scripts/test-host).
# A command is built for the host when its Makefile includes mk/host.mk
# (#1295), and a package's command in src/packages too (#2239).
HOST_MAKEFILES = $(shell grep -l '^include .*/mk/host\.mk' $(1)/*/Makefile)
HOST_PACKAGE_COMMAND_DIRS := $(sort $(patsubst %/Makefile,%,\
    $(call HOST_MAKEFILES,src/packages/*)))
HOST_COMMANDS := $(sort $(patsubst src/utilities/%/Makefile,%,\
    $(call HOST_MAKEFILES,src/utilities)))
HOST_TEST_COMMANDS := $(sort $(patsubst src/tests/%/Makefile,%,\
    $(call HOST_MAKEFILES,src/tests)))

host-commands:
	for command in $(HOST_COMMANDS); do \
	    $(MAKE) -C src/utilities/$$command host || exit 1; \
	done
	for command in $(HOST_TEST_COMMANDS); do \
	    $(MAKE) -C src/tests/$$command host || exit 1; \
	done
	for dir in $(HOST_PACKAGE_COMMAND_DIRS); do \
	    $(MAKE) -C $$dir host || exit 1; \
	done

# HAC, the HAC Ada Compiler (#1332), built for the host from the git
# submodule src/utilities/hac/hac with src/utilities/hac/hac.gpr, which
# chooses the same sources as projects/hac_library.gpr does for Rose. test-host
# runs HAC's own tests with it (scripts/test-hac). An existing checkout
# gets the submodule with "git submodule update --init".
host-hac:
	@test -f src/utilities/hac/hac/src/hat.ads || { \
	    echo "host-hac: no HAC sources in src/utilities/hac/hac:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -q -p -P src/utilities/hac/hac.gpr

# Raven's own tests (#1510), built for the host from the git submodule
# src/library/raven/raven with src/library/raven/raven_tests.gpr, which
# takes the same sources as src/library/raven/raven.gpr does for Rose.
# test-host runs them (scripts/test-raven).
# leander_precompile (#1560), which compiles Leander's modules to images
# for the library, built for the build machine from the git submodules
# src/library/leander/leander and skit with
# src/library/leander/leander_host.gpr. gprbuild makes it again only if a
# source has changed, and leaves it as it was otherwise, so the images are
# made again only if it or a module is newer than they are.
host-leander: $(LEANDER_PRECOMPILE)

$(LEANDER_PRECOMPILE): FORCE
	@test -f src/library/leander/leander/src/leander.ads \
	    -a -f src/library/leander/skit/src/skit.ads || { \
	    echo "host-leander: no Leander or Skit sources in" \
	        "src/library/leander: run git submodule update --init"; exit 1; }
	gprbuild -q -p -j0 -P src/library/leander/leander_host.gpr

host-raven:
	@test -f src/library/raven/raven/src/raven.ads || { \
	    echo "host-raven: no Raven sources in src/library/raven/raven:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -q -p -j0 -P src/library/raven/raven_tests.gpr

# DCF-Ada's tests (#1932), built for the host from the git submodule
# src/library/dcf/dcf-ada with src/library/dcf/dcf_tests.gpr, which takes
# the same sources as src/library/dcf/dcf.gpr does for Rose. test-host
# runs them (scripts/test-dcf).
host-dcf:
	@test -f src/library/dcf/dcf-ada/dcf/src/dcf.ads || { \
	    echo "host-dcf: no DCF-Ada sources in src/library/dcf/dcf-ada:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -q -p -j0 -P src/library/dcf/dcf_tests.gpr

# Zip_Trees's tests (#1932): src/library/zip/zip_tests.gpr builds
# zip_tree for the host from the same sources as src/library/zip/zip.gpr,
# with DCF-Ada from dcf_tests.gpr. test-host runs them (scripts/test-zip).
host-zip: host-dcf
	gprbuild -q -p -j0 -P src/library/zip/zip_tests.gpr

# Rose.Packages's tests (#2073): src/tests/packages/packages_test.gpr
# builds package_check for the host from the same sources as
# user_library.gpr does for Rose, with Zip_Trees from zip_tests.gpr.
# test-host runs it from scripts/test-packages, against package-format.py.
host-packages: host-zip
	gprbuild -q -p -j0 -P src/tests/packages/packages_test.gpr

# Fat_Trees's tests (#2035): src/library/fat/fat_tests.gpr builds fat_tree
# for the host from the same sources as src/library/fat/fat.gpr, with the
# model of a tree from the trees library. test-host runs them
# (scripts/test-fat), on disk images made with mtools.
host-fat:
	gprbuild -q -p -j0 -P src/library/fat/fat_tests.gpr

test-host: host-commands host-hac host-raven host-dcf host-zip host-fat \
		host-packages
	sh ./scripts/test-host
	python3 ./scripts/test-hac
	sh ./scripts/test-raven
	python3 ./scripts/test-dcf
	python3 ./scripts/test-zip
	python3 ./scripts/test-packages
	python3 ./scripts/test-fat

# The tests of Rose.Crypto (#455, #1855-#1860, #1871): published vectors
# for the hashes, HMAC, HKDF, PBKDF2, AES, ChaCha20 and Poly1305, RFC
# 7748's for X25519, NIST's for AES-GCM, and Wycheproof's for RSA, ECDSA,
# HKDF, the AEADs and X25519, built and run on the host, in a few
# seconds.  CI runs them.
test-crypto:
	cd src/tests/crypto && gprbuild -q -P crypto_test.gpr \
	    && ./obj/crypto_test vectors

# The tests of Rose.TLS (#1863, #1864): RFC 8448's handshake, secret by
# secret, the key schedule of every suite, the framing of records,
# handshake messages and alerts, the protection of records, with RFC
# 8448's protected records, the ClientHello and ServerHello, and the
# client, against RFC 8448 and sessions with openssl s_server, replayed
# as recorded and changed, built and run on the host.  CI runs them.
test-tls:
	cd src/tests/tls && gprbuild -q -P tls_test.gpr \
	    && ./obj/tls_test vectors

# Rose.TLS.Client against real servers (#1864), over the host's network
# and with the root bundle that Rose installs (#1866), asking each for /.
# CI doesn't run it, as it needs the network; a server that won't speak
# TLS 1.3 with X25519 fails with handshake_failure (alert 40) received.
TLS_LIVE_HOSTS ?= www.google.com example.com github.com rose-os.org \
    letsencrypt.org www.kernel.org cloudflare.com
TLS_CA_BUNDLE ?= $(CURDIR)/src/drivers/http/library/roots.pem

test-tls-live:
	cd src/tests/tls && gprbuild -q -P tls_test.gpr \
	    && for host in $(TLS_LIVE_HOSTS); do \
	        ./obj/tls_live $$host 443 $(TLS_CA_BUNDLE) || exit 1; \
	    done

# The tests of Rose.DER and Rose.X509 (#1861, #1862): DER made by hand,
# real and made certificates field by field and signature by signature,
# malformed ones, PEM, every root in the host's own bundle, host names,
# and chains checked against anchors, built and run on the host.  CI runs
# them.
test-x509:
	cd src/tests/x509 && gprbuild -q -P x509_test.gpr \
	    && ./obj/x509_test vectors

# The tests of the random driver's pool and generator (#1873, ADR 0016),
# with fixed input, built and run on the host. CI runs them.
test-random:
	cd src/drivers/random/tests && gprbuild -q -P random_tests.gpr \
	    && ./build/test_random

# The restore test of the random driver on a processor with RDRAND and
# RDSEED (#1877): an install and a restore, with hold_random's checks and
# the times to the first seed. The processor is QEMU's default for ARCH,
# qemu32 or qemu64, with only those two added (ADR 0016, section 9).
# test-boot runs the same checks on the default, which has neither. It
# takes about five minutes, and the nightly build runs it for i686.
test-random-boot:
	ROSE_TEST_CPU=$(if $(filter i686,$(ARCH)),qemu32,qemu64),+rdrand,+rdseed \
	    sh ./scripts/test-random-boot

# The NTP client against two servers on the host (#1885), which the guest
# reaches through QEMU's user-mode network (scripts/ntp-fixture.py).
test-ntp-boot:
	sh ./scripts/test-ntp-boot

test-store:
	cd src/servers/store/tests && gprbuild -q -P page_maps_tests.gpr \
	    && ./build/test_page_maps

# The tests of the PS/2 mouse's packet decoder (#588), and of the
# keyboard's scan codes and the keyboard layout (#1777), built and run on
# the host, in a few seconds.  CI runs them.
test-ps2:
	cd src/drivers/ps2/tests && gprbuild -q -P mouse_packets_tests.gpr \
	    && ./build/test_mouse_packets \
	    && gprbuild -q -P scan_codes_tests.gpr && ./build/test_scan_codes

# The tests of the network server's protocol code: Ethernet, ARP and IPv4
# (#296), built and run on the host, in a few seconds.  CI runs them.
test-net:
	cd src/drivers/net/tests && gprbuild -q -P net_tests.gpr \
	    && ./build/test_net

# The tests of the resolver's protocol code: DNS messages, and the
# queries and cache of a resolver (#300), built and run on the host, in
# a few seconds.  CI runs them.
# The clock's calendar arithmetic and the rules of its corrections from
# the network (ADR 0072, section 4), on the host.

test-clock:
	$(MAKE) -C src/drivers/clock test

test-dns:
	cd src/drivers/dns/tests && gprbuild -q -P dns_tests.gpr \
	    && ./build/test_dns

# The tests of the NTP client's protocol code: its requests and the
# replies to them, and the choice among servers' answers (#1881, ADR
# 0072), built and run on the host, in a few seconds.  CI runs them.
test-ntp:
	cd src/drivers/ntp/tests && gprbuild -q -P ntp_tests.gpr \
	    && ./build/test_ntp

# The tests of the http scheme's code (#1382): http_reader's request
# and the head of a response, its TLS against the sessions with openssl
# s_server that the TLS tests replay (#1865), and http's URLs, and
# serve's requests and responses (#1441), built and run on the host, in
# a few seconds.  CI runs them.
test-http:
	cd src/utilities/http_reader/tests && gprbuild -q -P http_tests.gpr 	    && ./build/test_http
	cd src/utilities/http_reader/tests && gprbuild -q -P https_tests.gpr \
	    && ./build/test_https ../../../tests/tls/vectors
	cd src/drivers/http/tests && gprbuild -q -P http_url_tests.gpr 	    && ./build/test_urls
	cd src/utilities/serve/tests && gprbuild -q -P serve_tests.gpr \
	    && ./build/test_serve

# The tests of where the scheme command finds the end of each form that
# is typed (#1037), on the host. CI runs them.
test-scheme-forms:
	cd src/utilities/scheme/tests && gprbuild -q -P scheme_tests.gpr \
	    && ./build/test_scheme_forms

# The tests of the terminal front end's editing (#1554, ADR 0063):
# Rose.Line_Editors with a terminal that plays keys and an interpreter
# with a few words, and of the script front end (#1575), on the host, with the user target's interface
# packages, which idle generates first. CI runs them.

LINE_EDITOR_TESTS=src/library/line_editor_tests

test-line-editor:
	rm -rf $(LINE_EDITOR_TESTS)/build/generated
	mkdir -p $(LINE_EDITOR_TESTS)/build/generated
	$(IDLE) --target user -I interfaces \
	    -o $(LINE_EDITOR_TESTS)/build/generated interfaces/*.idl
	cd $(LINE_EDITOR_TESTS) \
	    && gprbuild -q -P line_editor_tests.gpr \
	    && ./build/test_line_editor \
	    && ./build/test_script_runner

# The tests of Rose.USB, the USB controller processes' library (#1778):
# descriptors, and setting up devices on a fake controller's ports, on
# the host. CI runs them.

test-usb:
	cd src/library/usb_tests \
	    && gprbuild -q -P usb_tests.gpr \
	    && ./build/test_usb

# The tests of usb's matching of USB interfaces to the handlers of class
# processes, Rose.USB.Matching (#2012, ADR 0070 section 3), on the host.
# CI runs them.

test-usb-matching:
	cd src/library/usb_tests \
	    && gprbuild -q -P usb_tests.gpr \
	    && ./build/test_usb_matching

# The tests of the blocks of the userland run-time system's malloc,
# Rose.Heap_Blocks (#1561), on the host.

test-heap-blocks:
	cd src/library/kernelapi/heap_blocks_tests \
	    && gprbuild -q -P heap_blocks_tests.gpr \
	    && ./build/test_heap_blocks

# The tests of the elf server's reading of an image (#1763): images of
# both classes from the host's gcc, some linked outside a process's
# layout or cut short, built and run on the host, in a few seconds.  CI
# runs them.
test-elf:
	cd src/servers/elf/tests \
	    && gprbuild -q -P elf_tests.gpr \
	    && sh run-tests.sh

# The tests of the surfaces' event queue, built and run on the host, in
# a few seconds.  CI runs them.  The display server's own tests left the
# core with the display (#2294, #2081).
test-surfaces:
	cd src/library/surface_events_tests \
	    && gprbuild -q -P surface_events_tests.gpr \
	    && ./build/test_surface_events

# The tests of Rose.Lists (#140, #1226), built and run on the host, in a
# few seconds, with the user target's interface packages, which idle
# generates first. CI runs them.

LISTS_TESTS=src/library/lists_tests

# The sample list that a test install's library has (#1217), as the host
# tests write it. test-lists fails when the committed copy is stale.
sample-lists: test-lists-build
	cd $(LISTS_TESTS) && ./build/test_lists --write-sample \
	    ../../../samples/files.list

test-lists-build:
	rm -rf $(LISTS_TESTS)/build/generated
	mkdir -p $(LISTS_TESTS)/build/generated
	$(IDLE) --target user -I interfaces \
	    -o $(LISTS_TESTS)/build/generated \
	    interfaces/*.idl $(LISTS_TESTS)/lists_test.idl
	cd $(LISTS_TESTS) && gprbuild -q -P lists_tests.gpr

test-lists:
	rm -rf $(LISTS_TESTS)/build/generated
	mkdir -p $(LISTS_TESTS)/build/generated
	$(IDLE) --target user -I interfaces 	    -o $(LISTS_TESTS)/build/generated 	    interfaces/*.idl $(LISTS_TESTS)/lists_test.idl
	cd $(LISTS_TESTS) 	    && gprbuild -q -P lists_tests.gpr 	    && ./build/test_lists

# The run-time systems are built when they are missing, so make works after
# make clean.  They aren't rebuilt when their sources change: "make rts"
# does that.

KERNEL_RTS_LIB=$(KERNEL_RTS)/adalib/libgnat.a
USER_RTS_LIB=$(USER_RTS)/adalib/libgnat.a

# Each run-time system is built again when one of its sources is newer
# than its library, so that a change to one of Rose's units in the user
# RTS doesn't leave the programs failing to bind (#2403). "make rts"
# builds both again whatever has changed.

KERNEL_RTS_SOURCES = $(wildcard rts/kernel/custom/adainclude/*) \
    rts/kernel/copy-runtime.sh rts/kernel/rts.gpr rts/kernel/common.gpr \
    rts/kernel/gnat.adc rts/kernel/Makefile

USER_RTS_DIRS = rts/user/src/adainclude src/base src/library/capabilities \
    src/library/kernelapi/system-calls \
    src/library/kernelapi/system-calls-user \
    src/library/kernelapi/arch/$(ARCH)
USER_RTS_INTERFACES = $(shell grep '^[a-z]' rts/user/interfaces)
USER_RTS_SOURCES = $(foreach d,$(USER_RTS_DIRS),$(wildcard $(d)/*.ad[bs])) \
    $(wildcard rts/user/gnat-units*) rts/user/restrictions.adc \
    rts/user/rts.gpr rts/user/create-sources.sh rts/user/Makefile \
    rts/user/interfaces rts/user/start/start.c \
    $(wildcard rts/user/support/*.c rts/user/support/Makefile \
               rts/user/support/gcc/*) \
    $(wildcard $(USER_RTS_INTERFACES:%=interfaces/%.idl))

$(KERNEL_RTS_LIB): $(KERNEL_RTS_SOURCES)
	$(MAKE) -C rts/kernel

$(USER_RTS_LIB): $(KERNEL_RTS_LIB) $(USER_RTS_SOURCES)
	$(MAKE) -C rts/user

rts:
	$(MAKE) -C rts/kernel
	$(MAKE) -C rts/user

# Prove the packages that are in SPARK (projects/spark.gpr).  gnatprove comes
# from Alire, which puts it in ~/.alire/bin, so GNATPROVE can name it.  The
# level is 1, and the book says which packages are proved at it.  A check
# that isn't proved is an error, so that make prove fails, in CI too (#1417).
GNATPROVE ?= gnatprove
PROVE_LEVEL ?= 1

prove: $(USER_RTS_LIB)
	ROSE_USER_RTS=$(CURDIR)/$(USER_RTS) $(GNATPROVE) -P projects/spark.gpr --mode=all --level=$(PROVE_LEVEL) --checks-as-errors=on -j0

interfaces: idl

$(PROJECT):
	sed s/ARCH/$(ARCH)/g projects/kernel-template.gpr > $(PROJECT)

$(BOOT_MODULES): %:
	$(MAKE) -C src/servers/$@

$(DRIVERS): %:
	$(MAKE) -C src/drivers/$@
	cp src/drivers/$@/$@.driver $(INSTALL_DIR)/drivers/$@.caps

# The packages server trusts the build's test key (#2193), which is made
# first.
packages: $(PACKAGE_TEST_KEY).key

# The test package's command (#2078), stripped as an installed program
# is. It reaches a system only in the test package's archive.

package-probe: config interfaces version user-library
	mkdir -p $(dir $(PACKAGE_PROBE))
	$(MAKE) -C src/packages/package_test
	strip -o $(PACKAGE_PROBE) \
	    src/packages/package_test/build/$(ARCH)/bin/package_probe-driver

# The command of the test package's second major (#2084), with the
# Previous_Package_State role, in that major's archive alone.

package-probe-2: config interfaces version user-library
	mkdir -p $(dir $(PACKAGE_PROBE_2))
	$(MAKE) -C src/packages/package_test_2
	strip -o $(PACKAGE_PROBE_2) \
	    src/packages/package_test_2/build/$(ARCH)/bin/package_probe-driver

# The installed copy is stripped, so that every program fits in exec's
# storage region; the build directory keeps the one with debug info.

$(UTILITIES): %:
	mkdir -p $(INSTALL_DIR)/bin/
	$(MAKE) -C src/utilities/$@
	strip -o $(INSTALL_DIR)/bin/$@ src/utilities/$@/build/$(ARCH)/bin/$@-driver
	if [ -f src/utilities/$@/$@.caps ]; then \
	  cp src/utilities/$@/$@.caps $(INSTALL_DIR)/bin/$@.caps; \
	else \
	  rm -f $(INSTALL_DIR)/bin/$@.caps; \
	fi

# A command of a package in src/packages (#2079, #2239, #2271) is built
# with its own Makefile's target, and stripped into PACKAGED_DIR, with its
# caps file, if it has one, for its archive. A copy that an earlier build
# left in the install, or in the drivers that go to the ISO, is removed:
# it reaches a system only in its package.

$(PACKAGE_COMMANDS): %:
	mkdir -p $(PACKAGED_DIR)
	$(MAKE) -C $(call package_command_dir,$@) $@
	strip -o $(PACKAGED_DIR)/$@ \
	    $(call package_command_dir,$@)/build/$(ARCH)/bin/$@-driver
	if [ -f $(call package_command_dir,$@)/$@.caps ]; then \
	  cp $(call package_command_dir,$@)/$@.caps $(PACKAGED_DIR)/$@.caps; \
	else \
	  rm -f $(PACKAGED_DIR)/$@.caps; \
	fi
	rm -f $(INSTALL_DIR)/bin/$@ $(INSTALL_DIR)/bin/$@.caps \
	    $(INSTALL_DIR)/drivers/$@ $(DRIVERDIR)/$@ images/$(ARCH)/drivers/$@

# The images of init's test of exec's Update copying an installed image's
# matching pages (#1110), made from replaceable_test's. They are not in the
# install list.
copy-test-images: replaceable_test
	sh ./scripts/make-copy-test-images $(INSTALL_DIR)/bin/replaceable_test \
	    $(INSTALL_DIR)/bin

# The library's files (ADR 0050), at their paths below build/ARCH/install/
# library, which is /rose/install/library on the ISO. The directory is made
# again each time, so that a file taken out of LIBRARY isn't left there.
# The files of LIBRARY_GENERATED come from GENERATED_LIBRARY_DIR.
library: $(addprefix $(GENERATED_LIBRARY_DIR)/,$(LIBRARY_GENERATED)) \
    florist-sources
	rm -rf $(INSTALL_DIR)/library
	for f in $(LIBRARY); do \
	    mkdir -p $(INSTALL_DIR)/library/$$(dirname $$f) && \
	    cp $$f $(INSTALL_DIR)/library/$$f || exit 1; \
	done
	for f in $(LIBRARY_GENERATED) $$(cut -d' ' -f1 $(FLORIST_SOURCES_FILES)); do \
	    mkdir -p $(INSTALL_DIR)/library/$$(dirname $$f) && \
	    cp $(GENERATED_LIBRARY_DIR)/$$f $(INSTALL_DIR)/library/$$f \
	        || exit 1; \
	done

# The display's default image (ADR 0051, section 4): the same rose as the
# boot menu's.
$(GENERATED_LIBRARY_DIR)/display/settings/background/image: \
    boot/iso/images/rose-splash.png scripts/png-to-qoi.py
	mkdir -p $(dir $@)
	python3 ./scripts/png-to-qoi.py $< $@

$(GENERATED_LIBRARY_DIR)/rose/core/tests/%: $(TESTS_DIR)/library/%
	mkdir -p $(dir $@)
	cp $< $@

# The zip archive that the boot checks retype (ADR 0074, section 8).
$(GENERATED_LIBRARY_DIR)/rose/core/tests/sample.zip: scripts/make-sample-zip
	mkdir -p $(dir $@)
	python3 ./scripts/make-sample-zip $@

# The tree that run_self_tests' contract test checks in each of its forms
# (ADR 0074, implementation step 5).
$(GENERATED_LIBRARY_DIR)/rose/core/tests/contract.zip: \
    scripts/make-contract-zip
	mkdir -p $(dir $@)
	python3 ./scripts/make-contract-zip $@

# The test CA of the https fixture (#1867), which the boot test's https_get
# trusts. scripts/make-tls-fixture makes it, with the fixture's
# certificates, which are committed, so that the build needs no openssl.
$(GENERATED_LIBRARY_DIR)/rose/core/tests/tls-fixture-ca.pem: \
    scripts/tls-fixture/ca.pem
	mkdir -p $(dir $@)
	cp $< $@

# The time zones (ADR 0079, section 2): the tz database's zones,
# compiled by zic, in one zip archive, which the install copies as a file
# of the zip kind, so that the library shows it as a directory (#2162);
# each zone as a file of its own would be a process of its own.
$(TZDATA_TARBALL):
	mkdir -p $(dir $@)
	curl -sSfL -o $@.part \
	    https://data.iana.org/time-zones/releases/tzdata$(TZDATA_VERSION).tar.gz
	echo "$(TZDATA_SHA512)  $@.part" | sha512sum --quiet -c -
	mv $@.part $@

$(GENERATED_LIBRARY_DIR)/time/zones: $(TZDATA_TARBALL) \
    scripts/make-time-zones
	mkdir -p $(dir $@)
	python3 ./scripts/make-time-zones $< $@

$(GENERATED_LIBRARY_DIR)/rose/core/tests/boot-checks/%: scripts/boot-checks/%
	mkdir -p $(dir $@)
	cp $< $@

$(GENERATED_LIBRARY_DIR)/rose/core/tests/serve/%: \
    src/utilities/serve/tests/site/%
	mkdir -p $(dir $@)
	cp $< $@

$(GENERATED_LIBRARY_DIR)/rose/core/tests/raven/test-suite.scm: \
    $(RAVEN_TEST_SUITE)
	mkdir -p $(dir $@)
	cp $< $@

$(GENERATED_LIBRARY_DIR)/language/raven/%: \
    src/library/raven/raven/share/raven/libraries/%
	mkdir -p $(dir $@)
	cp $< $@

# Rose.UI's default stylesheet, in the directory of the package UI.Html,
# which the library role UI.Html_Library binds (ADR 0066, #1676).

$(GENERATED_LIBRARY_DIR)/ui/html/%: src/library/ui/share/%
	mkdir -p $(dir $@)
	cp $< $@

# The page and stylesheet of notes, Rose.UI's demonstration (#1677), in
# the directory of its package, Rose.Core.Demos, which its
# Package_Library role binds.

$(GENERATED_LIBRARY_DIR)/rose/core/demos/%: src/utilities/notes/library/%
	mkdir -p $(dir $@)
	cp $< $@

# The sign-in page of login and its stylesheet (ADR 0067, #1702), in the
# directory of its package, Rose.Core, which its Package_Library role
# binds.

$(GENERATED_LIBRARY_DIR)/rose/core/%: src/utilities/login/library/%
	mkdir -p $(dir $@)
	cp $< $@

# ntp's default time servers (ADR 0072, section 5; #1884), in the same
# directory, so that the install makes no directory for them.

$(GENERATED_LIBRARY_DIR)/rose/core/ntp-servers: \
    src/drivers/ntp/library/ntp-servers
	mkdir -p $(dir $@)
	cp $< $@

# The default trust anchors of petal's https scheme (ADR 0071, section 3;
# #1866): the Mozilla root bundle, as curl extracts it, which
# scripts/update-roots refreshes. In the same directory, so that the
# install makes no directory for it.

$(GENERATED_LIBRARY_DIR)/rose/core/roots.pem: \
    src/drivers/http/library/roots.pem
	mkdir -p $(dir $@)
	cp $< $@

# Leander's own Haskell tests, which test-boot runs with the leander
# command (#1487).

$(GENERATED_LIBRARY_DIR)/rose/core/tests/leander/RunTests.hs: \
    src/library/leander/leander/share/leander/tests/RunTests.hs
	mkdir -p $(dir $@)
	cp $< $@

$(GENERATED_LIBRARY_DIR)/language/leander/modules/%: $(LEANDER_MODULES_DIR)/%
	mkdir -p $(dir $@)
	cp $< $@

$(GENERATED_LIBRARY_DIR)/language/leander/modules/%.hs: \
    $(TRELLIS_MODULES_DIR)/%.hs
	mkdir -p $(dir $@)
	cp $< $@

# The modules' images (#1560). leander_precompile compiles a copy of the
# modules in LEANDER_IMAGE_DIR, the Prelude first, since every other
# module imports it, and writes each image beside its source. An image
# records its source by name, size and contents, not by where it is, so
# it is the image of the same file in //library on Rose.

$(GENERATED_LIBRARY_DIR)/language/leander/modules/%.skix: \
    $(LEANDER_IMAGE_DIR)/.stamp
	mkdir -p $(dir $@)
	cp $(LEANDER_IMAGE_DIR)/modules/$*.skix $@

$(LEANDER_IMAGE_DIR)/.stamp: $(LEANDER_PRECOMPILE) \
    $(addprefix $(LEANDER_MODULES_DIR)/,$(LEANDER_MODULES)) \
    $(addprefix $(TRELLIS_MODULES_DIR)/,$(TRELLIS_MODULES))
	rm -rf $(LEANDER_IMAGE_DIR)
	mkdir -p $(LEANDER_IMAGE_DIR)
	cp -r $(LEANDER_MODULES_DIR) $(LEANDER_IMAGE_DIR)/modules
	cp -r $(TRELLIS_MODULES_DIR)/. $(LEANDER_IMAGE_DIR)/modules
	$(LEANDER_PRECOMPILE) $(LEANDER_IMAGE_DIR) Prelude.hs \
	    $(filter-out Prelude.hs,$(LEANDER_MODULES)) $(TRELLIS_MODULES)
	touch $@

leander-package: leander library $(PACKAGE_TEST_KEY).key
	python3 ./scripts/make-package $(LEANDER_PACKAGE) \
	    --package Language.Leander --version $(LEANDER_VERSION) \
	    $(call package_description,interfaces/language-leander.idl) \
	    --key $(PACKAGE_TEST_KEY).key --target $(ARCH) $(PREVIOUS_RELEASE) \
	    --command leander=$(INSTALL_DIR)/bin/leander \
	    $(foreach m,$(LEANDER_MODULES) $(LEANDER_IMAGES),\
	        --file modules/$(m)=$(GENERATED_LIBRARY_DIR)/language/leander/modules/$(m)) \
	    --store 'library/*.skix'
	python3 ./scripts/check-package --key $(PACKAGE_TEST_KEY).public \
	    $(LEANDER_PACKAGE)

# The packages that the install media carries (#2079), in
# build/ARCH/install/packages, which is made again each time, so that a
# package taken out of INSTALL_PACKAGES isn't left there.
install-packages: $(INSTALL_PACKAGE_TARGETS)
	rm -rf $(INSTALL_DIR)/packages
	mkdir -p $(INSTALL_DIR)/packages
	for p in $(INSTALL_PACKAGES); do \
	    cp $${p#*=} $(INSTALL_DIR)/packages/$${p%%=*}.zip || exit 1; \
	done
ifeq ($(RELEASE),yes)
	$(RELEASE_TAKE) $(foreach p,$(INSTALL_PACKAGES),\
	    $(lastword $(subst =, ,$(p)))=$(INSTALL_DIR)/packages/$(firstword $(subst =, ,$(p))).zip)
endif

# A release build is allowed (#2242): with RELEASE=yes, the version isn't
# a -dev one, and keys/ holds the release key's public half. Without it,
# there is nothing to check.
check-release:
ifeq ($(RELEASE),yes)
	python3 ./scripts/release-packages check --version "$(ISO_VERSION)" \
	    $(RELEASE_KEYS)
endif

# The first step of a release build (#2242): the packages that the
# release key has to sign, built and collected in FOR_SIGNING, for the
# maintainer to sign on the machine that holds the key.
packages-for-signing: check-release $(INSTALL_PACKAGE_TARGETS)
	python3 ./scripts/release-packages collect --output $(FOR_SIGNING) \
	    $(RELEASE_SIGNED_ARCHIVES)

delve-package: delve delve_map $(PACKAGE_TEST_KEY).key
	test -n "$(DELVE_VERSION)" || { \
	    echo "delve-package: $(DELVE_DIR)/game-delve.idl has no" \
	        "Version"; exit 1; }
	python3 ./scripts/make-package $(DELVE_PACKAGE) \
	    --package Game.Delve --version $(DELVE_VERSION) \
	    $(call package_description,$(DELVE_DIR)/game-delve.idl) \
	    --key $(PACKAGE_TEST_KEY).key --target $(ARCH) $(PREVIOUS_RELEASE) \
	    --command delve=$(PACKAGED_DIR)/delve \
	    --command delve_map=$(PACKAGED_DIR)/delve_map
	python3 ./scripts/check-package --key $(PACKAGE_TEST_KEY).public \
	    $(DELVE_PACKAGE)

kilo-package: kilo $(PACKAGE_TEST_KEY).key
	test -n "$(KILO_VERSION)" || { \
	    echo "kilo-package: $(KILO_DIR)/editor-kilo.idl has no" \
	        "Version"; exit 1; }
	python3 ./scripts/make-package $(KILO_PACKAGE) \
	    --package Editor.Kilo --version $(KILO_VERSION) \
	    $(call package_description,$(KILO_DIR)/editor-kilo.idl) \
	    --key $(PACKAGE_TEST_KEY).key --target $(ARCH) $(PREVIOUS_RELEASE) \
	    --command kilo=$(PACKAGED_DIR)/kilo
	python3 ./scripts/check-package --key $(PACKAGE_TEST_KEY).public \
	    $(KILO_PACKAGE)

# The test install's package (#2336): state_test, and the files of
# TESTS_GENERATED and TESTS_SAMPLES in its library. The archives among
# them are stored, not deflated again.
tests-package: state_test $(PACKAGE_TEST_KEY).key \
    $(addprefix $(GENERATED_LIBRARY_DIR)/rose/core/tests/,$(TESTS_GENERATED)) \
    $(TESTS_SAMPLES)
	test -n "$(TESTS_VERSION)" || { \
	    echo "tests-package: $(TESTS_DIR)/rose-core-tests.idl has no" \
	        "Version"; exit 1; }
	python3 ./scripts/make-package $(TESTS_PACKAGE) \
	    --package Rose.Core.Tests --version $(TESTS_VERSION) \
	    $(call package_description,$(TESTS_DIR)/rose-core-tests.idl) \
	    --key $(PACKAGE_TEST_KEY).key --target $(ARCH) $(PREVIOUS_RELEASE) \
	    --command state_test=$(PACKAGED_DIR)/state_test \
	    $(foreach f,$(TESTS_GENERATED),\
	        --file $(f)=$(GENERATED_LIBRARY_DIR)/rose/core/tests/$(f)) \
	    $(foreach f,$(TESTS_SAMPLES),--file $(f)=$(f)) \
	    --store 'library/*.zip'
	python3 ./scripts/check-package --key $(PACKAGE_TEST_KEY).public \
	    $(TESTS_PACKAGE)

$(PACKAGE_TEST_KEY).key:
	python3 ./scripts/make-package-key --test $(PACKAGE_TEST_KEY)

# The packages that init's packages test installs and refuses (#2193):
# Rose.Core.Package_Test, whose commands are a copy of echo and
# package_probe, which petal binds the package's roles for (#2078), and
# copies of it that are changed, signed by another key, and for the other
# target; the two that florist's checks install (#2082); and the second
# major, Rose.Core.Package_Test 2.0.0, with package_probe_2 (#2084); and
# the fixture source's indexes, whose records the test checks (#2390).
# What the boot tests' HTTP fixture serves as that source, which florist
# installs from, is in build/package-source/$(ARCH), and isn't on the
# media.
$(addprefix $(GENERATED_LIBRARY_DIR)/rose/core/tests/,$(PACKAGE_TESTS)) &: \
    echo package-probe package-probe-2 $(PACKAGE_TEST_KEY).key \
    scripts/make-test-packages src/base/rose-version.ads \
    scripts/make-package scripts/package-format.py
	python3 ./scripts/make-test-packages \
	    $(GENERATED_LIBRARY_DIR)/rose/core/tests \
	    --command $(INSTALL_DIR)/bin/echo --probe $(PACKAGE_PROBE) \
	    --probe-2 $(PACKAGE_PROBE_2) \
	    --target $(ARCH) --source build/package-source/$(ARCH) \
	    --key $(PACKAGE_TEST_KEY).key --other-key $(PACKAGE_OTHER_KEY).key

# The binding of Trellis.Host (ADR 0065, section 2), from the copy of
# it beside its image. Nobody edits it: a change to the boundary is a
# change to Trellis.Host.

trellis-host-binding: $(TRELLIS_HOST_BINDING_DIR)/trellis_host_binding.ads

$(TRELLIS_HOST_BINDING_DIR)/trellis_host_binding.ads: \
    $(LEANDER_IMAGE_DIR)/.stamp
	$(LEANDER_BINDING) $(LEANDER_IMAGE_DIR) \
	    $(LEANDER_IMAGE_DIR)/modules/Trellis/Host.hs \
	    Trellis_Host_Binding $(TRELLIS_HOST_BINDING_DIR)

# The disassembly and ELF headers of the kernel and every program, in
# logs/, for reading a crash address. Nothing in the build or the tests
# uses them, and after a clean build every program is dumped, which takes
# a long time, so the build leaves them out: make exports when needed.

exports:
	sh ./scripts/export-elf-trace

stripped:
	sh ./scripts/prepare-boot-executables

# GRUB and the boot partition for hd0, which the installer writes (#322)
bootdisk:
	sh ./scripts/make-boot-disk

hdd:
	sh ./scripts/rose-hdd-install

iso:
	sh ./scripts/rose-iso-install

# Copy the ISO to the rose-os.org web root.  This doesn't build anything,
# so run "make" first.  The copy goes to a temporary name and is renamed
# into place, so a download never gets a half-written ISO.  Its version,
# from Rose.Version, goes in rose.iso.version for the landing page.  A
# release candidate, whose version has "-rc" (ADR 0031, section 9), is
# published as rose-rc.iso, with rose-rc.iso.version, so that it never
# replaces the release the landing page offers.
#
# Each architecture's ISO is published (ADR 0069 decision 7): i686's as
# rose.iso and rose-rc.iso, and x86_64's as rose-x86_64.iso and
# rose-x86_64-rc.iso.  So a release runs it for each:
# "make ARCH=i686 publish-iso" and "make ARCH=x86_64 publish-iso".
ISO_PUBLISH_DIR ?= /var/www/rose-os.org/html
ISO_VERSION = $(shell sed -n \
  's/.*Version_String *: constant String := "\(.*\)";/\1/p' \
  src/base/rose-version.ads)
ISO_PUBLISH_NAME = rose$(if $(filter x86_64,$(ARCH)),-x86_64)$(if \
  $(findstring -rc,$(ISO_VERSION)),-rc)

publish-iso:
	test -f $(IMAGES)/rose.iso
	test -d $(ISO_PUBLISH_DIR)
	test -n "$(ISO_VERSION)"
	cp $(IMAGES)/rose.iso $(ISO_PUBLISH_DIR)/.$(ISO_PUBLISH_NAME).iso.new
	mv -f $(ISO_PUBLISH_DIR)/.$(ISO_PUBLISH_NAME).iso.new \
	  $(ISO_PUBLISH_DIR)/$(ISO_PUBLISH_NAME).iso
	echo "$(ISO_VERSION)" > $(ISO_PUBLISH_DIR)/$(ISO_PUBLISH_NAME).iso.version

# Publishing packages (ADR 0077, section 7; #2087), on the server whose
# web root ISO_PUBLISH_DIR is, as publish-iso does. Each source keeps an
# index for each series and target, in SOURCE_ROOT/SERIES/TARGET.
#
# rose, signed by the release key: at a release, the maintainer signs the
# media's packages with scripts/sign-packages, on the machine that holds
# the key, and there makes the next index with scripts/make-index, in a
# copy of the published SERIES/TARGET directory (or, for a series' first,
# make-index --new rose SERIES TARGET). "make PACKAGES=DIRECTORY
# publish-packages" then publishes it, checked against the release keys.
#
# rose-nightly, signed by the nightly key, which the nightly build's
# server keeps outside the build's clone: after "make NIGHTLY=yes
# NIGHTLY_KEY=PUBLIC", "make NIGHTLY=yes NIGHTLY_KEY=PUBLIC
# NIGHTLY_SIGNING_KEY=PRIVATE nightly-packages" makes the next index from
# the media's packages in NIGHTLY_STAGED, and "make NIGHTLY=yes
# NIGHTLY_KEY=PUBLIC publish-packages" publishes it.
#
# NIGHTLY_OUTSIDE_PACKAGES are the archives of programs that left the
# core for repositories of their own (ADR 0076), as aragain has (#2243),
# which the nightly build makes against the night's SDK, with the
# night's versions: nightly-packages publishes them with the media's.
PACKAGES_PUBLISH_DIR ?= $(ISO_PUBLISH_DIR)/packages
NIGHTLY_PUBLISH_DIR ?= $(ISO_PUBLISH_DIR)/nightly/packages
NIGHTLY_SIGNING_KEY ?=
NIGHTLY_OUTSIDE_PACKAGES ?=
NIGHTLY_STAGED=build/nightly-packages/$(ARCH)
PACKAGES ?=
ifeq ($(NIGHTLY),yes)
PUBLISH_PACKAGES=--source rose-nightly $(addprefix --key ,$(NIGHTLY_KEY)) \
    $(or $(PACKAGES),$(NIGHTLY_STAGED)) $(NIGHTLY_PUBLISH_DIR)
else
PUBLISH_PACKAGES=--source rose $(addprefix --key ,$(RELEASE_KEYS)) \
    $(PACKAGES) $(PACKAGES_PUBLISH_DIR)
endif

nightly-packages: $(MEDIA_PACKAGE_TARGETS)
	test "$(NIGHTLY)" = yes || { \
	    echo "nightly-packages: only a nightly build, make NIGHTLY=yes"; \
	    exit 1; }
	test -n "$(NIGHTLY_SIGNING_KEY)" || { \
	    echo "nightly-packages: NIGHTLY_SIGNING_KEY names the nightly" \
	        "key's private file"; exit 1; }
	python3 ./scripts/nightly-packages --key $(NIGHTLY_SIGNING_KEY) \
	    --published $(NIGHTLY_PUBLISH_DIR) --output $(NIGHTLY_STAGED) \
	    $(foreach p,$(MEDIA_PACKAGES),$(lastword $(subst =, ,$(p)))) \
	    $(NIGHTLY_OUTSIDE_PACKAGES)

publish-packages:
	test -n "$(PACKAGES)$(filter yes,$(NIGHTLY))" || { \
	    echo "publish-packages: make PACKAGES=DIRECTORY publish-packages"; \
	    exit 1; }
	python3 ./scripts/publish-packages $(PUBLISH_PACKAGES)

finished:
	@echo Build finished at `date`

doc:
	$(MAKE) -C doc

$(ROSE): $(RELOC)

$(RELOC): kernel boot

# What has to come before what, for make -j.  The servers link the kernel's
# util.o, which boot builds from the kernel's objects.  Everything that is
# built from IDL needs the generated interfaces.

$(BOOT_MODULES): config interfaces version $(KERNEL_RTS_LIB) $(ROSE)
$(DRIVERS) $(UTILITIES) $(PACKAGE_COMMANDS): config interfaces version \
    user-library
user-library: $(USER_RTS_LIB)
leander-library: $(USER_RTS_LIB)
raven-library: $(USER_RTS_LIB)
dcf-library: $(USER_RTS_LIB)
zip-library: dcf-library trees-library
trees-library: user-library
fat-library: trees-library
ui-library: user-library
trellis: leander-library trellis-host-binding
hac: hac-library
scheme: raven-library
zip: zip-library trees-library
zip_view: zip-library trees-library
zones: zip-library
florist: zip-library
media: fat-library trees-library
notes: ui-library
login: ui-library
button: ui-library
leander: leander-library
hac-library: $(USER_RTS_LIB)
kernel: config interfaces version
boot: kernel
exports stripped: programs
bootdisk: stripped
iso: bootdisk
finished: iso

# The generated interface packages that the kernel uses, for their
# endpoint ids, and their groups' packages (ADR 0034). Only these are
# linked into the kernel's sources.

KERNEL_INTERFACES=checkpoints checkpoints-kernel_log processes \
    processes-kernel_process processes-memory processes-process \
    processes-restorable processes-signalled

# Links left from an earlier list, such as before the interfaces were
# grouped, would name files that no longer exist, so they go first.

kernel:
	mkdir -p build/$(ARCH)/kernel/interfaces
	rm -f build/$(ARCH)/kernel/interfaces/*.ads
	for name in $(KERNEL_INTERFACES); do \
	  ln -sf $(CURDIR)/src/library/kernelapi/generated/rose-interfaces-$$name.ads build/$(ARCH)/kernel/interfaces/; \
	done
	gnatmake -Pprojects/kernel_$(ARCH)

boot:
	$(MAKE) -C src/asm/$(ARCH)

idl:
	$(MAKE) -C src/library/kernelapi/generated

# The library that every program built with the userland run-time system
# imports (#1067), projects/user_library.gpr: the user target's interface
# packages and src/library/rose, built once. Its units are those, less the
# ones that the RTS provides (rts/user/rose_rts.gpr), since a unit belongs to
# only one project, and less Rose.Directories, which only restore uses. The
# programs see the library as already built, so it is built here, before
# any of them.

USER_LIBRARY=build/$(ARCH)/user/library
USER_RTS_UNITS=rts/user/build/$(ARCH)-rose/rose-units.lst

user-library:
	IDLE=$(IDLE) sh ./scripts/generate-user-interfaces
	mkdir -p $(USER_LIBRARY)
	{ ls build/$(ARCH)/user/interfaces/generated; ls src/library/rose; \
	  ls src/library/rose/arch/$(ARCH); } \
	    | grep -vxF -f $(USER_RTS_UNITS) | grep -v '^rose-directories\.' \
	    | grep '\.ad[sb]$$' > $(USER_LIBRARY)/units.lst
	gprbuild -p -j0 -P projects/user_library.gpr \
	    -XROSE_USER_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Leander, the Haskell compiler, and Skit, its SKI combinator machine, as a
# library for the programs that use it (#1482): src/library/leander/
# leander.gpr, from the git submodules src/library/leander/leander and
# src/library/leander/skit. As with the user library, the programs see it
# as already built, so it is built here.

leander-library:
	@test -f src/library/leander/leander/src/leander.ads \
	    -a -f src/library/leander/skit/src/skit.ads || { \
	    echo "leander-library: no Leander or Skit sources in" \
	        "src/library/leander: run git submodule update --init"; exit 1; }
	gprbuild -p -j0 -P src/library/leander/leander.gpr \
	    -XROSE_LEANDER_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Raven, the Scheme machine, as a library for the programs that use it
# (#1510): src/library/raven/raven.gpr, from the git submodule
# src/library/raven/raven. As with the user library, the programs see it
# as already built, so it is built here.

raven-library:
	@test -f src/library/raven/raven/src/raven.ads || { \
	    echo "raven-library: no Raven sources in src/library/raven/raven:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -p -j0 -P src/library/raven/raven.gpr \
	    -XROSE_RAVEN_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# DCF-Ada, the zip reader and inflater (#1932), as a library for the
# programs that read zip archives (ADR 0074): src/library/dcf/dcf.gpr,
# from the git submodule src/library/dcf/dcf-ada. As with the user
# library, the programs see it as already built, so it is built here.

dcf-library:
	@test -f src/library/dcf/dcf-ada/dcf/src/dcf.ads || { \
	    echo "dcf-library: no DCF-Ada sources in src/library/dcf/dcf-ada:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -p -j0 -P src/library/dcf/dcf.gpr \
	    -XROSE_DCF_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Zip_Trees, a zip archive as a tree (#1932), as a library for the zip
# kind's command and the zip viewer (ADR 0074): src/library/zip/zip.gpr,
# on DCF-Ada. As with the user library, the programs see it as already
# built, so it is built here.

zip-library:
	gprbuild -p -j0 -P src/library/zip/zip.gpr \
	    -XROSE_ZIP_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Read_Only_Trees, read-only trees and their service (ADR 0074, ADR 0078),
# as a library for the programs that serve one: the zip kind's command and
# the zip viewer. src/library/trees/trees.gpr, on the user library. As
# with the user library, the programs see it as already built, so it is
# built here.

trees-library:
	gprbuild -p -j0 -P src/library/trees/trees.gpr \
	    -XROSE_TREES_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Fat_Trees, a FAT file system as a read-only tree (#2035), as a library
# for media, which serves USB sticks' file systems (ADR 0078):
# src/library/fat/fat.gpr, on the trees library. As with the user library,
# the programs see it as already built, so it is built here, even before a
# program imports it.

fat-library:
	gprbuild -p -j0 -P src/library/fat/fat.gpr \
	    -XROSE_FAT_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# Rose.UI, user interfaces in HTML and CSS (ADR 0066, #1668), as a
# library for the programs that use it: src/library/ui/ui.gpr. As with
# the user library, the programs see it as already built, so it is
# built here, with the userland run-time system, even before a program
# imports it.

ui-library:
	gprbuild -p -j0 -P src/library/ui/ui.gpr \
	    -XROSE_UI_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

# HAC, the HAC Ada Compiler, as a library for the programs built with the
# userland run-time system (#1473), projects/hac_library.gpr: the hac
# command, and trellis for its scripts (ADR 0059). Its sources are the git
# submodule src/utilities/hac/hac. As with user-library, the programs see
# the library as already built, so it is built here, before any of them.

hac-library:
	@test -f src/utilities/hac/hac/src/hat.ads || { \
	    echo "hac-library: no HAC sources in src/utilities/hac/hac:" \
	        "run git submodule update --init"; exit 1; }
	gprbuild -p -j0 -P projects/hac_library.gpr \
	    -XROSE_HAC_LIBRARY_BUILT=false $(GPRBUILD_CARGS)

config:
	mkdir -p $(BUILDDIR)
	mkdir -p $(MODULEDIR)
	mkdir -p $(DRIVERDIR)
	mkdir -p $(INSTALL_DIR)/drivers

# Rose.Build, the build id in the boot banners, Rose.Interface_Level, the
# interfaces that a checkpoint records (#375), and Rose.Views, the views
# that init writes to //system/views (#1226), in build/version.  They run
# on every build, and only rewrite a file when it changes.
version:
	sh ./scripts/make-build-id
	sh ./scripts/make-interface-level
	sh ./scripts/make-views-table

# What the build makes, and nothing else, for both architectures: the
# generated interfaces, the run-time systems (with what they built outside
# their build directories before #2205), the programs' build directories,
# the images, and the logs.  What is in git stays, such as
# logs/rose-log-files.txt, and so does a disk image (rose-hd0.img): that
# is data.

clean:
	$(MAKE) -C src/library/kernelapi/generated clean
	$(MAKE) -C doc clean
	rm -rf build/*
	rm -rf rts/kernel/build rts/kernel/gnat-src rts/user/build
	rm -f rts/user/start/start.o rts/user/support/*.o \
	    rts/user/support/librose-util.a
	rm -rf src/servers/*/build src/drivers/*/build src/utilities/*/build
	rm -rf src/packages/*/build src/packages/*/*/build
	rm -rf src/library/host/build
	rm -rf images/*/tmp images/*/drivers images/*/rose.iso
	rm -rf images/tmp images/drivers images/rose.iso build/arch
	rm -f logs/rose-objdump.txt logs/rose-*-objdump.txt logs/rose-*-elf.txt logs/rose-*.sha1 logs/rose-iso.log
	find src rts projects -name "b~*" -delete

FORCE:
