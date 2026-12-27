# mk/sdk.mk: for the Makefile of a program built outside the Rose tree,
# against an unpacked rose-sdk archive (ADR 0076, #2241). The program
# sets ROSE_SDK to the archive's directory (in its Makefile, or in the
# environment) and includes this:
#
#     include $(ROSE_SDK)/mk/sdk.mk
#
# It gives what mk/common.mk gives a program in the tree: ARCH, IDLE,
# USER_IDLE and GPRBUILD_CARGS. It also puts the SDK's projects on
# GPR_PROJECT_PATH, so the program's project file withs "sdk.gpr".
#
# The archive is for one architecture, and its run-time system takes
# GNAT's own units from the GCC that built it, so the program has to be
# built for that architecture by a GCC with the same major version: this
# stops with a message if it isn't.

ifndef ROSE_SDK
$(error ROSE_SDK is not set: set it to an unpacked rose-sdk archive)
endif

ifeq ($(wildcard $(ROSE_SDK)/SDK),)
$(error $(ROSE_SDK) is not a rose-sdk archive: it has no SDK file)
endif

SDK_VERSION := $(shell sed -n 's/^version: *//p' $(ROSE_SDK)/SDK)
SDK_ARCH := $(shell sed -n 's/^arch: *//p' $(ROSE_SDK)/SDK)
SDK_GCC := $(shell sed -n 's/^gcc: *//p' $(ROSE_SDK)/SDK)

ARCH ?= $(SDK_ARCH)
ifneq ($(ARCH),$(SDK_ARCH))
$(error ARCH is $(ARCH), but $(ROSE_SDK) is the SDK for $(SDK_ARCH))
endif
export ARCH

GCC_MAJOR := $(firstword $(subst ., ,$(shell gcc -dumpfullversion)))
ifneq ($(GCC_MAJOR),$(firstword $(subst ., ,$(SDK_GCC))))
$(error this gcc is version $(shell gcc -dumpfullversion), but the SDK was built with $(SDK_GCC): use GCC $(firstword $(subst ., ,$(SDK_GCC))))
endif

IDLE ?= idle
INTERFACES = $(ROSE_SDK)/interfaces
GPRBUILD_CARGS = -cargs -gno-record-gcc-switches
USER_IDLE = $(IDLE) --target user -I $(INTERFACES) -o build/generated

export GPR_PROJECT_PATH := $(abspath $(ROSE_SDK))/projects$(if $(GPR_PROJECT_PATH),:$(GPR_PROJECT_PATH))
