ROOT=../../..
include $(ROOT)/mk/common.mk

all: tree_contract
	cp ./build/$(ARCH)/bin/tree_contract-driver ../../../build/$(ARCH)/drivers/tree_contract

# The spec of Rose.Core.Tree_Contract, its main and its metadata are
# generated from IDL (ADR 0002) for the user target. Rose.Core and the
# interfaces it uses come from the userland library
# (projects/user_library.gpr, #1067). Its checks are those of
# run_self_tests' contract test, in ../run_self_tests/shared, for the
# boot test of //media (ADR 0078, #2035).

tree_contract:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-tree_contract.idl
	gprbuild $(GPRBUILD_CARGS)
