ROOT=../../..
include $(ROOT)/mk/common.mk

all: petal
	cp ./build/$(ARCH)/bin/petal-driver ../../../build/$(ARCH)/drivers/petal

# Petal is a command (#457): the spec of Rose.Core.Petal, its main and its
# metadata are generated from IDL (ADR 0002) for the user target (#793),
# and so are the clients of the pipe, prompt and names commands, which it
# launches (#341, #1632, #1396). Its text adapter renders records itself
# (Petal.Adapters, #1969).
# Rose.Core and the interfaces petal uses come from the userland library
# (projects/user_library.gpr, #1067).

petal:
	mkdir -p build/$(ARCH)/obj
	mkdir -p build/$(ARCH)/bin
	mkdir -p build/generated
	$(USER_IDLE) rose-core-petal.idl
	$(USER_IDLE) --command-client ../pipe/rose-core-pipe.idl \
	    ../prompt/rose-core-prompt.idl ../names/rose-core-names.idl
	gprbuild petal.gpr $(GPRBUILD_CARGS)

# The decisions of sudo, of how a stream reaches its consumer (#1216),
# of the stages of a pipeline (#341), and of the view that a command
# with a bound reads through (#1343), are plain Ada, so they are
# tested on the host.  CI runs them.

.PHONY: test

test:
	mkdir -p build/test
	cd build/test && gnatmake -gnata -I../../src -I../../src/launch \
	    ../../test/privileges_test.adb && ./privileges_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 	    -I../../src -I../../src/launch -I../../../../library 	    -I../../../../library/rose -I../../../../base 	    ../../test/stream_types_test.adb && ./stream_types_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 \
	    -I../../src -I../../src/launch -I../../../../library \
	    -I../../../../library/rose -I../../../../base \
	    ../../test/command_lines_test.adb && ./command_lines_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 \
	    -I../../src -I../../src/launch -I../../../../library \
	    -I../../../../library/rose -I../../../../base \
	    ../../test/completion_words_test.adb && ./completion_words_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 \
	    -I../../src -I../../src/launch ../../test/name_case_test.adb \
	    && ./name_case_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 \
	    -gnat2022 -I../../../../library/rose -I../../../../base \
	    ../../test/content_signatures_test.adb && ./content_signatures_test
	cd build/test && gnatmake -gnata -gnatwa -gnatyabcefhiklmnoprst -gnatyM79 \
	    -I../../src -I../../src/launch ../../test/views_test.adb \
	    && ./views_test
