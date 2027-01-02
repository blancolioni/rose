ROOT=../../..
include $(ROOT)/mk/common.mk

# The interface packages of the host backings (#1101), and of the
# interfaces they name, for the host target (idle#133): each package has
# only its object type, since a host program has no caps.

HOST_INTERFACES= \
	common-removable common-resource common-transactional common-tree \
	files-directory files-fixed_directory files-writable_directory \
	files-file files-writable_file files-transactional_writable_file \
	streams-readable streams-reader streams-writer \
	streams-releasable_reader streams-releasable_writer \
	streams-seekable streams-seekable_reader streams-stream \
	streams-rewritable streams-transactional_rewritable \
	time-clock core-units core-files files-timestamped \
	text-lines text-writable_lines text-transactional_lines \
	files-kinded_directory files-kinded_writable_directory

all:
	mkdir -p build/generated build/obj
	$(IDLE) --target host -I $(INTERFACES) -o build/generated \
	    $(HOST_INTERFACES:%=$(INTERFACES)/%.idl)

clean:
	rm -rf build
