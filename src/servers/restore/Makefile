ROOT=../../..
include $(ROOT)/mk/common.mk

BUILDDIR=./build/obj
RELOC=$(BUILDDIR)/restore.reloc.o
READER_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-streams-reader.o \
	$(BUILDDIR)/rose-interfaces-streams-reader-client.o
DIRECTORY_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-files-directory.o \
	$(BUILDDIR)/rose-interfaces-files-directory-client.o \
	$(BUILDDIR)/rose-interfaces-common-tree.o \
	$(BUILDDIR)/rose-interfaces-common-tree-client.o \
	$(BUILDDIR)/rose-interfaces-streams-readable.o \
	$(BUILDDIR)/rose-interfaces-streams-readable-client.o
FILE_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-files-file.o \
	$(BUILDDIR)/rose-interfaces-files-file-client.o \
	$(BUILDDIR)/rose-interfaces-streams-releasable_reader.o \
	$(BUILDDIR)/rose-interfaces-streams-releasable_reader-client.o \
	$(BUILDDIR)/rose-interfaces-streams-releasable_reader-client-conversions.o \
	$(BUILDDIR)/rose-interfaces-streams-seekable_reader.o \
	$(BUILDDIR)/rose-interfaces-streams-seekable_reader-client.o
FILE_SYSTEM_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-files-file_system.o \
	$(BUILDDIR)/rose-interfaces-files-file_system-client.o
BLOCK_DEVICE_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-storage-block_array.o \
	$(BUILDDIR)/rose-interfaces-storage-block_array-client.o
UPDATE_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-processes-exec.o \
	$(BUILDDIR)/rose-interfaces-processes-exec-client.o \
	$(BUILDDIR)/rose-interfaces-processes-launch.o \
	$(BUILDDIR)/rose-interfaces-processes-launch-client.o \
	$(BUILDDIR)/rose-interfaces-processes-process_control.o \
	$(BUILDDIR)/rose-interfaces-processes-process_control-client.o \
	$(BUILDDIR)/rose-interfaces-commands-map.o \
	$(BUILDDIR)/rose-interfaces-commands-map-client.o \
	$(BUILDDIR)/rose-interfaces-commands-lookup.o \
	$(BUILDDIR)/rose-interfaces-commands-lookup-client.o \
	$(BUILDDIR)/rose-interfaces-storage-bank.o \
	$(BUILDDIR)/rose-interfaces-storage-bank-client.o \
	$(BUILDDIR)/rose-interfaces-storage-dependent.o \
	$(BUILDDIR)/rose-interfaces-storage-dependent-client.o \
	$(BUILDDIR)/restore-replacing.o \
	$(BUILDDIR)/rose-launch_calls.o \
	$(BUILDDIR)/rose-launch_manifests.o \
	$(BUILDDIR)/rose-interfaces-processes-replaceable.o \
	$(BUILDDIR)/rose-interfaces-processes-replacer.o \
	$(BUILDDIR)/rose-interfaces-processes-replacer-client.o \
	$(BUILDDIR)/rose-interfaces-processes-replacement.o \
	$(BUILDDIR)/rose-interfaces-processes-replacement-client.o \
	$(BUILDDIR)/rose-interfaces-screens.o \
	$(BUILDDIR)/rose-interfaces-screens-terminal.o \
	$(BUILDDIR)/rose-interfaces-screens-terminal-client.o \
	$(BUILDDIR)/rose-interfaces-screens-lockable_terminal.o \
	$(BUILDDIR)/rose-interfaces-screens-console_lock.o \
	$(BUILDDIR)/rose-interfaces-screens-console_lock-client.o \
	$(BUILDDIR)/rose-interfaces-screens-surface_console.o \
	$(BUILDDIR)/rose-interfaces-screens-surface_console-client.o \
	$(BUILDDIR)/rose-interfaces-screens-surface.o \
	$(BUILDDIR)/rose-interfaces-screens-surface-client.o \
	$(BUILDDIR)/rose-interfaces-files-fixed_directory.o \
	$(BUILDDIR)/rose-interfaces-files-fixed_directory-client.o \
	$(BUILDDIR)/rose-interfaces-files-writable_file.o \
	$(BUILDDIR)/rose-interfaces-files-writable_file-client.o \
	$(BUILDDIR)/rose-interfaces-files-transactional_writable_file.o \
	$(BUILDDIR)/rose-interfaces-files-transactional_writable_file-client.o \
	$(BUILDDIR)/rose-interfaces-streams-releasable_writer.o \
	$(BUILDDIR)/rose-interfaces-streams-releasable_writer-client.o \
	$(BUILDDIR)/rose-interfaces-streams-stream.o \
	$(BUILDDIR)/rose-interfaces-streams-stream-client.o \
	$(BUILDDIR)/rose-interfaces-caps-bank_constructor.o \
	$(BUILDDIR)/rose-interfaces-caps-bank_constructor-client.o \
	$(BUILDDIR)/rose-interfaces-devices-network_device.o \
	$(BUILDDIR)/rose-interfaces-devices-network_device-client.o
LOG_READER_OBJECTS= \
	$(BUILDDIR)/rose-interfaces-checkpoints-log_reader.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-log_reader-client.o
RESTORE_OBJECTS= \
	$(BUILDDIR)/restore-checkpoints.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-memory_restore.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-memory_restore-client.o \
	$(BUILDDIR)/rose-interfaces-storage-region.o \
	$(BUILDDIR)/rose-interfaces-storage-region-client.o \
	$(BUILDDIR)/rose-interfaces-storage-region-client-conversions.o \
	$(BUILDDIR)/rose-interfaces-common-resource.o \
	$(BUILDDIR)/rose-interfaces-common-resource-client.o \
	$(BUILDDIR)/rose-interfaces-storage-region_access-client.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-storage_checkpoint.o \
	$(BUILDDIR)/rose-interfaces-checkpoints-storage_checkpoint-client.o

COMMON_OBJECTS= \
	$(BUILDDIR)/ada_rts.o \
	$(BUILDDIR)/restore-checkpoint_log.o \
	$(BUILDDIR)/restore-entries.o \
	$(BUILDDIR)/restore-heap.o \
	$(BUILDDIR)/restore-start.o \
	$(BUILDDIR)/restore.o \
	$(BUILDDIR)/rose.o \
	$(BUILDDIR)/rose-addresses.o \
	$(BUILDDIR)/rose-capabilities.o \
	$(BUILDDIR)/rose-checkpoints.o \
	$(BUILDDIR)/rose-console_io.o \
	$(BUILDDIR)/rose-interfaces.o \
	$(BUILDDIR)/rose-interfaces-processes-heap.o \
	$(BUILDDIR)/rose-interfaces-processes-heap-client.o \
	$(BUILDDIR)/rose-interfaces-streams-writer.o \
	$(BUILDDIR)/rose-interfaces-streams-writer-client.o \
	$(BUILDDIR)/rose-invocation.o \
	$(BUILDDIR)/rose-system_calls.o \
	$(BUILDDIR)/rose-system_calls-client.o \
	$(BUILDDIR)/rose-system_calls-server.o \
	$(BUILDDIR)/rose-objects.o \
	$(BUILDDIR)/rose-words.o \
	$(LOG_READER_OBJECTS) \
	$(RESTORE_OBJECTS) \
	$(READER_OBJECTS)

# restore is the boot disk's restore server, which has no installer, and
# restore-install the install media's (#373).

OBJECTS= \
	$(BUILDDIR)/b__restore-driver.o \
	$(BUILDDIR)/restore-driver.o \
	$(COMMON_OBJECTS)

INSTALL_OBJECTS= \
	$(BUILDDIR)/b__restore-install_driver.o \
	$(BUILDDIR)/restore-install_driver.o \
	$(BUILDDIR)/restore-ask.o \
	$(BUILDDIR)/restore-timer.o \
	$(BUILDDIR)/restore-command_line.o \
	$(BUILDDIR)/restore-boot_sets.o \
	$(BUILDDIR)/rose-devices.o \
	$(BUILDDIR)/rose-devices-port_io.o \
	$(BUILDDIR)/rose-interfaces-processes-signalled.o \
	$(BUILDDIR)/restore-boot_disk.o \
	$(BUILDDIR)/restore-installer.o \
	$(BUILDDIR)/rose-directories.o \
	$(DIRECTORY_OBJECTS) \
	$(FILE_OBJECTS) \
	$(FILE_SYSTEM_OBJECTS) \
	$(BLOCK_DEVICE_OBJECTS) \
	$(UPDATE_OBJECTS) \
	$(COMMON_OBJECTS)

all: restore $(RELOC)
	$(GCC) -Wl,-T$(ROOT)/projects/linker/boot-module.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/restore $(OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g
	$(GCC) -Wl,-T$(ROOT)/projects/linker/boot-module.ld  $(GCC_OPTS) -nostdlib -o ../../../build/$(ARCH)/modules/restore-install $(INSTALL_OBJECTS) ../../../build/$(ARCH)/kernel/obj/util.o -g

restore:
	mkdir -p build/obj
	mkdir -p build/bin
	gprbuild --RTS=$(KERNEL_RTS) $(GPRBUILD_CARGS)

$(RELOC): $(OBJECTS)
	$(GCC) -Wl,-r -nostdlib $(GCC_OPTS) -o $(RELOC) $(OBJECTS) -g

$(BUILDDIR)/ada_rts.o: ../../library/asm/$(ARCH)/ada_rts.s
	$(GCC) -c $(ARCH_CFLAGS) ../../library/asm/$(ARCH)/ada_rts.s -o $(BUILDDIR)/ada_rts.o
