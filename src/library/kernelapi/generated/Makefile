ROOT=../../../..
include $(ROOT)/mk/common.mk

IDL=caps-cap storage-block_array files-file_system files-directory common-tree files-fixed_directory \
    files-file files-timestamped core-units streams-readable common-transactional files-transactional_writable_file \
    files-writable_directory files-writable_file users-user \
    files-linking_directory files-protecting_directory \
    common-resource streams-releasable_reader \
    streams-releasable_writer streams-seekable_reader streams-reader \
    streams-writer streams-stream streams-seekable storage-store \
    checkpoints-storage_checkpoint storage-dependent storage-bank \
    storage-process_banks checkpoints-state devices-ata \
    storage-partitions storage-partition_setup \
    devices-interrupt_handler processes-launch processes-exec \
    storage-region storage-region_access processes-executable \
    processes-starting_process \
    processes-memory \
    checkpoints-memory_restore processes-process processes-segment \
    processes-server processes-process_control time-timeout \
    time-timer caps-constructor caps-bank_constructor \
    caps-cap_set caps-releasable_cap_set screens-terminal \
    devices-event_source devices-event_listener devices-pci_bus \
    devices-pci_device devices-network_device commands-lookup \
    commands-map processes-heap processes-heap_growth caps-receiver \
    common-named \
    processes-kernel_process checkpoints-kernel_log \
    checkpoints-log_reader checkpoints-page_log commands-command_endpoint \
    processes-restorable processes-signalled streams-output_redirect \
    users-auth users-auth_admin checkpoints-checkpointer time-clock \
    time-clock_admin users-rights users-rights_admin screens-surface \
    screens-supervisor screens-lockable_terminal screens-console_lock \
    screens-session_lock screens-surface_console \
    processes-replacer processes-replacement processes-saveable \
    processes-replaceable files-kind_table files-kind_registry \
    files-viewing_kind_table files-viewing_kind_registry \
    records-sequence files-kinded_directory files-kinded_writable_directory \
    archives-archive \
    archives-zip_archive processes-memory_observer storage-store_observer \
    checkpoints-log_observer entropy-sink entropy-source entropy-timings \
    processes-system_statistics processes-observer processes-observing \
    processes-tracer \
    processes-record_swapper time-zone time-zones time-zones_admin \
    packages-installed \
    packages-maintenance packages-user_layers

# Declarations for commands (ADR 0002): the roles they inherit, and the
# package of the core commands. They are checked with the interfaces, but
# nothing is generated for them here; each command generates its own units.

COMMANDS=rose-core streams-standard_input streams-standard_output \
    streams-standard_error streams-standard_io caps-create_endpoint \
    caps-delete_cap caps-rescind_cap commands-find_command \
    screens-console time-timer_service time-clock_service \
    time-clock_admin_service users-rights_service \
    users-rights_admin_service storage-storage_service \
    caps-create_signal caps-handle_signal screens-screen_service \
    caps-cap_set_service \
    processes-replace_process files-system_directory files-package_state \
    files-package_library core-tests_library language-raven_library \
    language-leander_library files-previous_package_state \
    packages-system_packages_service packages-user_packages \
    time-zone_service time-zones_service time-zones_admin_service

SOURCES=$(IDL:%=../../../../interfaces/%.idl)
COMMAND_SOURCES=$(COMMANDS:%=../../../../interfaces/%.idl)

# Every interface in the tree, including those that only programs built
# with the userland run-time system compile, and retired ones: the table
# of their members, for restore (ADR 0075, section 2; #2022, #2023).
TREE_SOURCES=$(wildcard ../../../../interfaces/*.idl)

all: check $(IDL) rose-interfaces-member_table.ads

# Check the interfaces together before generating any of them: endpoint
# ids, file names, missing interfaces, and .idl files that this list
# leaves out. Endpoint ids are derived from the source, so there is no
# table of them.

check:
	$(IDLE) --check $(SOURCES) $(COMMAND_SOURCES)

clean:
	rm -f *.ad[bs]

# The idle program itself, so that a new idle generates every interface
# again: what it generates can change when no .idl file has (#1170). It is
# empty if IDLE isn't found, which check reports.
IDLE_PROGRAM := $(shell command -v $(IDLE) 2>/dev/null)

# Every interface depends on all of them, since a parent can change.
rose-interfaces-%.ads: ../../../../interfaces/%.idl $(SOURCES) $(IDLE_PROGRAM)
	$(IDLE) --target kernel -o . $<

$(IDL): %: rose-interfaces-%.ads

rose-interfaces-member_table.ads: $(TREE_SOURCES) $(IDLE_PROGRAM)
	$(IDLE) --member-table -I ../../../../interfaces -o . $(TREE_SOURCES)

.PHONY: all check clean
