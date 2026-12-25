with Rose.Capabilities;

package Restore is

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 1;
   Get_Cap_From_Set    : constant Rose.Capabilities.Capability := 2;

   --  The caps init gives the restore server, in this order (see
   --  Restore.Start.Get_Caps).

   Console_Cap         : Rose.Capabilities.Capability;
   Swap_Cap            : Rose.Capabilities.Capability;
   Log_Cap             : Rose.Capabilities.Capability;
   Add_Storage_Cap     : Rose.Capabilities.Capability;
   Init_Cap            : Rose.Capabilities.Capability;
   --  Init's install endpoint.  restore-install sends it each program to
   --  install, and both restore servers send it their last message.
   Add_Log_Device_Cap  : Rose.Capabilities.Capability;
   Log_Reader_Cap      : Rose.Capabilities.Capability;

   --  For restoring a checkpoint (Restore.Checkpoints).
   Restore_Process_Cap   : Rose.Capabilities.Capability;
   Resume_Process_Cap    : Rose.Capabilities.Capability;
   Restore_Interrupt_Cap : Rose.Capabilities.Capability;
   Store_Restore_Cap     : Rose.Capabilities.Capability;
   Memory_Restore_Cap    : Rose.Capabilities.Capability;
   Restore_Derivations_Cap : Rose.Capabilities.Capability;
   Restore_Boot_Endpoints_Cap : Rose.Capabilities.Capability;

   Exit_Cap            : Rose.Capabilities.Capability;
   --  The kernel's exit cap: restore exits when it has finished, so that
   --  its caps go with it (#451).

   Processes_Ended_Cap : Rose.Capabilities.Capability;
   --  Mem's Processes_Ended: the restored store may have processes
   --  queued to end, and mem ends them before any process runs (#1174).

   Heap_Cap            : Rose.Capabilities.Capability;
   --  Mem's Heap interface for the restore server (Restore.Heap, #1467).

   --  Only restore-install has these (Restore.Install_Driver).
   Install_Media_Cap   : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Log_Reset_Cap       : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   MBR_Cap             : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   BIOS_Boot_Cap       : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Boot_Partition_Cap  : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   --  Block devices for block 0 and the two boot partitions, for writing
   --  the boot loader (Restore.Boot_Disk).

   Timer_Cap           : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Keyboard_Status_Cap : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   Keyboard_Data_Cap   : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   --  The timer, and the keyboard controller's status and data ports,
   --  for asking the person installing (Restore.Ask, #836).
   Command_Line_Cap    : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
   --  Reads the kernel's command line, the boot loader's tag 1, which
   --  has erase-hd0 for the install media's erasing entry.
   Restored_Endpoint_Cap : Rose.Capabilities.Capability :=
                             Rose.Capabilities.Null_Capability;
   --  Makes an endpoint cap to a restored process, so that the update
   --  boot can call the restored exec and command registry (#829).
   Replacer_Cap          : Rose.Capabilities.Capability :=
                             Rose.Capabilities.Null_Capability;
   --  Mem's Replacer, with which the update boot replaces the restored
   --  Replaceable servers (#830).
   Create_Signal_Cap     : Rose.Capabilities.Capability :=
                             Rose.Capabilities.Null_Capability;
   --  Makes the signal cap that the timer invokes (Restore.Ask, #1073).

end Restore;
