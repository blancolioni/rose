with System;

with Rose.Addresses;                    use Rose.Addresses;
with Rose.Arch.Layout;
with Rose.Limits;
with Rose.Objects;

package Rose.Kernel is

   Max_Virtual_Pages     : constant := 2_000_000;

   Kernel_Object_Id    : constant Rose.Objects.Object_Id :=
                           16#0000_0000_0000_0001#;

   Process_Stack_Base            : constant := 16#D000_0000#;
   Process_Stack_Bound           : constant := 16#E000_0000#;
   Device_Window_Base            : constant := 16#E000_0000#;
   Device_Window_Bound           : constant := 16#EF00_0000#;
   --  Where a process maps a range of device memory (#582)
   Invocation_Buffer_Range_Base  : constant := 16#EF00_0000#;
   Invocation_Buffer_Range_Bound : constant := 16#F000_0000#;

   User_Virtual_Bound            : constant := 16#F000_0000#;
   --  A process's pages are below this, on every architecture: on i686
   --  the kernel starts here, and on x86_64 it is linked far above, but
   --  a process still fits in the low 4 GB (ADR 0069, decision 2). The
   --  kernel checks a buffer or an invocation record against this, not
   --  against where the kernel is (#189).

   function Kernel_Physical_Base return Rose.Addresses.Physical_Address;
   function Kernel_Physical_Bound return Rose.Addresses.Physical_Address;

   function Image_Physical_Address
     (Address : System.Address)
      return Rose.Addresses.Physical_Address;
   --  The physical address of Address, in the kernel's own image.

   System_Image_Start_Magic : constant :=
                                16#e668_f3c2_10fd_3de7#;

   System_Image_End_Magic : constant :=
                                16#5557_b148_c5b3_f35b#;

private

   Kernel_Base, Kernel_Bound : Rose.Addresses.Virtual_Address;

   pragma Export (C, Kernel_Base, "_kmem_base");
   pragma Export (C, Kernel_Bound, "_kmem_bound");

   --  Where the kernel is, on each architecture (ADR 0069, decision 2):
   --
   --  Kernel_Virtual_Base: boot.s maps physical memory from 0 here, and
   --  the kernel heap grows from it (Rose.Kernel.Heap). At most 4 GB.
   --
   --  Kernel_Image_Base: the kernel's code and data are linked here, at
   --  physical address 0 plus this.
   --
   --  Each architecture places them in Rose.Arch.Layout.

   Kernel_Virtual_Base : constant := Rose.Arch.Layout.Kernel_Virtual_Base;
   Kernel_Image_Base   : constant := Rose.Arch.Layout.Kernel_Image_Base;

   function Kernel_Physical_Base return Rose.Addresses.Physical_Address
   is (Physical_Address (Kernel_Base - Kernel_Image_Base));

   function Kernel_Physical_Bound return Rose.Addresses.Physical_Address
   is (Physical_Address (Kernel_Bound - Kernel_Image_Base));

   function Image_Physical_Address
     (Address : System.Address)
      return Rose.Addresses.Physical_Address
   is (Physical_Address (To_Virtual_Address (Address) - Kernel_Image_Base));

   Checkpoint_Active    : Boolean := False;
   Image_Write_Active   : Boolean := False;
   Current_Image_Object : Rose.Objects.Object_Id :=
                            Rose.Objects.Null_Object_Id;
   Image_Writer         : Rose.Objects.Object_Id :=
                            Rose.Objects.Null_Object_Id;

   System_Call_Entry        : Physical_Address;
   pragma Import (C, System_Call_Entry, "system_call_entry");
   Log_Checkpoint_Pages     : Boolean := False;
   Log_Invocation           : Boolean := False;
   Log_Reply                : Boolean := False;
   Log_Port_IO              : Boolean := False;
   Use_Serial_Port          : Boolean := True;
   Log_Cap_Copy             : Boolean := False;
   Log_Endpoint_Cap_Create  : Boolean := False;
   Log_Page_Faults          : Boolean := False;
   --  Log_Invocation, Log_Reply, Log_Port_IO and Log_Page_Faults are the
   --  command line's log-invocation, log-reply, log-port-io and
   --  log-page-faults. Each is a trace flag for every process, as
   --  Trace_Launch is (Rose.Trace_Flags; ADR 0083, section 1).
   Trace_Launch             : Boolean := False;
   --  Write trace events to the log: those that processes send through
   --  their trace caps, and the kernel's own events for commands
   --  (blancolioni/rose#197). Set by trace-launch on the command line.
   Check_Record_Cache       : Boolean := False;
   --  Check an invocation record's pages even when the record passed at
   --  the same address with no page table changed since, and panic if
   --  they no longer pass (#717). Set by check-record-cache on the
   --  command line.
   Poison_Invocations       : Boolean := False;
   --  Fill each data word, cap and buffer field of an invocation record
   --  that its flags and counts say wasn't sent, when the record comes
   --  into the kernel and when it goes out to a process, so that a
   --  reader that goes past what was sent gets garbage instead of an
   --  old value (#892). Set by poison-invocations on the command line.
   Reverse_Boot_Endpoints   : Boolean := False;
   --  Give each endpoint that a boot module registers the highest free
   --  index instead of the lowest, so that a restore finds the boot
   --  servers' endpoints moved, and maps the caps to them by endpoint id
   --  (ADR 0080, section 6). Set by reverse-boot-endpoints on the
   --  command line, which the menu entry that the tests boot passes.

   Trace_Object_Id : Rose.Objects.Object_Id := Rose.Objects.Null_Object_Id;

   Boot_Module_Pages : Natural :=
     18 + 4 + 8 + 8 + 4
     + 64 + 9 + 2 + 4
     + (Rose.Limits.Change_Table_Bytes + Rose.Limits.Page_Size - 1)
     / Rose.Limits.Page_Size
     + Rose.Limits.Page_Out_Batch_Pages + 1;
   --  Pages of kernel heap kept for boot modules, which are loaded before
   --  the memory server can add to the heap (#309): 18 for what they
   --  needed before the memory server's page table was sized from
   --  Rose.Limits.Max_Mapped_Pages (#591), 4 for the boot console's copy
   --  of its output (#654), 8
   --  for the memory server's Replacer and Replacement interfaces (#866),
   --  which took 3 of them,
   --  8 for its Process_Control interface (#99), whose table of instances
   --  takes 5, 4 for its index buffers and cache (#949), which take 2,
   --  64 for the boot servers' pools of instance caps, which replace a
   --  table for each interface (Rose.Server, #1090), 9 for the kernel's
   --  page tables that map the memory server's table of mapped pages,
   --  which it maps itself when it starts (Mem.Page_Table, #998), 2 for
   --  those that map its tables of processes and of index directories,
   --  which it maps itself too, a chunk at a time (#1466), 4 for init's
   --  table of library directories, which has room for 64 (#1504), and
   --  the pages of the memory server's table of changes and the window
   --  it pages out through (#974). Set by boot-module-pages on the
   --  command line.
   --
   --  Until #1466 the memory server's table of processes was in its
   --  image, and this kept 40 pages for every 64 of its entries.

end Rose.Kernel;
