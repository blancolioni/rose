--  The capabilities the kernel gives init, and the indices they have in
--  init's capability table (#115).  The kernel installs them when it
--  creates init, in this order, so that init never has to make a cap
--  from a layout.

package Rose.Init_Capabilities is

   pragma Pure (Rose.Init_Capabilities);

   Boot_Cap               : constant := 1;
   Reserve_Memory_Cap     : constant := 2;
   Region_Count_Cap       : constant := 3;
   Get_Region_Cap         : constant := 4;
   Create_Endpoint_Cap    : constant := 5;
   Rescind_Cap            : constant := 6;
   Delete_Cap             : constant := 7;
   Exit_Cap               : constant := 8;
   Page_On_Cap            : constant := 9;
   Write_System_Image_Cap : constant := 10;
   Create_Process_Cap     : constant := 11;
   Set_Timeout_Cap        : constant := 12;
   Get_Ticks_64_Cap       : constant := 13;
   Enter_Checkpoint_Cap   : constant := 14;
   Leave_Checkpoint_Cap   : constant := 15;
   Start_Log_Cap          : constant := 16;
   Trace_Cap              : constant := 17;
   Restore_Process_Cap    : constant := 18;
   Resume_Process_Cap     : constant := 19;
   Restore_Interrupt_Cap  : constant := 20;

   --  The root caps.  Each returns a cap with less authority than its
   --  own, and none of the caps they return can do the same.

   Ports_Cap              : constant := 21;
   --  Data: the endpoint (one of the port endpoints below), the size
   --  (one of the port sizes below), and the first and last port, which
   --  are in 0 .. 16#FFFF#.  Replies with a port cap.

   Interrupts_Cap         : constant := 22;
   --  Data: an interrupt vector in First_Device_Vector ..
   --  Last_Device_Vector.  Replies with a cap that installs a handler for
   --  it.

   Device_Pages_Cap       : constant := 23;
   --  Data: a physical page number.  Replies with a cap that maps that
   --  page at the same address, if the page is not RAM.

   Restart_Cap            : constant := 24;
   --  Restarts the machine (#413).

   Boot_Tags_Cap          : constant := 25;
   --  Data: a multiboot2 tag type.  Replies with a cap that reads the
   --  first tag of that type from the boot loader's information, into a
   --  writable buffer, and replies with the tag's size, or 0 (#582).

   Device_Ranges_Cap      : constant := 26;
   --  Data: the first physical page and the number of pages.  Replies
   --  with a cap that maps the range at an address in the device window
   --  that its holder chooses, if no page in it is RAM (#582).

   Derive_Cap             : constant := 27;
   --  Takes a capability, and replies with a copy of it that can be
   --  rescinded on its own, without rescinding the capability that it was
   --  made from or any other copy of that (ADR 0001, #116).

   Restore_Derivations_Cap : constant := 28;
   --  Sends the derivation records of a checkpoint to the kernel, before
   --  the restore server restores a process (ADR 0001).

   Create_Signal_Cap      : constant := 29;
   --  Makes a signal cap for one of the caller's own bits (ADR 0006,
   --  #708).  Init grants it to any program that asks for
   --  create-signal, as it grants create-endpoint.

   --  Replacing a running process (ADR 0032, #862): hold the calls to a
   --  process, release them, swap two processes' object ids and
   --  endpoints, and ask what a process is doing. See
   --  Rose.Kernel.Capabilities.Kernel_Caps. Init runs the swap test with
   --  them, and they are for mem's Replace_Process (#866).

   Hold_Calls_Cap         : constant := 30;
   Release_Calls_Cap      : constant := 31;
   Swap_Processes_Cap     : constant := 32;
   Process_State_Cap      : constant := 33;

   Restored_Endpoint_Cap  : constant := 34;
   --  Makes an endpoint cap to a restored process (#829).  Only the
   --  install media's restore server has it, for the update boot.

   Checkpoint_Hold_Cap    : constant := 35;
   --  Holds the calls to a process until the checkpoint ends, so that the
   --  checkpoint server takes the store's part and mem's as one snapshot
   --  (#1061).  Only the checkpoint server has it.

   Kernel_Log_Cap         : constant := 36;
   --  Writes text to the kernel's log (serial), whether or not tracing is
   --  on.  Mem has it, for messages it can't send to the console (#997).

   Free_Caps_Cap          : constant := 37;
   --  Tells the caller how many caps it can still create. Mem has it, and
   --  refuses a launch when it has few left (#1131).

   Add_Copy_Frames_Cap    : constant := 38;
   Copy_Saved_Page_Cap    : constant := 39;
   End_Page_Copies_Cap    : constant := 40;
   --  Copying pages written during a checkpoint (ADR 0030). Mem has them:
   --  it gives the kernel frames for copies, saves pages through the
   --  kernel, and ends the copying when it has saved them.

   Device_Identity_Ranges_Cap : constant := 41;
   --  Data: the first physical page and the number of pages, all in the
   --  first megabyte.  Replies with a cap that maps the range at its own
   --  addresses, if no page in it is RAM: DMA pages for the process that
   --  owns a device, which tells the device their physical addresses
   --  (#291).

   Next_Pending_Fault_Cap : constant := 42;
   --  Takes the next page fault that waits for mem. Mem has it, and serves
   --  faults between the pages it saves in a checkpoint (ADR 0030, section
   --  7, as amended by #1336).

   Process_Readings_Cap   : constant := 43;
   --  Reads the kernel's process table (Rose.Process_Readings): init
   --  gives it to the observe server (ADR 0054).

   Process_Caps_Cap       : constant := 44;
   --  Reads the caps that a process holds (Rose.Cap_Readings): init gives
   --  it to the observe server (ADR 0054, section 3; #1266).

   Handle_Signal_Cap      : constant := 45;
   --  Says which named signals the caller handles (Rose.Signals, ADR
   --  0006, section 2; #1075). Init grants it to any program that asks
   --  for handle-signal, as it grants create-signal.

   Restore_Boot_Endpoints_Cap : constant := 46;
   --  Sends the boot servers' endpoints from a checkpoint to the kernel,
   --  before the restore server restores a process, so that the kernel
   --  maps the processes' caps to them by endpoint id (ADR 0080).

   Install_Image_Cap      : constant := 47;
   --  Replies with the number of pages in the install media's image,
   --  which GRUB loaded as the boot module install-image for an install
   --  from a USB stick (#1773), and if there is one, with a cap that maps
   --  them read-only, cached, in the device window: data words 0, 1 and 2
   --  are an address in the window, the first page to map, counting from
   --  the image's first, and the number of pages. A page that was mapped
   --  at an address is unmapped first, so the holder can move a window
   --  over the image. Sent no words, the cap replies with the number of
   --  pages. Init gives the cap to the ramdisk boot module.

   Account_Service_Cap    : constant := 48;
   --  Makes an account (Rose.Account_Readings; ADR 0081, section 5):
   --  init gives it to the supervisor as Processes.Accounting_Service,
   --  which passes it to petal (#2365).

   Process_Trace_Cap      : constant := 49;
   --  Sets and reads a process's trace flags (Rose.Trace_Flags; ADR
   --  0083, section 2; #2426), for the observe server, which serves
   --  tracers (#2428).

   Last_Cap               : constant := 49;

   Derive_Ports_Endpoint     : constant := 5;
   Derive_Interrupt_Endpoint : constant := 2;
   Device_Page_Endpoint      : constant := 4;
   Device_Range_Endpoint     : constant := 5;
   Device_Identity_Range_Endpoint : constant := 6;
   Install_Image_Endpoint    : constant := 7;

   Device_Range_Uncached     : constant := 1;
   --  The flag in data word 2 of a call to Device_Ranges_Cap that makes
   --  the range uncached, for a PCI device's memory BAR (#1776)

   Port_Out_Endpoint       : constant := 1;
   Port_In_Endpoint        : constant := 2;
   Port_Out_Range_Endpoint : constant := 3;
   Port_In_Range_Endpoint  : constant := 4;

   Port_Size_8  : constant := 0;
   Port_Size_16 : constant := 1;
   Port_Size_32 : constant := 2;

   Port_Block_Bytes : constant := 4096;
   --  The most bytes that a 16-bit port-in or port-out cap moves for one
   --  invocation with a buffer, with rep insw or rep outsw. Interrupts
   --  are off while it does (#205).

   First_Device_Vector : constant := 32;
   Last_Device_Vector  : constant := 47;

end Rose.Init_Capabilities;
