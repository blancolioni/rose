with Rose.Capabilities.Standard;
with Rose.Heap_Blocks;
with Rose.Interfaces.Processes.Heap;
with Rose.Interfaces.Processes.Process;
with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls;
with Rose.Words;

package body Rose.CRTL is

   use System.Storage_Elements;
   use type System.Address;

   --  The heap is the process's resizable heap segment, which elf adds
   --  (#358). Rose.Heap_Blocks keeps its blocks (#1561), and grows it with
   --  the Heap interface's Request_New_Bound. The first allocation gets the
   --  Heap interface from the process's own Process interface, which a
   --  process that exec starts has as cap 1.

   Heap_Started      : Boolean := False;
   Have_Heap         : Boolean := False;
   Current_Bound_Cap : Rose.Capabilities.Capability := 0;
   Request_Bound_Cap : Rose.Capabilities.Capability := 0;

   procedure Start_Heap;
   --  Get the caps of the Heap interface, and start the blocks at the
   --  heap's current top. Have_Heap is False if there is no heap.

   function Current_Bound return System.Address;
   --  The top of the heap segment, from the Heap interface.

   function Grow_Heap (Wanted : System.Address) return System.Address;
   --  Ask the Heap interface to move the top of the heap segment to the
   --  page boundary at or above Wanted, and return where the top is now.

   package Blocks is new Rose.Heap_Blocks (Grow => Grow_Heap);

   Exception_Tracebacks : Integer := 0;
   pragma Export (C, Exception_Tracebacks, "__gl_exception_tracebacks");

   WC_Encoding : Character := ' ';
   pragma Export (C, WC_Encoding, "__gl_wc_encoding");

   Xdr_Stream : Integer := 0;
   pragma Export (C, Xdr_Stream, "__gl_xdr_stream");
   --  Zero: stream attributes use GNAT's native representation rather
   --  than XDR (#360).

   --  The binder sets the following globals, and calls the operations
   --  below at the start and end of the program, since the run-time system
   --  does not suppress the standard library (#359). There is no tasking
   --  or interrupt handling to set up, so nothing uses the values, and the
   --  operations do nothing.

   Main_Priority : Integer := -1;
   pragma Export (C, Main_Priority, "__gl_main_priority");

   Time_Slice_Value : Integer := -1;
   pragma Export (C, Time_Slice_Value, "__gl_time_slice_val");

   Locking_Policy : Character := ' ';
   pragma Export (C, Locking_Policy, "__gl_locking_policy");

   Queuing_Policy : Character := ' ';
   pragma Export (C, Queuing_Policy, "__gl_queuing_policy");

   Task_Dispatching_Policy : Character := ' ';
   pragma Export (C, Task_Dispatching_Policy, "__gl_task_dispatching_policy");

   Priority_Specific_Dispatching : System.Address := System.Null_Address;
   pragma Export (C, Priority_Specific_Dispatching,
                  "__gl_priority_specific_dispatching");

   Num_Specific_Dispatching : Integer := 0;
   pragma Export (C, Num_Specific_Dispatching,
                  "__gl_num_specific_dispatching");

   Main_CPU : Integer := -1;
   pragma Export (C, Main_CPU, "__gl_main_cpu");

   Interrupt_States : System.Address := System.Null_Address;
   pragma Export (C, Interrupt_States, "__gl_interrupt_states");

   Num_Interrupt_States : Integer := 0;
   pragma Export (C, Num_Interrupt_States, "__gl_num_interrupt_states");

   Unreserve_All_Interrupts : Integer := 0;
   pragma Export (C, Unreserve_All_Interrupts,
                  "__gl_unreserve_all_interrupts");

   Detect_Blocking : Integer := 0;
   pragma Export (C, Detect_Blocking, "__gl_detect_blocking");

   Default_Stack_Size : Integer := -1;
   pragma Export (C, Default_Stack_Size, "__gl_default_stack_size");

   procedure Gnat_Initialize (Addr : System.Address) is null;
   pragma Export (C, Gnat_Initialize, "__gnat_initialize");

   procedure Gnat_Finalize is null;
   pragma Export (C, Gnat_Finalize, "__gnat_finalize");

   procedure Runtime_Initialize (Install_Handler : Integer) is null;
   pragma Export (C, Runtime_Initialize, "__gnat_runtime_initialize");

   procedure Runtime_Finalize is null;
   pragma Export (C, Runtime_Finalize, "__gnat_runtime_finalize");

   function Get_Executable_Load_Address return System.Address
   is (System.Null_Address);

   pragma Export (C, Get_Executable_Load_Address,
                  "__gnat_get_executable_load_address");

   function Backtrace
     (Traceback   : System.Address;
      Len         : Integer;
      Exclude_Min : System.Address;
      Exclude_Max : System.Address;
      Skip_Frames : Integer)
      return        Integer;
   pragma Export (C, Backtrace, "__gnat_backtrace");

   --------------
   -- Allocate --
   --------------

   function Allocate
     (Size : System.Storage_Elements.Storage_Count)
     return System.Address
   is
   begin
      if not Heap_Started then
         Start_Heap;
      end if;

      if not Have_Heap then
         return System.Null_Address;
      end if;

      return Blocks.Allocate (Size);
   end Allocate;

   -------------------
   -- Current_Bound --
   -------------------

   function Current_Bound return System.Address is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Current_Bound_Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         return System.Null_Address;
      end if;
      return To_Address
        (Integer_Address (Rose.System_Calls.Get_Word_32 (Params, 0))
         * Rose.Limits.Page_Size);
   end Current_Bound;

   ----------------
   -- Deallocate --
   ----------------

   procedure Deallocate
     (Ptr : System.Address)
   is
   begin
      Blocks.Deallocate (Ptr);
   end Deallocate;

   ---------------
   -- Grow_Heap --
   ---------------

   function Grow_Heap (Wanted : System.Address) return System.Address is
      Page_Size : constant Integer_Address := Rose.Limits.Page_Size;
      Params    : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Request_Bound_Cap);
      Rose.System_Calls.Send_Word
        (Params,
         Rose.Words.Word ((To_Integer (Wanted) + Page_Size - 1) / Page_Size));
      Rose.System_Calls.Invoke_Capability (Params);
      return Current_Bound;
   end Grow_Heap;

   ----------------
   -- Start_Heap --
   ----------------

   procedure Start_Heap is
      use type Rose.Capabilities.Capability;
      Params    : aliased Rose.Invocation.Invocation_Record;
      Heap_Cap  : Rose.Capabilities.Capability;
      Heap_Caps : Rose.Capabilities.Capability_Array
                    (1 .. Rose.Interfaces.Processes.Heap.Subprogram_Count);
   begin
      Heap_Started := True;

      Rose.System_Calls.Initialize_Send
        (Params,
         Rose.System_Calls.Get_Interface_Cap
           (Rose.Capabilities.Standard.Process_Interface_Cap,
            Rose.Interfaces.Processes.Process.Heap_Interface_Index));
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         return;
      end if;
      Heap_Cap := Params.Caps (0);

      Rose.System_Calls.Get_Interface_Caps (Heap_Cap, Heap_Caps);
      if Heap_Caps (1) = Rose.Capabilities.Null_Capability then
         return;
      end if;
      Current_Bound_Cap :=
        Heap_Caps (Rose.Interfaces.Processes.Heap.Current_Bound_Index + 1);
      Request_Bound_Cap :=
        Heap_Caps (Rose.Interfaces.Processes.Heap.Request_New_Bound_Index + 1);

      declare
         Base : constant System.Address := Current_Bound;
      begin
         Have_Heap := Base /= System.Null_Address;
         if Have_Heap then
            Blocks.Start (Base);
         end if;
      end;
   end Start_Heap;

   procedure Put_Char_Stderr
     (Ch : Character);

   pragma Export (C, Put_Char_Stderr, "put_char_stderr");

   procedure Put_Char_Stderr
     (Ch : Character)
   is null;

   function Reallocate
     (Ptr  : System.Address;
      Size : System.Storage_Elements.Storage_Count)
     return System.Address
   is
   begin
      if not Heap_Started then
         Start_Heap;
      end if;

      if not Have_Heap then
         return System.Null_Address;
      end if;

      return Blocks.Reallocate (Ptr, Size);
   end Reallocate;

   procedure Unhandled_Terminate;
--  pragma No_Return (Unhandled_Terminate);
   pragma Export (C, Unhandled_Terminate, "__gnat_unhandled_terminate");

   Gnat_Argv : System.Address;
   pragma Export (C, Gnat_Argv, "gnat_argv");

   procedure Fill_Arg (A : System.Address; Arg_Num : Integer);
   pragma Export (C, Fill_Arg, "__gnat_fill_arg");

   function Len_Arg (Arg_Num : Integer) return Integer;
   pragma Export (C, Len_Arg, "__gnat_len_arg");

   procedure Unhandled_Terminate is
      procedure Exit_Process (Status : Integer);
      pragma Import (C, Exit_Process, "exit");
      pragma No_Return (Exit_Process);
   begin
      Exit_Process (1);
   end Unhandled_Terminate;

   function Backtrace
     (Traceback   : System.Address;
      Len         : Integer;
      Exclude_Min : System.Address;
      Exclude_Max : System.Address;
      Skip_Frames : Integer)
     return        Integer
   is
      pragma Unreferenced
        (Traceback, Len, Exclude_Min, Exclude_Max, Skip_Frames);
   begin
      return 0;
   end Backtrace;

   procedure Fill_Arg (A : System.Address; Arg_Num : Integer)
   is null;

   function Len_Arg (Arg_Num : Integer) return Integer is
      pragma Unreferenced (Arg_Num);
   begin
      return 0;
   end Len_Arg;

end Rose.CRTL;
