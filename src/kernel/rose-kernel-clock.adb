with System.Machine_Code;

with Rose.Invocation;

with Rose.Boot.Console;
with Rose.Kernel.Heap;
with Rose.Kernel.Processes.Checkpoint_Waits;
with Rose.Kernel.Processes.Queue;

with Rose.Capabilities.Layout;

package body Rose.Kernel.Clock is

   use type Rose.Kernel.Processes.Process_Id;

   use Rose.Words;

   Ticks      : Word := 0;
   High_Ticks : Word := 0;
   --  The count is High_Ticks * 2**32 + Ticks. Two words, not a 64-bit
   --  type, so that the kernel needs no 64-bit arithmetic support.

   Stamp_Low  : Word := 0;
   Stamp_High : Word := 0;
   --  The time-stamp counter when the latest tick arrived, in halves.

   Remaining_Ticks : Word := 0;
   Timeout_Object  : Rose.Objects.Object_Id;
   Timeout_Cap     : Rose.Capabilities.Capability;

   Current_Allocated_Memory : Physical_Bytes := 0;
   Current_Available_Memory : Physical_Bytes := 0;
   Current_Dirty_Pages      : Natural := 0;
   Current_Store_Reads      : Natural := 0;

   -------------------
   -- Current_Ticks --
   -------------------

   function Current_Ticks return Rose.Words.Word is
   begin
      return Ticks;
   end Current_Ticks;

   ----------------------
   -- Current_Ticks_64 --
   ----------------------

   procedure Current_Ticks_64 (Low, High : out Rose.Words.Word) is
   begin

      --  The kernel runs with interrupts off (only the idle loop enables
      --  them), so a tick can't arrive between the two reads.

      Low  := Ticks;
      High := High_Ticks;
   end Current_Ticks_64;

   -----------------------
   -- Handle_Clock_Tick --
   -----------------------

   function Handle_Clock_Tick
     return Rose.Kernel.Interrupts.Interrupt_Handler_Status
   is
      Current_Pid : constant Rose.Kernel.Processes.Process_Id :=
                      Rose.Kernel.Processes.Current_Process_Id;
      Stamp_32_Low  : Word_32;
      Stamp_32_High : Word_32;
   begin
      System.Machine_Code.Asm
        ("rdtsc",
         Outputs  => (Word_32'Asm_Output ("=a", Stamp_32_Low),
                      Word_32'Asm_Output ("=d", Stamp_32_High)),
         Volatile => True);
      Stamp_Low  := Word (Stamp_32_Low);
      Stamp_High := Word (Stamp_32_High);

      Ticks := Ticks + 1;
      if Ticks = 0 then
         High_Ticks := High_Ticks + 1;
      end if;

      Rose.Kernel.Processes.Charge_Tick (Current_Pid);
      Rose.Kernel.Processes.Checkpoint_Waits.Tick;

      if Ticks mod 20 = 0 then
         declare
            Allocated   : Physical_Bytes;
            Available   : Physical_Bytes;
            Name        : String (1 .. 20);
            Name_Last   : Natural;
         begin
            Rose.Kernel.Heap.Get_Status (Allocated, Available);
            Rose.Kernel.Processes.Get_Process_Name
              (Current_Pid, Name, Name_Last);
            Rose.Boot.Console.Status_Line
              (Current_Process => Name (1 .. Name_Last),
               Current_Ticks   => Ticks,
               Page_Faults     => Rose.Kernel.Processes.Page_Fault_Count,
               Store_Reads     => Current_Store_Reads,
               Dirty_Pages     => Current_Dirty_Pages,
               Mem_Allocated   => Current_Allocated_Memory,
               Mem_Available   => Current_Available_Memory,
               Heap_Allocated  => Allocated,
               Heap_Available  => Available);
         end;
      end if;

      if Remaining_Ticks > 0 then
         Remaining_Ticks := Remaining_Ticks - 1;
         if Remaining_Ticks = 0 then
            declare
               use Rose.Invocation;
               Pid    : constant Rose.Kernel.Processes.Process_Id :=
                          Rose.Kernel.Processes.To_Process_Id
                            (Timeout_Object);
               Params : constant Rose.Invocation.Invocation_Record :=
                          Invocation_Record'
                            (Control        => Control_Word'
                               (Flags          =>
                                  (Send => True,
                                   others => False),
                                Last_Sent_Word => 0,
                                others         => <>),
                             Cap            => Timeout_Cap,
                             others         => <>);
               Layout : Rose.Capabilities.Layout.Capability_Layout;
            begin

               --  The timeout is dropped if its process has gone.

               if Pid /= Rose.Kernel.Processes.Null_Process_Id then
                  Rose.Kernel.Processes.Get_Cap (Pid, Timeout_Cap, Layout);

                  Rose.Kernel.Processes.Send_To_Endpoint
                    (From_Process_Id =>
                       Rose.Kernel.Processes.To_Process_Id (1),
                     To_Process_Id   => Pid,
                     Sender_Cap      => Params.Cap,
                     Endpoint        => Layout.Header.Endpoint,
                     Identifier      =>
                       Rose.Capabilities.Layout.Identifier_Of (Layout),
                     Params          => Params,
                     Kind            => Rose.Kernel.Processes.Timeout);
               end if;
            end;
         end if;
      end if;

      if Rose.Kernel.Processes.Use_Tick then
         Rose.Kernel.Processes.Set_Current_State
           (Current_Pid, Rose.Kernel.Processes.Ready);
         Rose.Kernel.Processes.Queue.Quantum_Finished (Current_Pid);
         return Rose.Kernel.Interrupts.Not_Finished;
      end if;

      return Rose.Kernel.Interrupts.Finished;
   end Handle_Clock_Tick;

   ------------------
   -- Read_Counter --
   ------------------

   function Read_Counter return Rose.Words.Word_64 is
      Low  : Word_32;
      High : Word_32;
   begin
      System.Machine_Code.Asm
        ("rdtsc",
         Outputs  => (Word_32'Asm_Output ("=a", Low),
                      Word_32'Asm_Output ("=d", High)),
         Volatile => True);
      return Rose.Words.Word_64 (High) * 2 ** 32 + Rose.Words.Word_64 (Low);
   end Read_Counter;

   -----------------
   -- Set_Timeout --
   -----------------

   procedure Set_Timeout
     (Timeout : Rose.Words.Word;
      Object  : Rose.Objects.Object_Id;
      Cap     : Rose.Capabilities.Capability)
   is
   begin
      Remaining_Ticks := Timeout;
      Timeout_Object  := Object;
      Timeout_Cap     := Cap;
   end Set_Timeout;

   --------------------
   -- Tick_Timestamp --
   --------------------

   procedure Tick_Timestamp (Low, High : out Rose.Words.Word) is
   begin
      Low  := Stamp_Low;
      High := Stamp_High;
   end Tick_Timestamp;

   ----------------
   -- Update_Mem --
   ----------------

   procedure Update_Mem
     (Allocated, Available : Rose.Addresses.Physical_Bytes;
      Dirty_Pages          : Natural;
      Store_Reads          : Natural)
   is
   begin
      Current_Available_Memory := Available;
      Current_Allocated_Memory := Allocated;
      Current_Dirty_Pages := Dirty_Pages;
      Current_Store_Reads := Store_Reads;
   end Update_Mem;

end Rose.Kernel.Clock;
