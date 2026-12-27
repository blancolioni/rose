with Rose.Capabilities;
with Rose.Kernel.Interrupts;
with Rose.Words;

package Rose.Kernel.Clock is

   function Handle_Clock_Tick
     return Rose.Kernel.Interrupts.Interrupt_Handler_Status;

   procedure Update_Mem
     (Allocated, Available : Rose.Addresses.Physical_Bytes;
      Dirty_Pages          : Natural;
      Store_Reads          : Natural);

   procedure Set_Timeout
     (Timeout : Rose.Words.Word;
      Object  : Rose.Objects.Object_Id;
      Cap     : Rose.Capabilities.Capability);

   function Current_Ticks return Rose.Words.Word;
   --  The low 32 bits of the tick count, which wrap after about 16 months.

   procedure Current_Ticks_64 (Low, High : out Rose.Words.Word);
   --  The tick count as two 32-bit halves. The count starts at zero at
   --  every boot, and the halves are read together.

   function Read_Counter return Rose.Words.Word_64;
   --  The processor's time-stamp counter now, for charging the cycles
   --  between switches to the process that ran (ADR 0081, section 4;
   --  #2363).

   procedure Tick_Timestamp (Low, High : out Rose.Words.Word);
   --  The processor's time-stamp counter when the latest tick arrived,
   --  as two 32-bit halves, or zero before the first tick. With two
   --  readings of it and the tick count, a reader finds the counter's
   --  rate, and with rdtsc, how far it is into the current tick (#1837).

end Rose.Kernel.Clock;
