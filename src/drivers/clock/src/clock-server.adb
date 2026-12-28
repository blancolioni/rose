with Interfaces;
with System.Machine_Code;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Time.Clock_Admin.Server;
with Rose.Interfaces.Time.Clock_Sync.Server;
with Rose.Interfaces.Processes.Restorable.Server;

with Clock.Calendar;
with Clock.RTC;
with Clock.Sync_Rules;

package body Clock.Server is

   use Rose.Words;

   --  One object serves Clock_Admin and Clock_Sync, and Clock as their
   --  ancestor, and takes the restore notice (ADR 0004). Its state is
   --  the package's, so that a checkpoint holds it with the process's
   --  memory.

   type Clock_Object is
     new Rose.Interfaces.Time.Clock_Admin.Server.Clock_Admin_Interface
     and Rose.Interfaces.Time.Clock_Sync.Server.Clock_Sync_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Clock_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability;

   overriding function Clock_Admin_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability;

   overriding function Clock_Sync_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability;

   overriding function Monotonic
     (Item : in out Clock_Object)
      return Rose.Words.Word_64;

   overriding function Realtime
     (Item : in out Clock_Object)
      return Rose.Words.Word_64;

   overriding function Realtime_Is_Trusted
     (Item : in out Clock_Object)
      return Boolean;

   overriding function Cycles_To_Nanoseconds
     (Item   : in out Clock_Object;
      Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64;

   overriding procedure Set_Realtime
     (Item        : in out Clock_Object;
      Nanoseconds : Rose.Words.Word_64);

   overriding procedure Correct_Realtime
     (Item   : in out Clock_Object;
      Offset : Rose.Interfaces.Core.Units.Duration);

   overriding procedure Restored (Item : in out Clock_Object);

   Context   : aliased Rose.Server.Server_Context;
   The_Clock : aliased Clock_Object;

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  For the calls with buffers that the handover makes.

   Format : constant Word_32 := 2;
   --  The version of this server's part of the state (#1094). Version 2
   --  added Clock_Sync's identifier and the restore floor (#1883). A
   --  version 1 state has neither: the clock had no Clock_Sync, and its
   --  floor is 0.

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the clock with the identifiers
   --  below, which are the old version's, and Start_Server doesn't read
   --  the RTC again.

   Clock_Admin_Id : Rose.Objects.Capability_Identifier := 0;
   Clock_Sync_Id  : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id  : Rose.Objects.Capability_Identifier := 0;

   Tick_Nanoseconds : constant Word_64 := 10_000_150;
   --  The PIT's divisor is 11932, so a tick is 11932 / 1193181.8 s.
   --  Counting 10 ms would lose 15 parts per million.

   Second           : constant Word_64 := 1_000_000_000;

   Edge_Timeout     : constant Word_64 := 150;
   --  Ticks that the RTC has to change its second in, if it is running.

   --  Monotonic = Base_Mono + (ticks - Base_Ticks) * Tick_Nanoseconds
   --  + the time since the latest tick, and Realtime = Monotonic +
   --  Realtime_Offset. Last_Mono and Last_Real are the latest readings
   --  returned, which a restore carries on from.

   Base_Ticks      : Word_64 := 0;
   Base_Mono       : Word_64 := 0;
   Realtime_Offset : Word_64 := 0;
   Last_Mono       : Word_64 := 0;
   Last_Real       : Word_64 := 0;
   Trusted         : Boolean := False;

   Floor : Word_64 := 0;
   --  Last_Real when the clock was last restored, or 0 if it hasn't
   --  been: the earliest time that Correct_Realtime can set (ADR 0072,
   --  section 4). Only Set_Realtime goes below it.

   function Ticks return Word_64;
   --  The kernel's tick count since this boot.

   --  The time since the latest tick comes from the processor's
   --  time-stamp counter (#1837). The kernel gives the counter's value
   --  when each tick arrived, and the clock finds its rate from two of
   --  them at least Calibration_Span ticks apart, again every
   --  Recalibration_Span ticks. The counter starts again at a boot, so a
   --  restore starts the calibration again, and until it is done the
   --  readings are whole ticks, as they were before.

   Calibration_Span   : constant Word_64 := 50;
   Recalibration_Span : constant Word_64 := 1_000;

   First_Tick    : Word_64 := 0;
   First_Stamp   : Word_64 := 0;
   --  The first reading of this boot with a counter value, or a
   --  First_Stamp of 0 if there is none yet.

   Cycles_Per_Tick : Word_64 := 0;
   Scale           : Word_64 := 0;
   Scaled_At       : Word_64 := 0;
   --  The counter's cycles in a tick, and nanoseconds per cycle times
   --  2 ** 32, found at the tick Scaled_At, or 0 if they haven't been.

   procedure Read_Ticks (Ticks, Stamp : out Word_64);
   --  The kernel's tick count, and the counter's value when the latest
   --  tick arrived, or 0 before the first.

   function Read_Counter return Word_64;
   --  The time-stamp counter now.

   procedure Calibrate (Ticks, Stamp : Word_64);
   --  Note a reading, and find the counter's rate if it is time to.

   function Since_Tick (Stamp, Now : Word_64) return Word_64;
   --  Nanoseconds since the tick that arrived at the counter's value
   --  Stamp, if the counter is now Now: less than a tick, and 0 if the
   --  clock hasn't found the counter's rate.

   function Quotient (Value, Divisor : Word_64) return Word_64
     with Pre => Divisor /= 0;
   --  Value / Divisor, without a 64-bit division.

   function Raw_Monotonic return Word_64;
   --  Monotonic, without recording it in Last_Mono.

   procedure Find_Second_Edge
     (Real  : out Word_64;
      Mono  : out Word_64;
      Valid : out Boolean);
   --  Wait until the RTC changes its second. Real is the RTC's time at
   --  that moment, and Mono is the monotonic time. If the RTC is not
   --  valid, or isn't running, Valid is False, and Real and Mono are as
   --  good as there is.

   procedure Divide
     (Value     : Word_64;
      Quotient  : out Word_64;
      Remainder : out Word_64);
   --  Divide by a billion. Without a 64-bit division, which the run-time
   --  system doesn't have.

   procedure Initialize;
   --  The first start: there is no earlier time to continue from.

   procedure Set_Time (Mono : Word_64; Real : Word_64);
   --  Make the real time Real at the monotonic time Mono, which is now or
   --  just before, write it to the RTC at its next whole second, and
   --  trust it. Raises Constraint_Error, changing nothing, if the RTC
   --  can't hold it.

   ---------------
   -- Calibrate --
   ---------------

   procedure Calibrate (Ticks, Stamp : Word_64) is
   begin
      if Stamp = 0 then
         return;
      elsif First_Stamp = 0
        or else Ticks < First_Tick
        or else Stamp < First_Stamp
      then
         First_Tick := Ticks;
         First_Stamp := Stamp;
         Cycles_Per_Tick := 0;
         Scale := 0;
      elsif Ticks - First_Tick >= Calibration_Span
        and then (Scale = 0 or else Ticks - Scaled_At >= Recalibration_Span)
      then
         declare
            Cycles : constant Word_64 :=
              Quotient (Stamp - First_Stamp, Ticks - First_Tick);
         begin
            if Cycles > 0 then
               Cycles_Per_Tick := Cycles;
               Scale := Quotient (Tick_Nanoseconds * 2 ** 32, Cycles);
               Scaled_At := Ticks;
            end if;
         end;
      end if;
   end Calibrate;

   ---------------------
   -- Clock_Admin_Cap --
   ---------------------

   overriding function Clock_Admin_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Time.Clock_Admin.Server.Cap_Of (Context, Item));

   ---------------
   -- Clock_Cap --
   ---------------

   overriding function Clock_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Time.Clock_Admin.Server.Cap_Of
         (Context, Item, Rose.Interfaces.Time.Clock_Admin.Clock_Interface));

   --------------------
   -- Clock_Sync_Cap --
   --------------------

   overriding function Clock_Sync_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Time.Clock_Sync.Server.Cap_Of (Context, Item));

   ----------------------
   -- Correct_Realtime --
   ----------------------

   overriding procedure Correct_Realtime
     (Item   : in out Clock_Object;
      Offset : Rose.Interfaces.Core.Units.Duration)
   is
      pragma Unreferenced (Item);
      Mono     : constant Word_64 := Raw_Monotonic;
      Target   : Word_64;
      Accepted : Boolean;
   begin

      --  The offset is from the clock as it reads now, so that the time
      --  the call took to get here isn't an error.

      Clock.Sync_Rules.Check
        (Current  => Mono + Realtime_Offset,
         Offset   => Interfaces.Integer_64 (Offset),
         Floor    => Floor,
         Trusted  => Trusted,
         Target   => Target,
         Accepted => Accepted);

      if not Accepted then
         raise Constraint_Error with "clock: correction refused";
      end if;

      Set_Time (Mono, Target);
   end Correct_Realtime;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability;
      Sync            : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command's only role is Cap_Set_Service: its own caps are
      --  install caps, in the slots that clock.driver puts them in, which
      --  an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      if Taken_Over then
         Rose.Interfaces.Time.Clock_Admin.Server.Attach
           (Context, The_Clock'Access, Clock_Admin_Id);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Context, The_Clock'Access, Restorable_Id);
      else
         Rose.Interfaces.Time.Clock_Admin.Server
           .Publish (Context, The_Clock'Access);
         Rose.Interfaces.Processes.Restorable.Server
           .Attach (Context, The_Clock'Access);
      end if;

      --  A version that took over from one without Clock_Sync (format 1)
      --  has no identifier for it, and attaches it afresh.

      Rose.Interfaces.Time.Clock_Sync.Server.Attach
        (Context, The_Clock'Access, Clock_Sync_Id);

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Admin :=
        Rose.Interfaces.Time.Clock_Admin.Server.Cap_Of (Context, The_Clock);
      Control := Rose.Replacement.Replaceable_Cap;
      Sync :=
        Rose.Interfaces.Time.Clock_Sync.Server.Cap_Of (Context, The_Clock);
   end Create_Server;

   ---------------------------
   -- Cycles_To_Nanoseconds --
   ---------------------------

   overriding function Cycles_To_Nanoseconds
     (Item   : in out Clock_Object;
      Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Item);
      High : constant Word_64 := Cycles / 2 ** 32;
      Low  : constant Word_64 := Cycles mod 2 ** 32;
   begin

      --  Scale is nanoseconds a cycle times 2 ** 32, more than 2 ** 32
      --  for a counter slower than 1 GHz. Each is split at 2 ** 32, so
      --  that no product of the parts overflows.

      return High * Scale + Low * (Scale / 2 ** 32)
        + (Low * (Scale mod 2 ** 32)) / 2 ** 32;
   end Cycles_To_Nanoseconds;

   ------------
   -- Divide --
   ------------

   procedure Divide
     (Value     : Word_64;
      Quotient  : out Word_64;
      Remainder : out Word_64)
   is
      Mask : Word_64 := 2 ** 63;
   begin
      Quotient := 0;
      Remainder := 0;
      while Mask /= 0 loop
         Remainder := Remainder * 2 + (if (Value and Mask) /= 0 then 1 else 0);
         Quotient := Quotient * 2;
         if Remainder >= Second then
            Remainder := Remainder - Second;
            Quotient := Quotient + 1;
         end if;
         Mask := Mask / 2;
      end loop;
   end Divide;

   ----------------------
   -- Find_Second_Edge --
   ----------------------

   procedure Find_Second_Edge
     (Real  : out Word_64;
      Mono  : out Word_64;
      Valid : out Boolean)
   is
      First : Clock.Calendar.Date_Time;
      Time  : Clock.Calendar.Date_Time;
      Now   : Boolean;
      Start : constant Word_64 := Ticks;
      use type Clock.Calendar.Date_Time;
   begin
      Clock.RTC.Read (First, Valid);
      Time := First;

      if Valid then
         loop
            Clock.RTC.Read (Time, Now);
            exit when Time /= First or else not Now
              or else Ticks - Start > Edge_Timeout;
         end loop;
         Valid := Now and then Time /= First;
      end if;

      Mono := Raw_Monotonic;
      Real := Word_64 (Clock.Calendar.To_Seconds (Time)) * Second;
   end Find_Second_Edge;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
      Real  : Word_64;
      Mono  : Word_64;
      Valid : Boolean;
   begin
      Base_Ticks := Ticks;
      Base_Mono  := 0;
      Last_Mono  := 0;
      Find_Second_Edge (Real, Mono, Valid);
      Realtime_Offset := Real - Mono;
      Last_Real := Real;
      Trusted := Valid;
   end Initialize;

   ---------------
   -- Monotonic --
   ---------------

   overriding function Monotonic
     (Item : in out Clock_Object)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Item);
      Now : constant Word_64 := Raw_Monotonic;
   begin

      --  A new calibration can put a reading a little before the one
      --  before it, so the clock holds at the latest until it passes.

      if Now > Last_Mono then
         Last_Mono := Now;
      end if;
      return Last_Mono;
   end Monotonic;

   --------------
   -- Quotient --
   --------------

   function Quotient (Value, Divisor : Word_64) return Word_64 is
      Result    : Word_64 := 0;
      Remainder : Word_64 := 0;
      Mask      : Word_64 := 2 ** 63;
   begin
      while Mask /= 0 loop
         Remainder := Remainder * 2 + (if (Value and Mask) /= 0 then 1 else 0);
         Result := Result * 2;
         if Remainder >= Divisor then
            Remainder := Remainder - Divisor;
            Result := Result + 1;
         end if;
         Mask := Mask / 2;
      end loop;
      return Result;
   end Quotient;

   -------------------
   -- Raw_Monotonic --
   -------------------

   function Raw_Monotonic return Word_64 is
      Tick_Count : Word_64;
      Stamp      : Word_64;
      Now        : Word_64;
   begin
      Read_Ticks (Tick_Count, Stamp);
      Now := Read_Counter;
      Calibrate (Tick_Count, Stamp);
      return Base_Mono + (Tick_Count - Base_Ticks) * Tick_Nanoseconds
        + Since_Tick (Stamp, Now);
   end Raw_Monotonic;

   ------------------
   -- Read_Counter --
   ------------------

   function Read_Counter return Word_64 is
      Low, High : Word_32;
   begin
      System.Machine_Code.Asm
        ("rdtsc",
         Outputs  => (Word_32'Asm_Output ("=a", Low),
                      Word_32'Asm_Output ("=d", High)),
         Volatile => True);
      return Word_64 (High) * 2 ** 32 + Word_64 (Low);
   end Read_Counter;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      Version : Word_32;
   begin
      Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "clock: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Clock_Admin_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      if Version >= 2 then
         Rose.Objects.Capability_Identifier'Read (Stream, Clock_Sync_Id);
      end if;

      --  The handover is within one boot, and the tick count is the
      --  kernel's, so the old version's base is this version's too.

      Word_64'Read (Stream, Base_Ticks);
      Word_64'Read (Stream, Base_Mono);
      Word_64'Read (Stream, Realtime_Offset);
      Word_64'Read (Stream, Last_Mono);
      Word_64'Read (Stream, Last_Real);
      Boolean'Read (Stream, Trusted);
      if Version >= 2 then
         Word_64'Read (Stream, Floor);
      end if;

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Read_Ticks --
   ----------------

   procedure Read_Ticks (Ticks, Stamp : out Word_64) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Clock.Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Program_Error with "clock: no tick count";
      end if;
      Ticks := Word_64 (Params.Data (0))
        + Word_64 (Params.Data (1)) * 2 ** 32;
      Stamp := Word_64 (Params.Data (2))
        + Word_64 (Params.Data (3)) * 2 ** 32;
   end Read_Ticks;

   --------------
   -- Realtime --
   --------------

   overriding function Realtime
     (Item : in out Clock_Object)
      return Rose.Words.Word_64
   is
      pragma Unreferenced (Item);
      Raw  : constant Word_64 := Raw_Monotonic;
      Mono : constant Word_64 := Word_64'Max (Raw, Last_Mono);
      Real : constant Word_64 := Mono + Realtime_Offset;
   begin
      Last_Mono := Mono;
      if Real > Last_Real then
         Last_Real := Real;
      end if;
      return Real;
   end Realtime;

   -------------------------
   -- Realtime_Is_Trusted --
   -------------------------

   overriding function Realtime_Is_Trusted
     (Item : in out Clock_Object)
      return Boolean
   is
      pragma Unreferenced (Item);
   begin
      return Trusted;
   end Realtime_Is_Trusted;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Clock_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Clock_Object) is
      pragma Unreferenced (Item);
      Real  : Word_64;
      Mono  : Word_64;
      Valid : Boolean;
   begin

      --  The tick count has started again at zero, and the checkpoint's
      --  readings are the latest that anything restored can hold. Carry
      --  on from them, whatever the RTC says (ADR 0020 section 4).

      Floor      := Last_Real;
      Base_Ticks := Ticks;
      Base_Mono  := Last_Mono;

      --  The time-stamp counter has started again too, so its rate is
      --  found again.

      First_Stamp := 0;
      Cycles_Per_Tick := 0;
      Scale := 0;

      Find_Second_Edge (Real, Mono, Valid);

      --  The RTC being a second or more behind the last reading means
      --  that it is wrong, or that the disk was copied to a machine with
      --  an earlier clock. Either way the clock runs on from the last
      --  reading, and says that it isn't to be trusted.

      Trusted := Valid and then Real + Second >= Last_Real;
      if Real < Last_Real then
         Real := Last_Real;
      end if;
      Realtime_Offset := Real - Mono;
   end Restored;

   ------------------
   -- Set_Realtime --
   ------------------

   overriding procedure Set_Realtime
     (Item        : in out Clock_Object;
      Nanoseconds : Rose.Words.Word_64)
   is
      pragma Unreferenced (Item);
   begin
      Set_Time (Raw_Monotonic, Nanoseconds);
   end Set_Realtime;

   --------------
   -- Set_Time --
   --------------

   procedure Set_Time (Mono : Word_64; Real : Word_64) is
      Seconds : Word_64;
      Rest    : Word_64;
   begin
      Divide (Real, Seconds, Rest);

      if Seconds < Word_64 (Clock.Calendar.First_Second)
        or else Seconds >= Word_64 (Clock.Calendar.Last_Second)
      then
         raise Constraint_Error with "the RTC can't hold that time";
      end if;

      --  The RTC has whole seconds, so wait until the clock reaches the
      --  next one, and write that.

      declare
         Wait     : constant Word_64 :=
                      (if Rest = 0 then 0 else Second - Rest);
         Boundary : constant Word_64 := Mono + Wait;
         Written  : constant Word_32 :=
                      Word_32 (if Rest = 0 then Seconds else Seconds + 1);
      begin
         while Raw_Monotonic < Boundary loop
            null;
         end loop;

         Clock.RTC.Write (Clock.Calendar.To_Date_Time (Written));
         Realtime_Offset := Real - Mono;
         Last_Real := Real;
         Trusted := True;
      end;
   end Set_Time;

   ----------------
   -- Since_Tick --
   ----------------

   function Since_Tick (Stamp, Now : Word_64) return Word_64 is
      Cycles : Word_64;
   begin
      if Scale = 0 or else Stamp = 0 or else Now < Stamp then
         return 0;
      end if;

      --  A tick can arrive between the kernel's reading and Now. The
      --  reading is then as late as this tick allows, a nanosecond
      --  before the next, which keeps it in order with the readings
      --  after that tick.

      Cycles := Word_64'Min (Now - Stamp, Cycles_Per_Tick);
      return Word_64'Min (Cycles * Scale / 2 ** 32, Tick_Nanoseconds - 1);
   end Since_Tick;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin

      --  Callers wait for the server while it finds the edge of the RTC's
      --  second, which takes up to a second. A version that took over
      --  has the time already.

      if not Taken_Over then
         Initialize;
      end if;

      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Ticks --
   -----------

   function Ticks return Word_64 is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Clock.Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Program_Error with "clock: no tick count";
      end if;
      return Word_64 (Params.Data (0))
        + Word_64 (Params.Data (1)) * 2 ** 32;
   end Ticks;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
   begin
      Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Time.Clock_Admin.Server.Identifier_Of
           (Context, The_Clock'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Context, The_Clock'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Time.Clock_Sync.Server.Identifier_Of
           (Context, The_Clock'Access));

      Word_64'Write (Stream, Base_Ticks);
      Word_64'Write (Stream, Base_Mono);
      Word_64'Write (Stream, Realtime_Offset);
      Word_64'Write (Stream, Last_Mono);
      Word_64'Write (Stream, Last_Real);
      Boolean'Write (Stream, Trusted);
      Word_64'Write (Stream, Floor);
   end Write_State;

end Clock.Server;
