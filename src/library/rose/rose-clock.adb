with Rose.Clock_Source;
with Rose.Interfaces.Time.Clock.Client;
with Rose.Interfaces.Objects;

package body Rose.Clock is

   --  The user-mode IDL target's client (#554): a reading that fails
   --  raises Invocation_Error, which is reported as Program_Error.

   Source : Rose.Interfaces.Time.Clock.Client.Clock_Client;
   Opened : Boolean := False;

   function Read_Monotonic return Rose.Words.Word_64;
   function Read_Realtime return Rose.Words.Word_64;
   --  Monotonic and Realtime, for Rose.Clock_Source, which can't have
   --  preconditions.

   ---------------------------
   -- Cycles_To_Nanoseconds --
   ---------------------------

   function Cycles_To_Nanoseconds
     (Cycles : Rose.Words.Word_64)
      return Rose.Words.Word_64
   is
   begin
      return Source.Cycles_To_Nanoseconds (Cycles);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Program_Error with "Rose.Clock: the clock can't be reached";
   end Cycles_To_Nanoseconds;

   -------------
   -- Is_Open --
   -------------

   function Is_Open return Boolean is
   begin
      return Opened;
   end Is_Open;

   ---------------
   -- Monotonic --
   ---------------

   function Monotonic return Rose.Words.Word_64 is
   begin
      return Source.Monotonic;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Program_Error with "Rose.Clock: the clock can't be reached";
   end Monotonic;

   ----------
   -- Open --
   ----------

   procedure Open (Clock : Rose.Capabilities.Capability) is
   begin
      Source.Open (Clock);
      Opened := True;

      --  Ada.Calendar.Clock and the delays read the clock through the
      --  run-time system, which has no cap of its own (#497, #363).

      Rose.Clock_Source.Set (Read_Realtime'Access);
      Rose.Clock_Source.Set_Monotonic (Read_Monotonic'Access);
   end Open;

   --------------------
   -- Read_Monotonic --
   --------------------

   function Read_Monotonic return Rose.Words.Word_64 is
   begin
      return Monotonic;
   end Read_Monotonic;

   -------------------
   -- Read_Realtime --
   -------------------

   function Read_Realtime return Rose.Words.Word_64 is
   begin
      return Realtime;
   end Read_Realtime;

   --------------
   -- Realtime --
   --------------

   function Realtime return Rose.Words.Word_64 is
   begin
      return Source.Realtime;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Program_Error with "Rose.Clock: the clock can't be reached";
   end Realtime;

   -------------------------
   -- Realtime_Is_Trusted --
   -------------------------

   function Realtime_Is_Trusted return Boolean is
   begin
      return Source.Realtime_Is_Trusted;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         raise Program_Error with "Rose.Clock: the clock can't be reached";
   end Realtime_Is_Trusted;

end Rose.Clock;
