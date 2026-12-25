with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Time.Zone.Client;
with Rose.Words;
with Rose.Zone_Source;

package body Rose.Local_Zone is

   --  The user-mode IDL target's client (#554): a call that fails raises
   --  Invocation_Error, which Read reports as a failure, so that
   --  Ada.Calendar uses UTC and asks again next time.

   package Units renames Rose.Interfaces.Core.Units;

   Source : Rose.Interfaces.Time.Zone.Client.Zone_Client;
   Opened : Boolean := False;

   procedure Read
     (At_Time    : Rose.Words.Word_64;
      Offset     : out Integer;
      Until_Time : out Rose.Words.Word_64;
      Success    : out Boolean);
   --  Rose.Zone_Source's reader of the zone.

   -------------
   -- Is_Open --
   -------------

   function Is_Open return Boolean is
   begin
      return Opened;
   end Is_Open;

   ----------
   -- Name --
   ----------

   function Name return String is
   begin
      return Source.Name;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return "";
   end Name;

   ------------
   -- Offset --
   ------------

   function Offset (At_Time : Standard.Interfaces.Integer_64) return Integer
   is
      use type Standard.Interfaces.Integer_64;
   begin
      return Rose.Zone_Source.UTC_Offset
        (if At_Time <= 0 then 0 else Rose.Words.Word_64 (At_Time));
   end Offset;

   ----------
   -- Open --
   ----------

   procedure Open (Zone : Rose.Capabilities.Capability) is
   begin
      Source.Open (Zone);
      Opened := True;
      Rose.Zone_Source.Set (Read'Access);
   end Open;

   ----------
   -- Read --
   ----------

   procedure Read
     (At_Time    : Rose.Words.Word_64;
      Offset     : out Integer;
      Until_Time : out Rose.Words.Word_64;
      Success    : out Boolean)
   is
      Seconds : Standard.Interfaces.Integer_32;
   begin
      Seconds := Source.Utc_Offset (Units.Time (At_Time));
      Until_Time :=
        Rose.Words.Word_64 (Source.Offset_Until (Units.Time (At_Time)));
      Offset := Integer (Seconds);
      Success := True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Offset := 0;
         Until_Time := 0;
         Success := False;
   end Read;

end Rose.Local_Zone;
