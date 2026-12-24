with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Objects;

procedure Rose.Core.Zone_Test
  (Zone_Service : in out Rose.Interfaces.Time.Zone.Zone_Object'Class)
is
   use type Rose.Capabilities.Capability;

   July : constant Rose.Interfaces.Core.Units.Time :=
            1_782_864_000_000_000_000;
   --  2026-07-01 00:00:00 UTC.

   function Image (Value : Integer) return String;
   --  Value without the space that 'Image gives a positive number.

   -----------
   -- Image --
   -----------

   function Image (Value : Integer) return String is
      Text : constant String := Integer'Image (Value);
   begin
      return (if Value < 0 then Text else Text (Text'First + 1 .. Text'Last));
   end Image;

begin
   if Zone_Service.Zone_Cap = Rose.Capabilities.Null_Capability then
      Ada.Text_IO.Put_Line ("zone: none");
      return;
   end if;

   Ada.Text_IO.Put_Line
     ("zone: " & Zone_Service.Name & " "
      & Image (Integer (Zone_Service.Utc_Offset (July))));
exception
   when Rose.Interfaces.Objects.Invocation_Error =>
      Ada.Text_IO.Put_Line ("zone: unreachable");
end Rose.Core.Zone_Test;
