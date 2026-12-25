with Ada.Exceptions;

with Rose.Command_Line;
with Rose.Interfaces.Core.Units;
with Rose.Local_Zone;
with Rose.Moments;

procedure Rose.Core.Since
  (Zone_Service : in out Rose.Interfaces.Time.Zone.Zone_Object'Class;
   After        : String;
   Input        : in out Rose.Core.Since_Streams.T.Cursor;
   Output       : in out Rose.Core.Since_Streams.T.Writer)
is
   pragma Unreferenced (Zone_Service);
   --  The generated main has opened the role's zone for Rose.Local_Zone
   --  (#2157), whose offsets After is read with, unless it says where it
   --  is (ADR 0079, section 7; #2159).

   package Units renames Rose.Interfaces.Core.Units;
   use type Units.Time;

   function Moment_Of (Text : String) return Units.Time;
   --  The moment Text (Rose.Moments.Value) in the command's zone. Raises
   --  Command_Failed if it isn't one.

   ---------------
   -- Moment_Of --
   ---------------

   function Moment_Of (Text : String) return Units.Time is
   begin
      return Units.Time
        (Rose.Moments.Value (Text, Rose.Local_Zone.Offset'Access));
   exception
      when E : Rose.Moments.Moment_Error =>
         raise Rose.Command_Line.Command_Failed
           with Ada.Exceptions.Exception_Message (E);
   end Moment_Of;

   Least : constant Units.Time := Moment_Of (After);

begin
   while Input.Has_Element loop
      if Rose.Core.Since_Streams.To_Dated (Input).Moment > Least then
         Output.Put (Input.Element);
      end if;
      Input.Next;
   end loop;
end Rose.Core.Since;
