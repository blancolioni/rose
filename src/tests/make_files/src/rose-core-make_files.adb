with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;

procedure Rose.Core.Make_Files
  (Output  : in out Rose.Core.Make_Files_Streams.Output.Writer;
   Entries : Rose.Command_Line.String_List)
is
begin
   for I in 1 .. Rose.Command_Line.Length (Entries) loop
      declare
         Text  : constant String := Rose.Command_Line.Element (Entries, I);
         Colon : constant Natural := Ada.Strings.Fixed.Index (Text, ":");
      begin
         if Colon = 0 then
            raise Rose.Command_Line.Command_Failed
              with "expected NAME:SIZE, not '" & Text & "'";
         end if;
         Output.Put
           (Rose.Interfaces.Core.Files.File_Info'
              (Name => Ada.Strings.Unbounded.To_Unbounded_String
                         (Text (Text'First .. Colon - 1)),
               Kind => Rose.Interfaces.Files.Directory.Ordinary_File,
               Size => Rose.Interfaces.Core.Units.Bytes'Value
                         (Text (Colon + 1 .. Text'Last)),
               others => <>));
      end;
   end loop;
end Rose.Core.Make_Files;
