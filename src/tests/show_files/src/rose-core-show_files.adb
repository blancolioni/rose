with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;

procedure Rose.Core.Show_Files
  (Input : in out Rose.Core.Show_Files_Streams.Input.Cursor)
is
begin
   while Input.Has_Element loop
      declare
         Info : constant Rose.Interfaces.Core.Files.File_Info :=
           Input.Element;
         Size : constant String :=
           Rose.Interfaces.Core.Units.Bytes'Image (Info.Size);
      begin
         Ada.Text_IO.Put_Line
           (Ada.Strings.Unbounded.To_String (Info.Name)
            & " " & Size (Size'First + 1 .. Size'Last));
      end;
      Input.Next;
   end loop;
end Rose.Core.Show_Files;
