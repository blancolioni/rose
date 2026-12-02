with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;

procedure Rose.Core.Show_Files
  (Input : in out Rose.Core.Show_Files_Streams.Input.Cursor)
is
begin
   while Input.Has_Element loop
      declare
         Info : constant Rose.Interfaces.Core.Files.File_Info :=
           Input.Element;
         use all type Rose.Interfaces.Files.Directory.File_Kind;
         Size : constant String :=
           Rose.Interfaces.Core.Units.Bytes'Image (Info.Size);
         Kind : constant String :=
           (case Info.Kind is
               when Ordinary_File => "",
               when Directory     => " directory",
               when Special_File  => " special_file");
      begin

         --  An ordinary file is its name and size; anything else adds its
         --  kind, as list writes it (#1218).

         Ada.Text_IO.Put_Line
           (Ada.Strings.Unbounded.To_String (Info.Name)
            & " " & Size (Size'First + 1 .. Size'Last) & Kind);
      end;
      Input.Next;
   end loop;
end Rose.Core.Show_Files;
