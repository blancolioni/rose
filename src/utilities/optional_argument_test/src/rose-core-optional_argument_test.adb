with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Capabilities;

procedure Rose.Core.Optional_Argument_Test
  (File : in out Rose.Interfaces.Files.File.File_Object'Class)
is
   use type Rose.Capabilities.Capability;
begin

   --  A File that is left out has the null cap, on Rose and on the host
   --  (#2301), and nothing is asked of it.

   if File.File_Cap = Rose.Capabilities.Null_Capability then
      Ada.Text_IO.Put_Line ("no file");
   else
      declare
         Image : constant String :=
           System.Storage_Elements.Storage_Count'Image (File.Size);
      begin
         Ada.Text_IO.Put_Line
           ("a file of " & Image (Image'First + 1 .. Image'Last)
            & " bytes");
      end;
   end if;
end Rose.Core.Optional_Argument_Test;
