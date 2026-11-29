with Ada.Text_IO;

procedure Rose.Core.Head
  (File  : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
   Count : Natural := 10)
is
   Last : constant Natural := Natural'Min (Count, File.Line_Count);
begin
   for Index in 1 .. Last loop
      Ada.Text_IO.Put_Line (File.Get_Line (Index));
   end loop;
   Ada.Text_IO.Flush;
end Rose.Core.Head;
