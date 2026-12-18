with Ada.Text_IO;

procedure Rose.Core.Tail
  (File  : in out Rose.Interfaces.Text.Lines.Lines_Object'Class;
   Count : Natural := 10)
is
   Total : constant Natural := File.Line_Count;
   First : constant Positive :=
             (if Count >= Total then 1 else Total - Count + 1);
begin
   for Index in First .. Total loop
      Ada.Text_IO.Put_Line (File.Get_Line (Index));
   end loop;
   Ada.Text_IO.Flush;
end Rose.Core.Tail;
