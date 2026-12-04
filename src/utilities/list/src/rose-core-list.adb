with Ada.Strings.Unbounded;

with Rose.Interfaces.Core.Files;
with Rose.Interfaces.Core.Units;

procedure Rose.Core.List
  (Standard_Output : in out Rose.Core.List_Streams.Standard_Output.Writer;
   Directory       : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is
begin

   --  One record for each entry, which says what the entry is (ADR 0035,
   --  section 5), how big it is (#1218), and when it was created and last
   --  changed (ADR 0053, section 6).

   for Index in 1 .. Directory.Entry_Count loop
      Standard_Output.Put
        (Rose.Interfaces.Core.Files.File_Info'
           (Name => Ada.Strings.Unbounded.To_Unbounded_String
                      (Directory.Entry_Name (Index)),
            Kind => Directory.Entry_File_Kind (Index),
            Size => Rose.Interfaces.Core.Units.Bytes
                      (Directory.Entry_Size (Index)),
            Created  => Directory.Entry_Created (Index),
            Modified => Directory.Entry_Modified (Index)));
   end loop;
end Rose.Core.List;
