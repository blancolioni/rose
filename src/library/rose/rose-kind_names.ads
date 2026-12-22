with Rose.Objects;

package Rose.Kind_Names is

   --  The names of the kinds of file that Rose's programs are built with
   --  (ADR 0047, section 1; ADR 0074, section 8). A kind is named by its
   --  interface, as interfaces/endpoint-ids.txt spells it without
   --  Rose.Interfaces, such as Records.Sequence, and is that interface's
   --  endpoint id. Text.Lines is an ordinary file's kind, which Files.File
   --  names too. kind writes these names, and retype reads them.

   function Kind_Name (Kind : Rose.Objects.Endpoint_Id) return String;
   --  The name of Kind, or "" if it isn't one of them. Files.File's id
   --  gives Text.Lines.

   function Kind_Of (Name : String) return Rose.Objects.Endpoint_Id;
   --  The kind that Name names, compared without regard to case, or 0 if
   --  there is none.

   function Is_Archive_Kind (Kind : Rose.Objects.Endpoint_Id) return Boolean;
   --  True if Kind's interface descends from Archives.Archive, so that a
   --  file of the kind is a read-only directory as well (ADR 0074,
   --  section 1): its File cap gives the interface, whose Kinded_Directory
   --  ancestor is the root of its tree.

end Rose.Kind_Names;
