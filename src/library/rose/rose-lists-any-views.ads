with System.Storage_Elements;

generic
   type Target is private;
   with function Fields return System.Storage_Elements.Storage_Array;
   with function Encoded_Length
     (Item : Target)
      return System.Storage_Elements.Storage_Count;
   with procedure Encode
     (Item   : Target;
      Buffer : in out System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset);
   with procedure Decode
     (Buffer : System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset;
      Item   : out Target);
package Rose.Lists.Any.Views is

   --  A bound's view, for a command generic over any record with a view
   --  to Target, as "command Rose.Core.Since (T as Core.Dates.Dated)"
   --  (idle#142, ADR 0048, section 5). The command's _Streams package
   --  instantiates this with Target's field table and codec, and renames
   --  To_Target as To_Dated.

   procedure Set
     (Position : in out Cursor;
      Mapping  : String);
   --  Resolve Mapping, the view that the shell passes, against the header
   --  of Position's list. Mapping gives fields of Target, separated by
   --  ";": "Name => Path", as //system/views gives it, or "Name=Path",
   --  for a field or dotted path of the list's record,
   --  and "Name:=Literal" for a constant, a number, True or False, an
   --  enumeration literal, or a string in double quotes. A field that the
   --  list's record doesn't have, and a field Mapping doesn't give, keep
   --  Target's default. The main does this before it calls the command.
   --  Raises Constraint_Error if Mapping names a field Target doesn't
   --  have, or a constant isn't of its field's kind.

   function To_Target (Position : Cursor) return Target
     with Pre => Has_Element (Position);
   --  The current record, through the view.

end Rose.Lists.Any.Views;
