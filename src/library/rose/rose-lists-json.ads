with Ada.Strings.Unbounded;
with Interfaces;

private package Rose.Lists.Json is

   --  The JSON that ADR 0049's canonical text is written in: escaping a
   --  string, and reading a value, for Rose.Lists.Text and
   --  Rose.Lists.Values. Every error raises Format_Error.

   use Ada.Strings.Unbounded;

   subtype Unsigned_64 is Interfaces.Unsigned_64;

   procedure Append_String
     (Result : in out Unbounded_String;
      Item   : String);
   --  Item as a JSON string, escaped as ADR 0049 (section 2) says, with a
   --  byte that isn't part of valid UTF-8 as U+FFFD.

   function Unsigned_Text (Item : Unsigned_64) return String;
   --  Item in decimal, with no space.

   type Scanner (Last : Natural) is
      record
         Text  : String (1 .. Last);
         Index : Positive := 1;
      end record;
   --  Text, read from Index.

   procedure Skip_Space (S : in out Scanner);
   --  Move past spaces, tabs, line feeds and carriage returns.

   function At_End (S : Scanner) return Boolean
   is (S.Index > S.Last);

   function Peek (S : Scanner) return Character
   is (if At_End (S) then Character'Val (0) else S.Text (S.Index));
   --  The character at Index, or NUL at the end.

   procedure Expect
     (S  : in out Scanner;
      Ch : Character);
   --  Move past Ch, after any space, or raise Format_Error.

   function Parse_String (S : in out Scanner) return String;
   --  The string at Index, unescaped, in UTF-8.

   procedure Parse_Number
     (S        : in out Scanner;
      Negative : out Boolean;
      Value    : out Unsigned_64);
   --  The whole number at Index: its sign and its magnitude.

   procedure Skip_Value (S : in out Scanner);
   --  Move past any JSON value, for a member the table doesn't have.

   procedure Finish (S : in out Scanner);
   --  Raise Format_Error unless only space is left.

end Rose.Lists.Json;
