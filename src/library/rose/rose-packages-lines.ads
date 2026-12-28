with Rose.Crypto.SHA_256;

--  The text of a manifest or an index (ADR 0077, sections 1 and 7):
--  lines, each ended by a line feed, of fields separated by one space,
--  and the kinds of field that both have.

private package Rose.Packages.Lines is

   pragma Pure;

   Line_Feed : constant Character := Character'Val (10);

   procedure Next_Line
     (Text     : String;
      Position : in out Positive;
      First    : out Positive;
      Last     : out Natural)
     with Pre => Position in Text'Range;
   --  Text (First .. Last) is the line at Position, without its line
   --  feed, and Position moves past the line feed. Text ends with one.

   function Field
     (Line  : String;
      Index : Positive)
      return String;
   --  The field of Line at Index, counted from 1, or "" if it has fewer

   procedure Field_Bounds
     (Line  : String;
      Index : Positive;
      First : out Positive;
      Last  : out Natural);
   --  Line (First .. Last) is its field at Index; empty if it has fewer

   function Field_Count (Line : String) return Positive;
   --  How many fields Line has: one more than its spaces

   function Is_Hash (Text : String) return Boolean;
   --  64 lower-case hexadecimal digits

   function Is_Identifier (Text : String) return Boolean;
   --  A letter, then letters and digits, with single "_"s between them

   function Is_Package_Name (Text : String) return Boolean;
   --  Identifiers joined by "."

   function Is_Series (Text : String) return Boolean;
   --  Two numbers joined by "."

   function Is_Target (Text : String) return Boolean
   is (Text = "i686" or else Text = "x86_64");

   function To_Digest
     (Hex : String)
      return Rose.Crypto.SHA_256.Digest
     with Pre => Is_Hash (Hex);

end Rose.Packages.Lines;
