with Interfaces;

package Rose.Configuration_Text is

   --  The text of a configuration (ADR 0042, #732), with no I/O: the
   --  paths that name its entries, and the spellings of the values in its
   --  leaves. Rose.Configuration reads leaves with it, and it is tested on
   --  the host.
   --
   --  A leaf holds one value, as one line of raw text (ADR 0042, section
   --  3): a string has no quotes (ADR 0049, section 2). The spellings are:
   --
   --     Boolean   true or false
   --     integer   decimal, as Rose.Lists.Values reads a number
   --     colour    #rrggbb, in hexadecimal: red, green and blue
   --     choice    one of a list of words, such as centre, tile or fill
   --
   --  Letters may be in either case, in a Boolean, a colour and a choice.

   Format_Error : exception;
   --  The text isn't a value of the kind asked for. The message says why.

   Max_Leaf_Length : constant := 1024;
   --  The longest text that a leaf can hold, in bytes, without its line
   --  ending. A larger value, such as an image, is read through a reader.

   -----------
   -- Paths --
   -----------

   --  A path names an entry of a tree: names separated by '/', each
   --  looked up in the branch that the names before it lead to. Paths
   --  exist only in the library, not in the IDL (ADR 0042, section 6).

   function Is_Valid_Path (Path : String) return Boolean;
   --  Whether Path is one or more names separated by single '/'s, with
   --  no '/' at either end, and no name that is "." or "..".

   function Segment_Count (Path : String) return Positive
     with Pre => Is_Valid_Path (Path);
   --  The number of names in Path.

   function Segment
     (Path  : String;
      Index : Positive)
      return String
     with Pre => Is_Valid_Path (Path)
       and then Index <= Segment_Count (Path);
   --  The name at Index in Path, counting from 1.

   ------------
   -- Leaves --
   ------------

   function Leaf_Text (Raw : String) return String;
   --  The value that Raw, a leaf's contents, holds: Raw without a line
   --  feed, or a carriage return and a line feed, at its end. Raises
   --  Format_Error if any other line ending is in it, or if it is longer
   --  than Max_Leaf_Length without its line ending.

   ------------
   -- Values --
   ------------

   function Boolean_Value (Text : String) return Boolean;

   function Integer_Value (Text : String) return Interfaces.Integer_64;
   --  Text is a decimal number, with an optional '-', and no spaces
   --  around it.

   subtype Colour is Interfaces.Unsigned_32 range 0 .. 16#00FF_FFFF#;
   --  Red in bits 16 to 23, green in bits 8 to 15 and blue in bits 0 to
   --  7: the XRGB of a surface's pixel, with no X.

   function Colour_Value (Text : String) return Colour;

   function Choice_Value
     (Text    : String;
      Choices : String)
      return Positive;
   --  The position, counting from 1, of Text in Choices: words in lower
   --  case, separated by single spaces, as "centre tile fill".

end Rose.Configuration_Text;
