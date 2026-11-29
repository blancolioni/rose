with Interfaces;

package Rose.Lists.Values is

   --  The canonical text of single values (ADR 0049, section 2), for the
   --  Image and Value that idle generates for enumeration and unit types
   --  (idle#118). Records are Rose.Lists.Text's. This package doesn't
   --  depend on a list's format, so an interface package that only has
   --  enumerations doesn't bring it into a program.

   function Unsigned_Image (Item : Interfaces.Unsigned_64) return String;
   function Signed_Image (Item : Interfaces.Integer_64) return String;
   --  A JSON number, in decimal.

   function String_Image (Item : String) return String;
   --  A JSON string: Item, in UTF-8, in double quotes, escaped. An
   --  enumeration's image is its literal in lower case, as a string.

   function Unsigned_Value (Text : String) return Interfaces.Unsigned_64;
   function Signed_Value (Text : String) return Interfaces.Integer_64;
   function String_Value (Text : String) return String;
   --  The value that Text, a JSON number or string with whitespace around
   --  it, gives. Raises Format_Error if it doesn't give one.

   function Literal_Image
     (Position : Natural;
      Literals : String)
      return String;
   --  The image of the enumeration literal at Position, counting from
   --  zero, of Literals: a type's literals in lower case, separated by
   --  single spaces, as "plain directory link".

   function Literal_Position
     (Text     : String;
      Literals : String)
      return Natural;
   --  The position, from zero, in Literals, given as for Literal_Image, of
   --  the literal that Text, a JSON string, gives, in any case. Raises
   --  Format_Error if it isn't one of them.

end Rose.Lists.Values;
