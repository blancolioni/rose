with Rose.UTF_8;

package Rose.Code_Points with Pure is

   --  Text is a stream of Code_Point (ADR 0013, section 3; #1724): a
   --  Unicode scalar value, 0 to 16#10_FFFF# without the surrogates, so
   --  that a value that isn't a character can't be sent. idle maps the
   --  IDL's Code_Point to this (idle#177), and Rose.Lists.Code_Points
   --  reads and writes a stream of them, packed as UTF-8.
   --
   --  It is a subtype of Wide_Wide_Character, so that a program writes
   --  Wide_Wide_Characters and Wide_Wide_Strings without converting them.

   subtype Code_Point is Wide_Wide_Character
     with Static_Predicate =>
       Code_Point in Wide_Wide_Character'Val (0)
                       .. Wide_Wide_Character'Val (16#D7FF#)
                   | Wide_Wide_Character'Val (16#E000#)
                       .. Wide_Wide_Character'Val (16#10_FFFF#);

   function Is_Code_Point (Item : Wide_Wide_Character) return Boolean
   is (Item in Code_Point);
   --  Item is a Unicode scalar value.

   function To_Code_Point (Code : Rose.UTF_8.Code_Point) return Code_Point
   is (Wide_Wide_Character'Val (Code))
     with Pre => Rose.UTF_8.Is_Character (Natural (Code));
   --  Code, as a character.

   function To_Code (Item : Code_Point) return Rose.UTF_8.Code_Point
   is (Rose.UTF_8.Code_Point (Wide_Wide_Character'Pos (Item)));
   --  Item, as Rose.UTF_8 encodes and decodes it.

end Rose.Code_Points;
