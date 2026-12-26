with System.Storage_Elements;

package Vector_Files is

   --  Reading the lines of the files that wycheproof.py writes (#1859,
   --  #1860): fields separated by spaces, bytes in hex.

   Max_Fields : constant := 10;

   type Field is
      record
         First : Positive;
         Last  : Natural;
      end record;

   type Field_Array is array (1 .. Max_Fields) of Field;

   function From_Hex
     (Text : String)
      return System.Storage_Elements.Storage_Array;
   --  The bytes that Text spells in hex, or none if Text is "-".

   procedure Split
     (Line   : String;
      Fields : out Field_Array;
      Count  : out Natural);
   --  The fields of Line, separated by spaces.

end Vector_Files;
