with System.Storage_Elements;

--  The entries of a package source, as configuration gives them (ADR
--  0077, section 7; ADR 0042; #2389). A source is a branch of the
--  configuration tree sources/:
--
--     sources/order              the names of the sources, in order,
--                                separated by spaces
--     sources/<name>/url         its http URL, such as
--                                http://rose-os.org/packages/
--     sources/<name>/keys/<key>  each key that signs it, as its use and
--                                its public point: "release " and 128
--                                hexadecimal digits, x then y
--     sources/<name>/longest-age the most days old that its index may
--                                be, if it has a longest age
--     sources/<name>/candidates  "offer" if florist may choose its
--                                release candidates when a version
--                                isn't named, or "never", as without
--                                the leaf (#2085)
--
--  These functions check one leaf's text each, and never read the tree:
--  florist reads it with Rose.Configuration, and they are tested on the
--  host.

package Rose.Packages.Sources is

   pragma Pure;

   Max_Name_Length : constant := 32;

   function Is_Source_Name (Text : String) return Boolean;
   --  Lower-case letters and digits, in words separated by single dashes,
   --  starting with a letter, and at most Max_Name_Length long: rose,
   --  rose-nightly

   function Is_Url (Text : String) return Boolean;
   --  http:// or https://, then a host of letters, digits, dots and
   --  dashes, an optional :port, and an optional path; no spaces or
   --  control characters

   function Is_Key_Use (Text : String) return Boolean;
   --  test, release or nightly (ADR 0077, sections 7 and 9)

   Point_Length : constant := 64;

   subtype Public_Point is
     System.Storage_Elements.Storage_Array (1 .. Point_Length);
   --  x and then y, each 32 bytes, big-endian, as for a signature

   type Key_Check is
     (Valid_Key,
      No_Point,       --  no space after the use
      Bad_Use,        --  the first word isn't a key's use
      Bad_Point);     --  not 128 hexadecimal digits

   function Check_Key (Text : String) return Key_Check;
   --  Whether Text is a key's leaf: its use, one space and its point

   function Key_Use (Text : String) return String
     with Pre => Check_Key (Text) = Valid_Key;
   --  The use of the key whose leaf is Text

   function Key_Point (Text : String) return Public_Point
     with Pre => Check_Key (Text) = Valid_Key;
   --  The public point of the key whose leaf is Text

   Max_Longest_Age : constant := 36_500;

   function Is_Longest_Age (Text : String) return Boolean;
   --  A number of days from 1 to Max_Longest_Age, in decimal without a
   --  leading zero

   function Longest_Age (Text : String) return Positive
     with Pre  => Is_Longest_Age (Text),
          Post => Longest_Age'Result <= Max_Longest_Age;

   function Is_Candidates (Text : String) return Boolean
   is (Text = "offer" or else Text = "never");
   --  A source's candidates leaf: "offer" or "never"

   function Word_Count (Order : String) return Natural;
   --  The number of words in Order, which are separated by spaces

   function Word
     (Order : String;
      Index : Positive)
      return String
     with Pre => Index <= Word_Count (Order);
   --  The word at Index in Order, counting from 1

end Rose.Packages.Sources;
