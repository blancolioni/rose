with Z_Machine.Memory;

package Z_Machine.Text is

   --  Z-encoded strings (standard, section 3): three 5-bit Z-characters
   --  to a word, the last word with its top bit set.

   procedure Decode
     (Story : Z_Machine.Memory.Story_Memory;
      Start : Address;
      Put   : not null access procedure (Code : ZSCII);
      Next  : out Address);
   --  Decode the string at Start, calling Put for each character, and
   --  set Next to the address after it. Abbreviations come from the
   --  header's table.

   type Encoded_Word is array (1 .. 2) of Word;
   --  A word as a version 3 dictionary holds it: six Z-characters.

   function Encode (Text : String) return Encoded_Word;
   --  Text as the dictionary holds it: cut to six Z-characters, or
   --  padded to six. Text is in lower case.

end Z_Machine.Text;
