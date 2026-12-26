with Z_Machine.Memory;

package Z_Machine.Dictionary is

   --  The story's dictionary, and the tokeniser that read uses (standard,
   --  section 13).

   function Lookup
     (Story : Z_Machine.Memory.Story_Memory;
      Text  : String)
      return Address;
   --  The address of Text's entry in the dictionary, or 0 if it isn't
   --  there. Text is in lower case.

   procedure Tokenise
     (Story        : in out Z_Machine.Memory.Story_Memory;
      Text_Buffer  : Address;
      Parse_Buffer : Address);
   --  Split the text in Text_Buffer (from its second byte, up to a zero
   --  byte) into words, and write them to Parse_Buffer. Spaces separate
   --  words, and each of the dictionary's separators is a word.

end Z_Machine.Dictionary;
