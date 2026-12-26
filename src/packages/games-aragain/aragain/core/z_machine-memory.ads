package Z_Machine.Memory is

   --  The story's memory (standard, section 1). Dynamic memory runs from
   --  0 to the static base, and is the only part the story can change. It
   --  starts with the header.

   Header_Version       : constant Address := 16#00#;
   Header_Flags_1       : constant Address := 16#01#;
   Header_Initial_PC    : constant Address := 16#06#;
   Header_Dictionary    : constant Address := 16#08#;
   Header_Objects       : constant Address := 16#0A#;
   Header_Globals       : constant Address := 16#0C#;
   Header_Static_Base   : constant Address := 16#0E#;
   Header_Flags_2       : constant Address := 16#10#;
   Header_Abbreviations : constant Address := 16#18#;
   Header_File_Length   : constant Address := 16#1A#;
   Header_Checksum      : constant Address := 16#1C#;
   --  The header fields that version 3 has (standard, section 11).

   type Story_Memory is limited private;

   procedure Load
     (Story : in out Story_Memory;
      Image : Byte_Array);
   --  Load the story file Image. Raises Machine_Error if it isn't a
   --  version 3 story, or its header doesn't fit it.

   function Is_Loaded (Story : Story_Memory) return Boolean;

   function Size (Story : Story_Memory) return Address
     with Pre => Is_Loaded (Story);
   --  The number of bytes in the story.

   function Static_Base (Story : Story_Memory) return Address
     with Pre => Is_Loaded (Story);
   --  The first address after dynamic memory.

   function Get_Byte
     (Story      : Story_Memory;
      At_Address : Address)
      return Byte
     with Pre => Is_Loaded (Story);

   function Get_Word
     (Story      : Story_Memory;
      At_Address : Address)
      return Word
     with Pre => Is_Loaded (Story);
   --  The big-endian word at At_Address. Both raise Machine_Error beyond
   --  the end of the story.

   procedure Set_Byte
     (Story      : in out Story_Memory;
      At_Address : Address;
      Value      : Byte)
     with Pre => Is_Loaded (Story);

   procedure Set_Word
     (Story      : in out Story_Memory;
      At_Address : Address;
      Value      : Word)
     with Pre => Is_Loaded (Story);
   --  Both raise Machine_Error outside dynamic memory.

   function Checksum (Story : Story_Memory) return Word
     with Pre => Is_Loaded (Story);
   --  The sum, modulo 2 ** 16, of the bytes of the story file as it was
   --  loaded, from 16#40# to the length in the header (standard, section
   --  11.1.6). The verify opcode compares it with the header's checksum.

   procedure Copy_Dynamic
     (Story  : Story_Memory;
      Target : out Byte_Array)
     with Pre => Is_Loaded (Story)
                 and then Target'First = 0
                 and then Target'Length = Static_Base (Story);
   --  Copy dynamic memory to Target, for a snapshot.

   procedure Set_Dynamic
     (Story  : in out Story_Memory;
      Source : Byte_Array)
     with Pre => Is_Loaded (Story)
                 and then Source'First = 0
                 and then Source'Length = Static_Base (Story);
   --  Replace dynamic memory with Source, to restore a snapshot.

   procedure Reset_Dynamic (Story : in out Story_Memory)
     with Pre => Is_Loaded (Story);
   --  Put dynamic memory back as it was loaded, to restart.

private

   type Byte_Array_Access is access Byte_Array;

   type Story_Memory is limited record
      Bytes    : Byte_Array_Access;
      Original : Byte_Array_Access;
      --  The dynamic memory as it was loaded.
   end record;

   function Is_Loaded (Story : Story_Memory) return Boolean
   is (Story.Bytes /= null);

   function Size (Story : Story_Memory) return Address
   is (Story.Bytes'Length);

   function Static_Base (Story : Story_Memory) return Address
   is (Story.Original'Length);

end Z_Machine.Memory;
