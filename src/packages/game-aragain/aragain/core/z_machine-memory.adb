package body Z_Machine.Memory is

   --------------
   -- Checksum --
   --------------

   function Checksum (Story : Story_Memory) return Word is
      Length : Address :=
                 2 * Address (Get_Word (Story, Header_File_Length));
      Sum    : Word := 0;
   begin
      if Length = 0 or else Length > Size (Story) then
         Length := Size (Story);
      end if;

      for A in 16#40# .. Length - 1 loop
         if A < Static_Base (Story) then
            Sum := Sum + Word (Story.Original (A));
         else
            Sum := Sum + Word (Story.Bytes (A));
         end if;
      end loop;

      return Sum;
   end Checksum;

   ------------------
   -- Copy_Dynamic --
   ------------------

   procedure Copy_Dynamic
     (Story  : Story_Memory;
      Target : out Byte_Array)
   is
   begin
      Target := Story.Bytes (0 .. Static_Base (Story) - 1);
   end Copy_Dynamic;

   --------------
   -- Get_Byte --
   --------------

   function Get_Byte
     (Story      : Story_Memory;
      At_Address : Address)
      return Byte
   is
   begin
      if At_Address > Story.Bytes'Last then
         raise Machine_Error with
           "read beyond the end of the story at "
           & Hex (Natural (At_Address));
      end if;
      return Story.Bytes (At_Address);
   end Get_Byte;

   --------------
   -- Get_Word --
   --------------

   function Get_Word
     (Story      : Story_Memory;
      At_Address : Address)
      return Word
   is
   begin
      if At_Address >= Story.Bytes'Last then
         raise Machine_Error with
           "read beyond the end of the story at "
           & Hex (Natural (At_Address));
      end if;
      return Word (Story.Bytes (At_Address)) * 256
        + Word (Story.Bytes (At_Address + 1));
   end Get_Word;

   ----------
   -- Load --
   ----------

   procedure Load
     (Story : in out Story_Memory;
      Image : Byte_Array)
   is
      Static : Address;
   begin
      if Image'Length < 64 then
         raise Machine_Error with "the story is too short for a header";
      elsif Image (Image'First) not in 1 .. 8 then
         raise Machine_Error with "this isn't a Z-machine story";
      elsif Image (Image'First) /= 3 then
         raise Machine_Error with
           "this is a version"
           & Byte'Image (Image (Image'First))
           & " story, and only version 3 is supported";
      end if;

      Story.Bytes := new Byte_Array (0 .. Image'Length - 1);
      Story.Bytes.all := Image;

      Static := Address (Get_Word (Story, Header_Static_Base));
      if Static < 64 or else Static > Size (Story) then
         Story.Bytes := null;
         raise Machine_Error with
           "the static base " & Hex (Natural (Static))
           & " is outside the story";
      end if;

      Story.Original := new Byte_Array'(Story.Bytes (0 .. Static - 1));
   end Load;

   -------------------
   -- Reset_Dynamic --
   -------------------

   procedure Reset_Dynamic (Story : in out Story_Memory) is
   begin
      Story.Bytes (0 .. Static_Base (Story) - 1) := Story.Original.all;
   end Reset_Dynamic;

   --------------
   -- Set_Byte --
   --------------

   procedure Set_Byte
     (Story      : in out Story_Memory;
      At_Address : Address;
      Value      : Byte)
   is
   begin
      if At_Address >= Static_Base (Story) then
         raise Machine_Error with
           "write outside dynamic memory at "
           & Hex (Natural (At_Address));
      end if;
      Story.Bytes (At_Address) := Value;
   end Set_Byte;

   -----------------
   -- Set_Dynamic --
   -----------------

   procedure Set_Dynamic
     (Story  : in out Story_Memory;
      Source : Byte_Array)
   is
   begin
      Story.Bytes (0 .. Static_Base (Story) - 1) := Source;
   end Set_Dynamic;

   --------------
   -- Set_Word --
   --------------

   procedure Set_Word
     (Story      : in out Story_Memory;
      At_Address : Address;
      Value      : Word)
   is
   begin
      Set_Byte (Story, At_Address, Byte (Value / 256));
      Set_Byte (Story, At_Address + 1, Byte (Value mod 256));
   end Set_Word;

end Z_Machine.Memory;
