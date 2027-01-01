with Rose.Words;

procedure Rose.Find_Elf_Section
  (Name   : String;
   Offset : out System.Storage_Elements.Storage_Count;
   Length : out System.Storage_Elements.Storage_Count;
   Found  : out Boolean)
is
   use System.Storage_Elements;
   use type Rose.Words.Word_64;

   subtype Wide is Rose.Words.Word_64;
   --  The fields and the sums of them are 64-bit, so that neither a
   --  32-bit field nor a sum overflows where Storage_Count has only 31
   --  bits, as on i686 (#2340). A field is at most 2**32 - 1, and an
   --  index times an entry size at most (2**16 - 1) ** 2, so no sum
   --  reaches 2**64.

   Header : Storage_Array (0 .. 63);
   Valid  : Boolean;
   Is_64  : Boolean;

   No_Field : constant Wide := Wide'Last;

   function Field
     (Data    : Storage_Array;
      At_Byte : Storage_Offset)
      return Wide;
   --  The address or offset at At_Byte in Data: four bytes in ELF32,
   --  eight in ELF64 (#1769). One that doesn't fit in 32 bits is
   --  No_Field.

   function Fits (Value : Wide) return Boolean
   is (Value <= Wide (Storage_Count'Last));
   --  Whether Value is a Storage_Count.

   procedure Read_At
     (Position : Wide;
      Data     : out Storage_Array;
      Valid    : out Boolean);
   --  Read Data from Position, or set Valid to False if Position isn't a
   --  Storage_Count, and so beyond any image.

   function Unsigned
     (Data    : Storage_Array;
      At_Byte : Storage_Offset;
      Size    : Positive)
      return Wide;
   --  The little-endian integer of Size bytes at At_Byte in Data,
   --  counting from zero.

   -----------
   -- Field --
   -----------

   function Field
     (Data    : Storage_Array;
      At_Byte : Storage_Offset)
      return Wide
   is
   begin
      if Is_64 and then Unsigned (Data, At_Byte + 4, 4) /= 0 then
         return No_Field;
      end if;
      return Unsigned (Data, At_Byte, 4);
   end Field;

   -------------
   -- Read_At --
   -------------

   procedure Read_At
     (Position : Wide;
      Data     : out Storage_Array;
      Valid    : out Boolean)
   is
   begin
      if Fits (Position) then
         Read (Storage_Count (Position), Data, Valid);
      else
         Data := (others => 0);
         Valid := False;
      end if;
   end Read_At;

   --------------
   -- Unsigned --
   --------------

   function Unsigned
     (Data    : Storage_Array;
      At_Byte : Storage_Offset;
      Size    : Positive)
      return Wide
   is
      Result : Wide := 0;
   begin
      for I in reverse 0 .. Storage_Offset (Size) - 1 loop
         Result := Result * 256
           + Wide (Data (Data'First + At_Byte + I));
      end loop;
      return Result;
   end Unsigned;

begin
   Offset := 0;
   Length := 0;
   Found := False;

   Read (0, Header, Valid);
   if not Valid
     or else Header (0 .. 3) /=
       (16#7F#, Character'Pos ('E'), Character'Pos ('L'),
        Character'Pos ('F'))
     or else Header (4) not in 1 .. 2
   then
      return;
   end if;

   --  The identification's class says the layout of the file header and
   --  of the section headers: ELF32 on i686, ELF64 on x86_64.

   Is_64 := Header (4) = 2;

   declare
      Table_Offset : constant Wide :=
                       Field (Header, (if Is_64 then 40 else 32));
      Entry_Size   : constant Wide :=
                       Unsigned (Header, (if Is_64 then 58 else 46), 2);
      Entry_Count  : constant Wide :=
                       Unsigned (Header, (if Is_64 then 60 else 48), 2);
      Names_Index  : constant Wide :=
                       Unsigned (Header, (if Is_64 then 62 else 50), 2);
      Offset_At    : constant Storage_Offset :=
                       (if Is_64 then 24 else 16);
      Size_At      : constant Storage_Offset :=
                       (if Is_64 then 32 else 20);
      Section      : Storage_Array (0 .. (if Is_64 then 63 else 39));
      Names_Offset : Wide;
   begin
      if Table_Offset = No_Field
        or else Entry_Size < Section'Length
        or else Names_Index >= Entry_Count
      then
         return;
      end if;

      Read_At (Table_Offset + Names_Index * Entry_Size, Section, Valid);
      if not Valid then
         return;
      end if;
      Names_Offset := Field (Section, Offset_At);
      if Names_Offset = No_Field then
         return;
      end if;

      for Index in 1 .. Entry_Count loop
         Read_At (Table_Offset + (Index - 1) * Entry_Size, Section, Valid);
         exit when not Valid;

         declare
            Section_Name : Storage_Array (1 .. Name'Length + 1);
            Same         : Boolean := True;
         begin
            Read_At
              (Names_Offset + Unsigned (Section, 0, 4), Section_Name, Valid);
            if Valid and then Section_Name (Section_Name'Last) = 0 then
               for I in Name'Range loop
                  if Section_Name (Storage_Offset (I - Name'First + 1))
                    /= Character'Pos (Name (I))
                  then
                     Same := False;
                     exit;
                  end if;
               end loop;

               if Same then
                  declare
                     At_Offset : constant Wide := Field (Section, Offset_At);
                     Size      : constant Wide := Field (Section, Size_At);
                  begin
                     if At_Offset = No_Field or else Size = No_Field
                       or else not Fits (At_Offset) or else not Fits (Size)
                     then
                        return;
                     end if;
                     Offset := Storage_Count (At_Offset);
                     Length := Storage_Count (Size);
                     Found := True;
                     return;
                  end;
               end if;
            end if;
         end;
      end loop;
   end;
end Rose.Find_Elf_Section;
