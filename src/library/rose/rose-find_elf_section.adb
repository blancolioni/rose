procedure Rose.Find_Elf_Section
  (Name   : String;
   Offset : out System.Storage_Elements.Storage_Count;
   Length : out System.Storage_Elements.Storage_Count;
   Found  : out Boolean)
is
   use System.Storage_Elements;

   Header : Storage_Array (0 .. 63);
   Valid  : Boolean;
   Is_64  : Boolean;

   No_Field : constant Storage_Count := Storage_Count'Last;

   function Unsigned
     (Data    : Storage_Array;
      At_Byte : Storage_Offset;
      Size    : Positive)
      return Storage_Count;
   --  The little-endian integer of Size bytes at At_Byte in Data,
   --  counting from zero.

   function Field
     (Data    : Storage_Array;
      At_Byte : Storage_Offset)
      return Storage_Count;
   --  The address or offset at At_Byte in Data: four bytes in ELF32,
   --  eight in ELF64 (#1769). One that doesn't fit in 32 bits is
   --  No_Field.

   -----------
   -- Field --
   -----------

   function Field
     (Data    : Storage_Array;
      At_Byte : Storage_Offset)
      return Storage_Count
   is
   begin
      if Is_64 and then Unsigned (Data, At_Byte + 4, 4) /= 0 then
         return No_Field;
      end if;
      return Unsigned (Data, At_Byte, 4);
   end Field;

   --------------
   -- Unsigned --
   --------------

   function Unsigned
     (Data    : Storage_Array;
      At_Byte : Storage_Offset;
      Size    : Positive)
      return Storage_Count
   is
      Result : Storage_Count := 0;
   begin
      for I in reverse 0 .. Storage_Offset (Size) - 1 loop
         Result := Result * 256
           + Storage_Count (Data (Data'First + At_Byte + I));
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
      Table_Offset : constant Storage_Count :=
                       Field (Header, (if Is_64 then 40 else 32));
      Entry_Size   : constant Storage_Count :=
                       Unsigned (Header, (if Is_64 then 58 else 46), 2);
      Entry_Count  : constant Storage_Count :=
                       Unsigned (Header, (if Is_64 then 60 else 48), 2);
      Names_Index  : constant Storage_Count :=
                       Unsigned (Header, (if Is_64 then 62 else 50), 2);
      Offset_At    : constant Storage_Offset :=
                       (if Is_64 then 24 else 16);
      Size_At      : constant Storage_Offset :=
                       (if Is_64 then 32 else 20);
      Section      : Storage_Array (0 .. (if Is_64 then 63 else 39));
      Names_Offset : Storage_Count;
   begin
      if Table_Offset = No_Field
        or else Entry_Size < Section'Length
        or else Names_Index >= Entry_Count
      then
         return;
      end if;

      Read (Table_Offset + Names_Index * Entry_Size, Section, Valid);
      if not Valid then
         return;
      end if;
      Names_Offset := Field (Section, Offset_At);
      if Names_Offset = No_Field then
         return;
      end if;

      for Index in 0 .. Entry_Count - 1 loop
         Read (Table_Offset + Index * Entry_Size, Section, Valid);
         exit when not Valid;

         declare
            Section_Name : Storage_Array (1 .. Name'Length + 1);
            Same         : Boolean := True;
         begin
            Read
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
                  if Field (Section, Offset_At) = No_Field
                    or else Field (Section, Size_At) = No_Field
                  then
                     return;
                  end if;
                  Offset := Field (Section, Offset_At);
                  Length := Field (Section, Size_At);
                  Found := True;
                  return;
               end if;
            end if;
         end;
      end loop;
   end;
end Rose.Find_Elf_Section;
