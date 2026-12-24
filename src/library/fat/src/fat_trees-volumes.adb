with Ada.Exceptions;
with Ada.Unchecked_Deallocation;

with Fat_Trees.Layouts;

package body Fat_Trees.Volumes is

   use Ada.Streams;
   use Fat_Trees.Layouts;

   procedure Free is
     new Ada.Unchecked_Deallocation (Stream_Element_Array, Byte_Buffer);

   function Hex (Value : Byte_Count) return String;
   --  Two hexadecimal digits

   procedure Add
     (List           : in out Volume_List;
      Kind           : Volume_Kind;
      Partition      : Natural;
      Partition_Type : Natural;
      First          : Block_Address;
      Count          : Block_Address;
      Text           : String);
   --  Add a volume, with Text as its label or its reason

   ---------
   -- Add --
   ---------

   procedure Add
     (List           : in out Volume_List;
      Kind           : Volume_Kind;
      Partition      : Natural;
      Partition_Type : Natural;
      First          : Block_Address;
      Count          : Block_Address;
      Text           : String)
   is
      Info : Volume_Info;
   begin
      Info.Kind := Kind;
      Info.Partition := Partition;
      Info.Partition_Type := Partition_Type;
      Info.First := First;
      Info.Count := Count;
      if Kind = Fat_Volume then
         Info.Label_Length := Natural'Min (Text'Length, Most_Label);
         Info.Label (1 .. Info.Label_Length) :=
           Text (Text'First .. Text'First + Info.Label_Length - 1);
      else
         Info.Reason_Length := Natural'Min (Text'Length, Most_Reason);
         Info.Reason (1 .. Info.Reason_Length) :=
           Text (Text'First .. Text'First + Info.Reason_Length - 1);
      end if;
      List.Count := List.Count + 1;
      List.Volumes (List.Count) := Info;
   end Add;

   -----------------
   -- Block_Count --
   -----------------

   function Block_Count
     (List  : Volume_List;
      Index : Positive)
      return Block_Address
   is (List.Volumes (Index).Count);

   -----------
   -- Count --
   -----------

   function Count (List : Volume_List) return Natural
   is (List.Count);

   -----------------
   -- First_Block --
   -----------------

   function First_Block
     (List  : Volume_List;
      Index : Positive)
      return Block_Address
   is (List.Volumes (Index).First);

   ---------
   -- Hex --
   ---------

   function Hex (Value : Byte_Count) return String is
      Digits_Of : constant String := "0123456789ABCDEF";
   begin
      return [Digits_Of (Natural (Value / 16 mod 16) + 1),
              Digits_Of (Natural (Value mod 16) + 1)];
   end Hex;

   ----------
   -- Kind --
   ----------

   function Kind
     (List  : Volume_List;
      Index : Positive)
      return Volume_Kind
   is (List.Volumes (Index).Kind);

   -----------
   -- Label --
   -----------

   function Label
     (List  : Volume_List;
      Index : Positive)
      return String
   is (List.Volumes (Index).Label (1 .. List.Volumes (Index).Label_Length));

   ---------------
   -- Partition --
   ---------------

   function Partition
     (List  : Volume_List;
      Index : Positive)
      return Natural
   is (List.Volumes (Index).Partition);

   --------------------
   -- Partition_Type --
   --------------------

   function Partition_Type
     (List  : Volume_List;
      Index : Positive)
      return Natural
   is (List.Volumes (Index).Partition_Type);

   ------------
   -- Reason --
   ------------

   function Reason
     (List  : Volume_List;
      Index : Positive)
      return String
   is (List.Volumes (Index).Reason
       (1 .. List.Volumes (Index).Reason_Length));

   ----------
   -- Scan --
   ----------

   procedure Scan
     (Source : not null Source_Access;
      List   :    out Volume_List)
   is
      Size   : constant Positive := Source.Block_Size;
      Total  : constant Block_Address := Source.Block_Count;
      Sector : Byte_Buffer;

      procedure Add_Fat
        (Partition      : Natural;
         Partition_Type : Natural;
         First          : Block_Address;
         Count          : Block_Address);
      --  Add the FAT volume at First, or say why it isn't one

      -------------
      -- Add_Fat --
      -------------

      procedure Add_Fat
        (Partition      : Natural;
         Partition_Type : Natural;
         First          : Block_Address;
         Count          : Block_Address)
      is
         Volume : Volume_Record;
      begin
         Open_Volume (Volume, Source, First, Count);
         declare
            Label : constant String := Root_Label (Volume);
         begin
            Close_Volume (Volume);
            Add (List, Fat_Volume, Partition, Partition_Type, First, Count,
                 Label);
         end;
      exception
         when E : Not_A_Tree =>
            Close_Volume (Volume);
            Add (List, Damaged_Volume, Partition, Partition_Type,
                 First, Count,
                 (if Partition = 0 then ""
                  else "partition" & Partition'Image & ": ")
                 & Ada.Exceptions.Exception_Message (E));
         when others =>
            Close_Volume (Volume);
            raise;
      end Add_Fat;

   begin
      List := (Count => 0, Volumes => <>);

      if Size < 512 or else Size > Largest_Read then
         Add (List, No_File_System, 0, 0, 0, Total,
              "the disk's blocks are of" & Size'Image & " bytes");
         return;
      elsif Total = 0 then
         Add (List, No_File_System, 0, 0, 0, Total, "the disk is empty");
         return;
      end if;

      Sector :=
        new Stream_Element_Array (0 .. Stream_Element_Offset (Size) - 1);
      Source.Read (0, 1, Sector.all);

      if Looks_Like_Boot_Sector (Sector.all) then
         Free (Sector);
         Add_Fat (0, 0, 0, Total);
         return;
      end if;

      declare
         Valid : Boolean;
      begin

         Valid := Sector (510) = 16#55# and then Sector (511) = 16#AA#;
         for Index in 0 .. 3 loop
            declare
               Status : constant Stream_Element :=
                 Sector (446 + 16 * Stream_Element_Offset (Index));
            begin
               Valid := Valid and then (Status = 0 or else Status = 16#80#);
            end;
         end loop;

         if not Valid then
            Add (List, No_File_System, 0, 0, 0, Total,
                 "the disk's first block is neither a FAT boot sector nor"
                 & " a partition table");
            Free (Sector);
            return;
         end if;

         for Index in 0 .. 3 loop
            if Sector (446 + 16 * Stream_Element_Offset (Index) + 4)
              = 16#EE#
            then
               Add (List, Gpt_Disk, 0, 16#EE#, 0, Total,
                    "the disk has a GUID partition table, which isn't"
                    & " read yet");
               Free (Sector);
               return;
            end if;
         end loop;

         for Index in 0 .. 3 loop
            declare
               Item    : constant Stream_Element_Array :=
                 Sector (446 + 16 * Stream_Element_Offset (Index)
                         .. 446 + 16 * Stream_Element_Offset (Index) + 15);
               Number  : constant Positive := Index + 1;
               Kind_Of : constant Byte_Count := Get_8 (Item, 4);
               First   : constant Block_Address :=
                 Block_Address (Get_32 (Item, 8));
               Count   : constant Block_Address :=
                 Block_Address (Get_32 (Item, 12));
               Name    : constant String :=
                 "partition" & Number'Image;
            begin
               if Kind_Of = 0 or else Count = 0 then
                  null;
               elsif Kind_Of in 16#05# | 16#0F# | 16#85# then
                  Add (List, Extended_Partition, Number, Natural (Kind_Of),
                       First, Count,
                       Name & " is an extended partition (type "
                       & Hex (Kind_Of) & "), which isn't read yet");
               elsif Kind_Of not in
                 16#01# | 16#04# | 16#06# | 16#0B# | 16#0C# | 16#0E#
               then
                  Add (List, Other_Partition, Number, Natural (Kind_Of),
                       First, Count,
                       Name & " is of type " & Hex (Kind_Of)
                       & ", which isn't FAT");
               elsif First = 0 or else First >= Total
                 or else Count > Total - First
               then
                  Add (List, Damaged_Volume, Number, Natural (Kind_Of),
                       First, Count,
                       Name
                       & (if First = 0 then " starts at the partition table"
                          else " runs past the end of the disk"));
               else
                  Add_Fat (Number, Natural (Kind_Of), First, Count);
               end if;
            end;
         end loop;
      end;

      Free (Sector);
      if List.Count = 0 then
         Add (List, No_File_System, 0, 0, 0, Total,
              "the partition table has no partitions");
      end if;

   exception
      when others =>
         if Sector /= null then
            Free (Sector);
         end if;
         raise;
   end Scan;

end Fat_Trees.Volumes;
