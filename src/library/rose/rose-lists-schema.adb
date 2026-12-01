package body Rose.Lists.Schema is

   package Format renames Rose.Lists.Format;

   use type Format.Wire_Kind;
   use type Interfaces.Integer_64;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   function Description
     (Item  : Schema;
      Value : Positive)
      return Format.Field_Description
   is (Item.Table.Fields
         (Item.Paths (Value).Indices (Item.Paths (Value).Depth)));
   --  The field table's description of Value.

   function Locate
     (Item  : Schema;
      Value : Positive;
      Wire  : Format.Wire_Kind;
      Bytes : Storage_Array)
      return Storage_Offset;
   --  The first byte of Value in Bytes. Raises Constraint_Error unless
   --  Value is of Wire's kind.

   function Word
     (Bytes : Storage_Array;
      Index : Storage_Offset)
      return Interfaces.Unsigned_64
   is (Interfaces.Unsigned_64 (Format.Get_Word (Bytes, Index)));

   function Double
     (Bytes : Storage_Array;
      Index : Storage_Offset)
      return Interfaces.Unsigned_64
   is (Word (Bytes, Index)
       or Interfaces.Shift_Left (Word (Bytes, Index + 4), 32));

   -----------------
   -- Get_Boolean --
   -----------------

   function Get_Boolean
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Boolean
   is (Word (Bytes, Locate (Item, Value, 5, Bytes)) /= 0);

   ---------------------
   -- Get_Enumeration --
   ---------------------

   function Get_Enumeration
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return String
   is
      Position    : constant Interfaces.Unsigned_64 :=
        Word (Bytes, Locate (Item, Value, 6, Bytes));
      Path        : constant Format.Path := Item.Paths (Value);
      Description : constant Format.Field_Description :=
        Item.Table.Fields (Path.Indices (Path.Depth));
   begin
      if Position < Interfaces.Unsigned_64 (Description.Literal_Count) then
         return Ada.Strings.Unbounded.To_String
           (Item.Table.Literals
              (Description.First_Literal + Natural (Position)));
      else
         declare
            Image : constant String := Interfaces.Unsigned_64'Image (Position);
         begin
            return Image (Image'First + 1 .. Image'Last);
         end;
      end if;
   end Get_Enumeration;

   ----------------
   -- Get_Signed --
   ----------------

   --  A signed word is extended to a double word.

   function Get_Signed
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Interfaces.Integer_64
   is
      Path   : constant Format.Path := Item.Paths (Value);
      Wire   : constant Format.Wire_Kind :=
        Format.Wire_Of (Item.Table, Path);
      First  : constant Storage_Offset :=
        Locate (Item, Value, (if Wire = 3 then 3 else 4), Bytes);
      Number : Interfaces.Unsigned_64;
   begin
      if Wire = 3 then
         Number := Word (Bytes, First);
         if Number >= 2 ** 31 then
            Number := Number or 16#FFFF_FFFF_0000_0000#;
         end if;
      else
         Number := Double (Bytes, First);
      end if;

      if Number >= 2 ** 63 then
         return -Interfaces.Integer_64 (not Number) - 1;
      else
         return Interfaces.Integer_64 (Number);
      end if;
   end Get_Signed;

   ----------------
   -- Get_String --
   ----------------

   function Get_String
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return String
   is
      First  : constant Storage_Offset := Locate (Item, Value, 7, Bytes);
      Length : constant Natural := Natural (Word (Bytes, First));
   begin
      return Result : String (1 .. Length) do
         for I in Result'Range loop
            Result (I) :=
              Character'Val (Bytes (First + 3 + Storage_Offset (I)));
         end loop;
      end return;
   end Get_String;

   ------------------
   -- Get_Unsigned --
   ------------------

   function Get_Unsigned
     (Item  : Schema;
      Value : Positive;
      Bytes : Storage_Array)
      return Interfaces.Unsigned_64
   is
      Wire  : constant Format.Wire_Kind :=
        Format.Wire_Of (Item.Table, Item.Paths (Value));
      First : constant Storage_Offset :=
        Locate (Item, Value, (if Wire = 1 then 1 else 2), Bytes);
   begin
      return (if Wire = 1 then Word (Bytes, First)
              else Double (Bytes, First));
   end Get_Unsigned;

   -------------------
   -- Header_Length --
   -------------------

   function Header_Length (Prefix : Storage_Array) return Storage_Count is
   begin
      if Prefix'Length < Header_Prefix then
         raise Format_Error with "header cut short";
      elsif Format.Get_Word (Prefix, Prefix'First) /= Format.Format_Word then
         raise Format_Error with "not a list";
      end if;
      return Header_Prefix
        + Storage_Count (Format.Get_Word (Prefix, Prefix'First + 12));
   end Header_Length;

   ------------
   -- Locate --
   ------------

   --  Kinds 1 and 2, and 3 and 4, are the same kind of value, in a word
   --  or a double word; the getters ask for the one the table has.

   function Locate
     (Item  : Schema;
      Value : Positive;
      Wire  : Format.Wire_Kind;
      Bytes : Storage_Array)
      return Storage_Offset
   is
      Path  : constant Format.Path := Item.Paths (Value);
      First : Storage_Offset;
      Last  : Storage_Offset;
   begin
      if Format.Wire_Of (Item.Table, Path) /= Wire then
         raise Constraint_Error with
           "'" & Item.Value_Name (Value) & "' is another kind of value";
      end if;
      Format.Locate (Item.Table, Path, Bytes, First, Last);
      return First;
   end Locate;

   ----------
   -- Read --
   ----------

   function Read (Header : Storage_Array) return Schema is
      Result : Schema;

      procedure Add
        (First  : Positive;
         Count  : Natural;
         Parent : Format.Path;
         Prefix : String);
      --  The values among Count fields of Result.Table from First, which
      --  are in the record at Parent, whose dotted path is Prefix.

      ---------
      -- Add --
      ---------

      procedure Add
        (First  : Positive;
         Count  : Natural;
         Parent : Format.Path;
         Prefix : String)
      is
      begin
         if Parent.Depth = Format.Max_Depth then
            raise Format_Error with "records nested too deeply";
         end if;

         for Field in First .. First + Count - 1 loop
            declare
               Description : constant Format.Field_Description :=
                 Result.Table.Fields (Field);
               Path        : Format.Path := Parent;
               Name        : constant String :=
                 Prefix & Ada.Strings.Unbounded.To_String (Description.Name);
            begin
               Path.Depth := Path.Depth + 1;
               Path.Indices (Path.Depth) := Field;
               if Description.Wire = 8 then
                  Add (Description.First_Child, Description.Child_Count,
                       Path, Name & ".");
               else
                  Result.Paths.Append (Path);
                  Result.Names.Append
                    (Ada.Strings.Unbounded.To_Unbounded_String (Name));
               end if;
            end;
         end loop;
      end Add;

      Length : constant Storage_Count := Header_Length (Header);
   begin
      if Header'Length /= Length then
         raise Format_Error with "header cut short";
      end if;

      Result.Type_Id :=
        Word (Header, Header'First + 4)
        or Interfaces.Shift_Left (Word (Header, Header'First + 8), 32);
      Result.Table :=
        Format.Parse_Table
          (Header (Header'First + Header_Prefix .. Header'Last));
      Add (1, Result.Table.Top_Count, (others => <>), "");
      return Result;
   end Read;

   -------------------
   -- Record_Length --
   -------------------

   function Record_Length (Prefix : Storage_Array) return Storage_Count is
   begin
      if Prefix'Length < 4 then
         raise Format_Error with "record cut short";
      end if;
      return Length : constant Storage_Count :=
        Format.Record_Length (Prefix, Prefix'First)
      do
         if Length < 4 then
            raise Format_Error with "record shorter than its header";
         end if;
      end return;
   end Record_Length;

   -------------
   -- Type_Id --
   -------------

   function Type_Id (Item : Schema) return Interfaces.Unsigned_64
   is (Item.Type_Id);

   -----------------
   -- Value_Count --
   -----------------

   function Value_Count (Item : Schema) return Natural
   is (Natural (Item.Paths.Length));

   -----------------
   -- Value_Epoch --
   -----------------

   function Value_Epoch
     (Item  : Schema;
      Value : Positive)
      return String
   is (Ada.Strings.Unbounded.To_String (Description (Item, Value).Epoch));

   ----------------
   -- Value_Kind --
   ----------------

   function Value_Kind
     (Item  : Schema;
      Value : Positive)
      return Field_Kind
   is (Format.Kind_Of (Format.Wire_Of (Item.Table, Item.Paths (Value))));

   ----------------
   -- Value_Name --
   ----------------

   function Value_Name
     (Item  : Schema;
      Value : Positive)
      return String
   is (Ada.Strings.Unbounded.To_String (Item.Names (Value)));

   --------------------
   -- Value_Prefixes --
   --------------------

   function Value_Prefixes
     (Item  : Schema;
      Value : Positive)
      return Prefix_Kind
   is (Description (Item, Value).Prefixes);

   ----------------
   -- Value_Unit --
   ----------------

   function Value_Unit
     (Item  : Schema;
      Value : Positive)
      return String
   is (Ada.Strings.Unbounded.To_String (Description (Item, Value).Unit));

end Rose.Lists.Schema;
