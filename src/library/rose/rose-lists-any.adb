package body Rose.Lists.Any is

   use System.Storage_Elements;
   use type Unsigned.Unsigned_64;
   use type Ada.Strings.Unbounded.Unbounded_String;

   package Format renames Rose.Lists.Format;

   function Decimal (Number : Unsigned.Unsigned_64) return String;
   --  Number in decimal, without a leading space.

   function Is_Negative (Item : Value) return Boolean
   is (Item.Kind = Signed_Field and then Item.Number >= 2 ** 63);

   function Magnitude (Item : Value) return Unsigned.Unsigned_64
   is (if Is_Negative (Item) then (not Item.Number) + 1 else Item.Number);
   --  The absolute value of a number.

   procedure Check_Field
     (Of_Field : Field;
      Type_Id  : Unsigned.Unsigned_64);
   --  Raise Constraint_Error unless Of_Field is a field of the record
   --  Type_Id.

   procedure Check_Writer
     (Item    : Writer;
      Type_Id : Unsigned.Unsigned_64);
   --  Raise Constraint_Error unless Item has started, with a list of the
   --  record Type_Id.

   function Value_Of
     (Of_Field : Field;
      Bytes    : Storage_Array)
      return Value;
   --  The value of Of_Field in Bytes, the encoding of a record.

   ---------
   -- "<" --
   ---------

   function "<" (Left, Right : Value) return Boolean is
   begin
      if Left.Kind /= Right.Kind then
         raise Constraint_Error with "values of different kinds";
      end if;

      case Left.Kind is
         when Unsigned_Field | Boolean_Field | Enumeration_Field =>
            return Left.Number < Right.Number;
         when Signed_Field =>
            if Is_Negative (Left) /= Is_Negative (Right) then
               return Is_Negative (Left);
            elsif Is_Negative (Left) then
               return Magnitude (Left) > Magnitude (Right);
            else
               return Left.Number < Right.Number;
            end if;
         when String_Field =>
            --  UTF-8's bytes are in the order of the code points.
            return Left.Text < Right.Text;
         when Record_Field =>
            raise Constraint_Error with "a record has no order";
      end case;
   end "<";

   ---------
   -- "=" --
   ---------

   overriding function "=" (Left, Right : Value) return Boolean is
   begin
      if Left.Kind /= Right.Kind then
         raise Constraint_Error with "values of different kinds";
      end if;
      return Left.Number = Right.Number and then Left.Text = Right.Text;
   end "=";

   -----------------
   -- Check_Field --
   -----------------

   procedure Check_Field
     (Of_Field : Field;
      Type_Id  : Unsigned.Unsigned_64)
   is
   begin
      if not Of_Field.Valid or else Of_Field.Type_Id /= Type_Id then
         raise Constraint_Error with "a field of another list's record";
      end if;
   end Check_Field;

   ------------------
   -- Check_Writer --
   ------------------

   procedure Check_Writer
     (Item    : Writer;
      Type_Id : Unsigned.Unsigned_64)
   is
   begin
      if not Item.Started or else not Item.Has_Header then
         raise Constraint_Error with "the writer hasn't started";
      elsif Item.Type_Id /= Type_Id then
         raise Constraint_Error with "a record of another list";
      end if;
   end Check_Writer;

   -------------
   -- Decimal --
   -------------

   function Decimal (Number : Unsigned.Unsigned_64) return String is
      Digits_Of : String (1 .. 20);
      First     : Positive := Digits_Of'Last + 1;
      Rest      : Unsigned.Unsigned_64 := Number;
   begin
      loop
         First := First - 1;
         Digits_Of (First) :=
           Character'Val (Character'Pos ('0') + Natural (Rest mod 10));
         Rest := Rest / 10;
         exit when Rest = 0;
      end loop;
      return Digits_Of (First .. Digits_Of'Last);
   end Decimal;

   -------------
   -- Element --
   -------------

   function Element (Position : Cursor) return Element_Type is
   begin
      return (Type_Id => Position.Data.Type_Id,
              Bytes   =>
                Format.To_Vector (Format.Current (Position.Data)));
   end Element;

   ----------
   -- Find --
   ----------

   function Find
     (Position : Cursor;
      Name     : String)
      return Field
   is
      Result : Field;
   begin
      if not Position.Data.Has_Header then
         return Result;
      end if;

      if not Format.Find (Position.Table, Name, Result.Path) then
         raise Unknown_Field with "no field '" & Name & "'";
      end if;

      Result.Valid := True;
      Result.Type_Id := Position.Data.Type_Id;
      Result.Table := Position.Table;
      return Result;
   end Find;

   -----------
   -- Flush --
   -----------

   procedure Flush (Item : in out Writer) is
   begin
      Format.Flush (Item.Data);
   end Flush;

   ---------
   -- Get --
   ---------

   function Get
     (Position : Cursor;
      Of_Field : Field)
      return Value
   is
   begin
      Check_Field (Of_Field, Position.Data.Type_Id);
      return Value_Of (Of_Field, Format.Current (Position.Data));
   end Get;

   ---------
   -- Get --
   ---------

   function Get
     (Item     : Element_Type;
      Of_Field : Field)
      return Value
   is
   begin
      Check_Field (Of_Field, Item.Type_Id);
      return Value_Of (Of_Field, Format.To_Array (Item.Bytes));
   end Get;

   -----------------
   -- Has_Element --
   -----------------

   function Has_Element (Position : Cursor) return Boolean
   is (Position.Data.Present);

   -----------
   -- Image --
   -----------

   function Image (Item : Value) return String is
   begin
      case Item.Kind is
         when Unsigned_Field =>
            return Decimal (Item.Number);
         when Signed_Field =>
            return (if Is_Negative (Item) then "-" else "")
              & Decimal (Magnitude (Item));
         when Boolean_Field =>
            return (if Item.Number = 0 then "False" else "True");
         when Enumeration_Field | String_Field =>
            return Ada.Strings.Unbounded.To_String (Item.Text);
         when Record_Field =>
            return "";
      end case;
   end Image;

   ----------
   -- Kind --
   ----------

   function Kind (Item : Field) return Field_Kind
   is (if Item.Valid
       then Format.Kind_Of (Format.Wire_Of (Item.Table, Item.Path))
       else Unsigned_Field);

   ----------
   -- Name --
   ----------

   function Name (Item : Field) return String
   is (if Item.Valid
       then Ada.Strings.Unbounded.To_String
              (Item.Table.Fields (Item.Path.Indices (Item.Path.Depth)).Name)
       else "");

   ----------
   -- Next --
   ----------

   procedure Next (Position : in out Cursor) is
   begin
      Format.Next (Position.Data);
   end Next;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item : in out Writer;
      From : Cursor'Class)
   is
   begin
      Check_Writer (Item, From.Data.Type_Id);
      Format.Write (Item.Data, Format.Current (From.Data));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put
     (Item  : in out Writer;
      Value : Element_Type)
   is
   begin
      Check_Writer (Item, Value.Type_Id);
      Format.Write (Item.Data, Format.To_Array (Value.Bytes));
   end Put;

   -----------
   -- Start --
   -----------

   procedure Start (Position : in out Cursor) is
   begin
      if Position.Data.Started then
         return;
      end if;
      Format.Start (Position.Data, Keep_Table => True);
      if Position.Data.Has_Header then
         Position.Table :=
           Format.Parse_Table (Format.To_Array (Position.Data.Table));
      end if;
   end Start;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item : in out Writer;
      Like : Cursor'Class)
   is
   begin
      Item.Started := True;
      if Like.Data.Has_Header then
         Item.Has_Header := True;
         Item.Type_Id := Like.Data.Type_Id;
         Format.Write
           (Item.Data,
            Format.Header
              (Like.Data.Type_Id, Format.To_Array (Like.Data.Table)));
      end if;
   end Start;

   ----------------
   -- To_Boolean --
   ----------------

   function To_Boolean (Item : Value) return Boolean is
   begin
      if Item.Kind /= Boolean_Field then
         raise Constraint_Error with "not a Boolean";
      end if;
      return Item.Number /= 0;
   end To_Boolean;

   ----------------
   -- To_Natural --
   ----------------

   function To_Natural (Item : Value) return Natural is
   begin
      if Item.Kind not in Unsigned_Field | Signed_Field
        or else Is_Negative (Item)
        or else Item.Number > Unsigned.Unsigned_64 (Natural'Last)
      then
         raise Constraint_Error with "not a Natural";
      end if;
      return Natural (Item.Number);
   end To_Natural;

   ---------------
   -- To_String --
   ---------------

   function To_String (Item : Value) return String is
   begin
      if Item.Kind /= String_Field then
         raise Constraint_Error with "not a string";
      end if;
      return Ada.Strings.Unbounded.To_String (Item.Text);
   end To_String;

   --------------
   -- Value_Of --
   --------------

   function Value_Of
     (Of_Field : Field;
      Bytes    : Storage_Array)
      return Value
   is
      Wire   : constant Format.Wire_Kind :=
        Format.Wire_Of (Of_Field.Table, Of_Field.Path);
      First  : Storage_Offset;
      Last   : Storage_Offset;
      Result : Value;

      function Word (Offset : Storage_Offset) return Unsigned.Unsigned_64
      is (Unsigned.Unsigned_64 (Format.Get_Word (Bytes, First + Offset)));

   begin
      Format.Locate (Of_Field.Table, Of_Field.Path, Bytes, First, Last);
      Result.Kind := Format.Kind_Of (Wire);

      case Wire is
         when 1 | 5 =>
            Result.Number := Word (0);
         when 2 | 4 =>
            Result.Number := Word (0) or Unsigned.Shift_Left (Word (4), 32);
         when 3 =>
            Result.Number := Word (0);
            if Result.Number >= 2 ** 31 then
               Result.Number := Result.Number or 16#FFFF_FFFF_0000_0000#;
            end if;
         when 6 =>
            Result.Number := Word (0);
            declare
               Description : constant Format.Field_Description :=
                 Of_Field.Table.Fields
                   (Of_Field.Path.Indices (Of_Field.Path.Depth));
            begin
               if Result.Number < Unsigned.Unsigned_64
                                    (Description.Literal_Count)
               then
                  Result.Text := Of_Field.Table.Literals
                    (Description.First_Literal + Natural (Result.Number));
               end if;
            end;
         when 7 =>
            declare
               Text : String (1 .. Natural (Word (0)));
            begin
               for I in Text'Range loop
                  Text (I) :=
                    Character'Val (Bytes (First + 3 + Storage_Offset (I)));
               end loop;
               Result.Text := Ada.Strings.Unbounded.To_Unbounded_String (Text);
            end;
         when 8 =>
            raise Constraint_Error with "field is a record";
      end case;

      pragma Assert (Last >= First);
      return Result;
   end Value_Of;

end Rose.Lists.Any;
