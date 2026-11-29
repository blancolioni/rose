with Ada.Strings.Unbounded;
with Interfaces;

with Rose.Lists.Json;

package body Rose.Lists.Text is

   use Ada.Strings.Unbounded;
   use Rose.Lists.Format;
   use Rose.Lists.Json;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   subtype Unsigned_32 is Interfaces.Unsigned_32;

   function Get_Word_64
     (Buffer : Storage_Array;
      Index  : Storage_Offset)
      return Unsigned_64
   is (Unsigned_64 (Get_Word (Buffer, Index))
       or Interfaces.Shift_Left (Unsigned_64 (Get_Word (Buffer, Index + 4)),
                                 32));

   function Field_Length
     (Wire  : Wire_Kind;
      Bytes : Storage_Array;
      Index : Storage_Offset)
      return Storage_Count;
   --  The length of a field of kind Wire whose encoding starts at Index.
   --  Raises Format_Error if Bytes ends first.

   procedure Need
     (Bytes : Storage_Array;
      First : Storage_Offset;
      Count : Storage_Count);
   --  Raise Format_Error unless Bytes has Count bytes from First.

   ------------------
   -- Field_Length --
   ------------------

   function Field_Length
     (Wire  : Wire_Kind;
      Bytes : Storage_Array;
      Index : Storage_Offset)
      return Storage_Count
   is
      Result : Storage_Count;
   begin
      case Wire is
         when 1 | 3 | 5 | 6 =>
            Result := 4;
         when 2 | 4 =>
            Result := 8;
         when 7 =>
            Need (Bytes, Index, 4);
            Result := 4 + Padded (Storage_Count (Get_Word (Bytes, Index)));
         when 8 =>
            Need (Bytes, Index, 4);
            Result := Record_Length (Bytes, Index);
            if Result < 4 then
               raise Format_Error with "a record's length is too small";
            end if;
      end case;
      Need (Bytes, Index, Result);
      return Result;
   end Field_Length;

   -----------
   -- Image --
   -----------

   function Image
     (Table : Text_Table;
      Item  : Storage_Array)
      return String
   is
      Result : Unbounded_String;

      procedure Put_Record
        (First_Field : Positive;
         Count       : Natural;
         Record_At   : Storage_Offset);
      --  The record at Item (Record_At), whose fields are
      --  Table.Fields.Fields (First_Field .. First_Field + Count - 1).

      ----------------
      -- Put_Record --
      ----------------

      procedure Put_Record
        (First_Field : Positive;
         Count       : Natural;
         Record_At   : Storage_Offset)
      is
         Offset : Storage_Offset := Record_At + 4;
         Given  : Natural;
      begin
         Need (Item, Record_At, 4);
         Need (Item, Record_At, Record_Length (Item, Record_At));
         Given := Natural'Min (Count, Record_Count (Item, Record_At));

         Append (Result, '{');
         for Index in First_Field .. First_Field + Given - 1 loop
            declare
               Field  : constant Field_Description :=
                 Table.Fields.Fields (Index);
               Length : constant Storage_Count :=
                 Field_Length (Field.Wire, Item, Offset);
               Word   : Unsigned_32;
            begin
               if Index > First_Field then
                  Append (Result, ',');
               end if;
               Append_String (Result, To_String (Field.Name));
               Append (Result, ':');

               case Field.Wire is
                  when 1 =>
                     Append (Result, Unsigned_Text
                               (Unsigned_64 (Get_Word (Item, Offset))));
                  when 2 =>
                     Append (Result,
                             Unsigned_Text (Get_Word_64 (Item, Offset)));
                  when 3 =>
                     Word := Get_Word (Item, Offset);
                     if Word < 16#8000_0000# then
                        Append (Result, Unsigned_Text (Unsigned_64 (Word)));
                     else
                        Append (Result, '-');
                        Append (Result, Unsigned_Text
                                  (Unsigned_64 (not Word) + 1));
                     end if;
                  when 4 =>
                     declare
                        Value : constant Unsigned_64 :=
                          Get_Word_64 (Item, Offset);
                     begin
                        if Value < 16#8000_0000_0000_0000# then
                           Append (Result, Unsigned_Text (Value));
                        else
                           Append (Result, '-');
                           Append (Result, Unsigned_Text ((not Value) + 1));
                        end if;
                     end;
                  when 5 =>
                     Append (Result,
                             (if Get_Word (Item, Offset) = 0
                              then "false" else "true"));
                  when 6 =>
                     Word := Get_Word (Item, Offset);
                     if Word >= Unsigned_32 (Field.Literal_Count) then
                        raise Format_Error with
                          "field " & To_String (Field.Name)
                          & " has no literal " & Unsigned_Text
                          (Unsigned_64 (Word));
                     end if;
                     Append_String
                       (Result,
                        To_String (Table.Fields.Literals
                                     (Field.First_Literal
                                      + Natural (Word))));
                  when 7 =>
                     declare
                        Text_Length : constant Storage_Count :=
                          Storage_Count (Get_Word (Item, Offset));
                        Text        : String (1 .. Natural (Text_Length));
                     begin
                        for I in Text'Range loop
                           Text (I) := Character'Val
                             (Item (Offset + 3 + Storage_Offset (I)));
                        end loop;
                        Append_String (Result, Text);
                     end;
                  when 8 =>
                     Put_Record (Field.First_Child, Field.Child_Count,
                                 Offset);
               end case;

               Offset := Offset + Length;
            end;
         end loop;
         Append (Result, '}');
      end Put_Record;

   begin
      Put_Record (1, Table.Fields.Top_Count, Item'First);
      return To_String (Result);
   end Image;

   ----------
   -- Need --
   ----------

   procedure Need
     (Bytes : Storage_Array;
      First : Storage_Offset;
      Count : Storage_Count)
   is
   begin
      if First < Bytes'First or else First + Count - 1 > Bytes'Last then
         raise Format_Error with "a record is cut short";
      end if;
   end Need;

   --------------
   -- To_Table --
   --------------

   function To_Table (Fields : Storage_Array) return Text_Table is
   begin
      return (Fields => Parse_Table (Fields));
   end To_Table;

   -----------
   -- Value --
   -----------

   function Value
     (Table    : Text_Table;
      Text     : String;
      Defaults : Storage_Array;
      Required : String)
      return Storage_Array
   is
      S : Scanner (Text'Length);

      Has_Defaults : constant Boolean := Defaults'Length > 0;

      function Is_Required (Name : String) return Boolean;
      --  True if Required names the field Name, a dotted path.

      function Parse_Record
        (First_Field : Positive;
         Count       : Natural;
         Prefix      : String;
         Where       : Path)
         return Storage_Array;
      --  The encoding of the object at Index, a record whose fields are
      --  Table.Fields.Fields (First_Field .. First_Field + Count - 1).
      --  Prefix is its dotted name and a dot, or "" for the record
      --  itself, and Where its path, for finding its defaults.

      -----------------
      -- Is_Required --
      -----------------

      function Is_Required (Name : String) return Boolean is
         Key : constant String := Name & " ";
      begin
         if not Has_Defaults then
            return True;
         end if;
         for I in Required'First .. Required'Last - Key'Length + 1 loop
            if Required (I .. I + Key'Length - 1) = Key
              and then (I = Required'First or else Required (I - 1) = ' ')
            then
               return True;
            end if;
         end loop;
         return False;
      end Is_Required;

      ------------------
      -- Parse_Record --
      ------------------

      function Parse_Record
        (First_Field : Positive;
         Count       : Natural;
         Prefix      : String;
         Where       : Path)
         return Storage_Array
      is
         type Field_Values is array (1 .. Count) of Byte_Vectors.Vector;
         Values : Field_Values;
         Seen   : array (1 .. Count) of Boolean := (others => False);

         function Field_Path (Position : Positive) return Path;
         --  The path of the Position'th field.

         function Parse_Field
           (Field : Field_Description;
            Name  : String;
            Child : Path)
            return Storage_Array;
         --  The encoding of the value at Index, for Field.

         ----------------
         -- Field_Path --
         ----------------

         function Field_Path (Position : Positive) return Path is
            Result : Path := Where;
         begin
            if Result.Depth = Max_Depth then
               raise Format_Error with "records nested too deeply";
            end if;
            Result.Depth := Result.Depth + 1;
            Result.Indices (Result.Depth) := First_Field + Position - 1;
            return Result;
         end Field_Path;

         -----------------
         -- Parse_Field --
         -----------------

         function Parse_Field
           (Field : Field_Description;
            Name  : String;
            Child : Path)
            return Storage_Array
         is
            Result : Storage_Array (1 .. 8);
            Last   : Storage_Offset := 0;

            procedure Number (Bits : Positive; Signed : Boolean);
            --  A number for a field of Bits bits, into Result.

            ------------
            -- Number --
            ------------

            procedure Number (Bits : Positive; Signed : Boolean) is
               Negative : Boolean;
               Value    : Unsigned_64;
               Word     : Unsigned_64;
               Limit    : constant Unsigned_64 :=
                 (if Bits = 64 then Unsigned_64'Last
                  else 2 ** Bits - 1);
            begin
               Parse_Number (S, Negative, Value);
               if Signed then
                  if (Negative and then Value > (Limit / 2) + 1)
                    or else (not Negative and then Value > Limit / 2)
                  then
                     raise Format_Error with
                       "field " & Name & " is out of range";
                  end if;
                  Word := (if Negative then (not Value) + 1 else Value);
               else
                  if (Negative and then Value /= 0) or else Value > Limit
                  then
                     raise Format_Error with
                       "field " & Name & " is out of range";
                  end if;
                  Word := Value;
               end if;

               Put_Word (Result, Last, Unsigned_32 (Word and 16#FFFF_FFFF#));
               if Bits = 64 then
                  Put_Word (Result, Last,
                            Unsigned_32 (Interfaces.Shift_Right (Word, 32)));
               end if;
            end Number;

         begin
            Skip_Space (S);
            case Field.Wire is
               when 1 =>
                  Number (32, False);
               when 2 =>
                  Number (64, False);
               when 3 =>
                  Number (32, True);
               when 4 =>
                  Number (64, True);
               when 5 =>
                  if S.Index + 3 <= S.Last
                    and then S.Text (S.Index .. S.Index + 3) = "true"
                  then
                     S.Index := S.Index + 4;
                     Put_Word (Result, Last, 1);
                  elsif S.Index + 4 <= S.Last
                    and then S.Text (S.Index .. S.Index + 4) = "false"
                  then
                     S.Index := S.Index + 5;
                     Put_Word (Result, Last, 0);
                  else
                     raise Format_Error with
                       "field " & Name & " is true or false";
                  end if;
               when 6 =>
                  if Peek (S) /= '"' then
                     raise Format_Error with
                       "field " & Name & " is an enumeration literal";
                  end if;
                  declare
                     Literal : constant String := Key (Parse_String (S));
                  begin
                     for I in 1 .. Field.Literal_Count loop
                        if To_String
                          (Table.Fields.Literals (Field.First_Literal + I - 1))
                          = Literal
                        then
                           Put_Word (Result, Last, Unsigned_32 (I - 1));
                           return Result (1 .. Last);
                        end if;
                     end loop;
                     raise Format_Error with
                       "field " & Name & " has no literal " & Literal;
                  end;
               when 7 =>
                  if Peek (S) /= '"' then
                     raise Format_Error with
                       "field " & Name & " is a string";
                  end if;
                  declare
                     Item   : constant String := Parse_String (S);
                     Length : constant Storage_Count := Item'Length;
                     Bytes  : Storage_Array (1 .. 4 + Padded (Length)) :=
                       (others => 0);
                     Index  : Storage_Offset := 0;
                  begin
                     Put_Word (Bytes, Index, Unsigned_32 (Length));
                     for I in Item'Range loop
                        Bytes (4 + Storage_Offset (I - Item'First + 1)) :=
                          Character'Pos (Item (I));
                     end loop;
                     return Bytes;
                  end;
               when 8 =>
                  if Peek (S) /= '{' then
                     raise Format_Error with
                       "field " & Name & " is a record";
                  end if;
                  return Parse_Record
                    (Field.First_Child, Field.Child_Count,
                     Name & ".", Child);
            end case;
            return Result (1 .. Last);
         end Parse_Field;

      begin
         Expect (S, '{');
         Skip_Space (S);
         if Peek (S) /= '}' then
            loop
               declare
                  Member : constant String := Key (Parse_String (S));
                  Found  : Natural := 0;
               begin
                  Expect (S, ':');
                  for I in 1 .. Count loop
                     if To_String
                       (Table.Fields.Fields (First_Field + I - 1).Name)
                       = Member
                     then
                        Found := I;
                        exit;
                     end if;
                  end loop;

                  if Found = 0 then
                     Skip_Value (S);
                  elsif Seen (Found) then
                     raise Format_Error with
                       "field " & Prefix & Member & " is given twice";
                  else
                     Seen (Found) := True;
                     Values (Found) := To_Vector
                       (Parse_Field
                          (Table.Fields.Fields (First_Field + Found - 1),
                           Prefix & Member, Field_Path (Found)));
                  end if;
               end;
               Skip_Space (S);
               exit when Peek (S) = '}';
               Expect (S, ',');
            end loop;
         end if;
         S.Index := S.Index + 1;

         for I in 1 .. Count loop
            if not Seen (I) then
               declare
                  Name  : constant String :=
                    Prefix
                    & To_String (Table.Fields.Fields (First_Field + I - 1)
                                 .Name);
                  First : Storage_Offset;
                  Last  : Storage_Offset;
               begin
                  if Is_Required (Name) then
                     raise Format_Error with "field " & Name & " is missing";
                  end if;
                  Locate (Table.Fields, Field_Path (I), Defaults,
                          First, Last);
                  Values (I) := To_Vector (Defaults (First .. Last));
               end;
            end if;
         end loop;

         declare
            Fields : Byte_Vectors.Vector;
         begin
            for Value of Values loop
               Fields.Append (Value);
            end loop;
            return Join_Record (Count, To_Array (Fields));
         end;
      end Parse_Record;

   begin
      S.Text := Text;
      declare
         Result : constant Storage_Array :=
           Parse_Record (1, Table.Fields.Top_Count, "", (others => <>));
      begin
         Finish (S);
         return Result;
      end;
   end Value;

   -----------
   -- Value --
   -----------

   function Value
     (Table : Text_Table;
      Text  : String)
      return Storage_Array
   is
      No_Defaults : constant Storage_Array (1 .. 0) := (others => 0);
   begin
      return Value (Table, Text, No_Defaults, "");
   end Value;

end Rose.Lists.Text;
