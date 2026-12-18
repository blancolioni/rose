package body Rose.Lists.Any.Views is

   use System.Storage_Elements;
   use type Unsigned.Unsigned_64;

   package Format renames Rose.Lists.Format;

   function Constant_Bytes
     (Bound    : Format.Table;
      Index    : Positive;
      Literal  : String)
      return Storage_Array;
   --  The encoding of Literal as the field Index of the bound record.

   function Trim (Text : String) return String;
   --  Text without spaces at either end.

   --------------------
   -- Constant_Bytes --
   --------------------

   function Constant_Bytes
     (Bound    : Format.Table;
      Index    : Positive;
      Literal  : String)
      return Storage_Array
   is
      Description : constant Format.Field_Description :=
        Bound.Fields (Index);
      Key         : constant String := Format.Key (Literal);
      Number      : Unsigned.Unsigned_64 := 0;
      Negative    : Boolean := False;

      function Word (Value : Unsigned.Unsigned_64) return Storage_Array;
      --  Value's low word, little-endian.

      ----------
      -- Word --
      ----------

      function Word (Value : Unsigned.Unsigned_64) return Storage_Array is
         Result : Storage_Array (1 .. 4);
         Last   : Storage_Offset := 0;
      begin
         Format.Put_Word
           (Result, Last, Unsigned.Unsigned_32 (Value and 16#FFFF_FFFF#));
         return Result;
      end Word;

   begin
      case Description.Wire is
         when 1 .. 4 =>
            for I in Literal'Range loop
               if I = Literal'First and then Literal (I) = '-' then
                  Negative := True;
               elsif Literal (I) in '0' .. '9' then
                  Number := Number * 10
                    + Character'Pos (Literal (I)) - Character'Pos ('0');
               elsif Literal (I) /= '_' then
                  raise Constraint_Error with "not a number: " & Literal;
               end if;
            end loop;
            if Negative then
               Number := (not Number) + 1;
            end if;
            if Description.Wire in 1 | 3 then
               return Word (Number);
            else
               return Word (Number) & Word (Unsigned.Shift_Right (Number, 32));
            end if;

         when 5 =>
            if Key = "true" then
               return Word (1);
            elsif Key = "false" then
               return Word (0);
            end if;
            raise Constraint_Error with "not a Boolean: " & Literal;

         when 6 =>
            for L in 1 .. Description.Literal_Count loop
               if Ada.Strings.Unbounded.To_String
                    (Bound.Literals (Description.First_Literal + L - 1))
                 = Key
               then
                  return Word (Unsigned.Unsigned_64 (L - 1));
               end if;
            end loop;
            raise Constraint_Error with "not a literal: " & Literal;

         when 7 =>
            if Literal'Length < 2
              or else Literal (Literal'First) /= '"'
              or else Literal (Literal'Last) /= '"'
            then
               raise Constraint_Error with "not a string: " & Literal;
            end if;
            declare
               Text   : constant String :=
                 Literal (Literal'First + 1 .. Literal'Last - 1);
               Result : Storage_Array
                 (1 .. 4 + Format.Padded (Text'Length)) := (others => 0);
               Last   : Storage_Offset := 0;
            begin
               Format.Put_Word
                 (Result, Last, Unsigned.Unsigned_32 (Text'Length));
               for Ch of Text loop
                  Last := Last + 1;
                  Result (Last) := Character'Pos (Ch);
               end loop;
               return Result;
            end;

         when 8 =>
            raise Constraint_Error with "a record field has no constant";
      end case;
   end Constant_Bytes;

   ---------
   -- Set --
   ---------

   procedure Set
     (Position : in out Cursor;
      Mapping  : String)
   is
      Default : Target;
      pragma Warnings (Off, Default);
      --  Target's defaults, as idle declares them.
      Start   : Positive := Mapping'First;
   begin
      Position.View.Table := Format.Parse_Table (Fields);
      declare
         Bytes : Storage_Array (1 .. Encoded_Length (Default));
         Last  : Storage_Offset := 0;
      begin
         Encode (Default, Bytes, Last);
         Position.View.Default := Format.To_Vector (Bytes);
      end;
      Position.View.Entries.Clear;

      --  An empty list has no record to read through the view.

      if not Position.Data.Has_Header then
         return;
      end if;

      for Index in Mapping'First .. Mapping'Last + 1 loop
         if Index > Mapping'Last or else Mapping (Index) = ';' then
            declare
               Item   : constant String := Trim (Mapping (Start .. Index - 1));
               Equals : Natural := 0;
            begin
               for I in Item'Range loop
                  if Item (I) = '=' then
                     Equals := I;
                     exit;
                  end if;
               end loop;

               if Item'Length > 0 then
                  if Equals = 0 then
                     raise Constraint_Error with "not a view: " & Item;
                  end if;

                  declare
                     Is_Constant : constant Boolean :=
                       Equals > Item'First and then Item (Equals - 1) = ':';
                     Is_Arrow    : constant Boolean :=
                       not Is_Constant
                       and then Equals < Item'Last
                       and then Item (Equals + 1) = '>';
                     --  idle writes "Name => Path" in //system/views;
                     --  "Name = Path" means the same.
                     Name_Last   : constant Natural :=
                       Equals - (if Is_Constant then 2 else 1);
                     Name        : constant String :=
                       Trim (Item (Item'First .. Name_Last));
                     Given       : constant String :=
                       Trim (Item ((if Is_Arrow then Equals + 2
                                    else Equals + 1) .. Item'Last));
                     Field_Path  : Format.Path;
                     Source      : Format.Path;
                     Result      : View_Entry;
                  begin
                     if not Format.Find
                              (Position.View.Table, Name, Field_Path)
                       or else Field_Path.Depth /= 1
                     then
                        raise Constraint_Error with
                          "the bound has no field " & Name;
                     end if;
                     Result.Target := Field_Path.Indices (1);

                     if Is_Constant then
                        Result.Bytes := Format.To_Vector
                          (Constant_Bytes
                             (Position.View.Table, Result.Target, Given));
                        Position.View.Entries.Append (Result);
                     elsif Format.Find (Position.Table, Given, Source) then
                        Result.Is_Source := True;
                        Result.Source := Source;
                        Position.View.Entries.Append (Result);
                     end if;

                     --  A field the list's record doesn't have keeps the
                     --  bound's default.
                  end;
               end if;
               Start := Index + 1;
            end;
         end if;
      end loop;
   end Set;

   ---------------
   -- To_Target --
   ---------------

   function To_Target (Position : Cursor) return Target is
      View    : View_Data renames Position.View;
      Current : constant Storage_Array := Format.Current (Position.Data);
      Default : constant Storage_Array := Format.To_Array (View.Default);
      Joined  : Format.Byte_Vectors.Vector;
   begin
      for Index in 1 .. View.Table.Top_Count loop
         declare
            Found : Boolean := False;
         begin
            for Item of View.Entries loop
               if Item.Target = Index then
                  Found := True;
                  if Item.Is_Source then
                     Joined.Append
                       (Format.To_Vector
                          (Format.Field_Bytes
                             (Position.Table, Item.Source, Current)));
                  else
                     Joined.Append (Item.Bytes);
                  end if;
                  exit;
               end if;
            end loop;

            if not Found then
               Joined.Append
                 (Format.To_Vector
                    (Format.Field_Bytes
                       (View.Table,
                        (Depth   => 1,
                         Indices => (1 => Index, others => 0)),
                        Default)));
            end if;
         end;
      end loop;

      declare
         Bytes  : constant Storage_Array :=
           Format.Join_Record
             (View.Table.Top_Count, Format.To_Array (Joined));
         Last   : Storage_Offset := 0;
         Result : Target;
      begin
         Decode (Bytes, Last, Result);
         return Result;
      exception
         when Constraint_Error =>
            raise Format_Error with "record does not decode through view";
      end;
   end To_Target;

   ----------
   -- Trim --
   ----------

   function Trim (Text : String) return String is
      First : Positive := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then Text (First) = ' ' loop
         First := First + 1;
      end loop;
      while Last >= First and then Text (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      return Text (First .. Last);
   end Trim;

end Rose.Lists.Any.Views;
