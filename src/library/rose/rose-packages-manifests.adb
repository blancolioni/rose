with System.Storage_Elements;

with Rose.Packages.Versions;

package body Rose.Packages.Manifests is

   use System.Storage_Elements;

   Line_Feed    : constant Character := Character'Val (10);
   Header_Lines : constant := 7;

   type Entry_Kind is (Command_Entry, File_Entry, Needs_Entry);

   Library_Prefix : constant String := "library/";

   procedure Check (Item : in out Manifest);
   --  Check Item's text, and set its problem and its counts

   function Field
     (Line  : String;
      Index : Positive)
      return String;
   --  The field of Line at Index, counted from 1, or "" if it has fewer

   procedure Field_Bounds
     (Line  : String;
      Index : Positive;
      First : out Positive;
      Last  : out Natural);
   --  Line (First .. Last) is its field at Index; empty if it has fewer

   function Field_Count (Line : String) return Positive;
   --  How many fields Line has: one more than its spaces

   procedure Find_Entry_Line
     (Item  : Manifest;
      Index : Positive;
      First : out Positive;
      Last  : out Natural;
      Caps  : out Boolean);
   --  The line of Item's entry at Index is Item.Text (First .. Last), and
   --  it is the caps file of that line's command if Caps

   function Header_Keyword (Number : Positive) return String
     with Pre => Number <= Header_Lines;

   function Header_Value
     (Item   : Manifest;
      Number : Positive)
      return String
     with Pre => Number <= Header_Lines;
   --  The value on line Number of a valid manifest's header

   function Is_Command_Name (Text : String) return Boolean;
   --  Lower-case letters, digits and "_", in parts joined by "-",
   --  starting with a letter

   function Is_Hash (Text : String) return Boolean;
   --  64 lower-case hexadecimal digits

   function Is_Identifier (Text : String) return Boolean;
   --  A letter, then letters and digits, with single "_"s between them

   function Is_Library_Path (Text : String) return Boolean;
   --  Path parts joined by "/"

   function Is_Package_Name (Text : String) return Boolean;
   --  Identifiers joined by "."

   function Is_Path_Part (Text : String) return Boolean;
   --  Letters, digits and "._+-", not starting with "." or "-"

   function Is_Series (Text : String) return Boolean;
   --  Two numbers joined by "."

   procedure Next_Line
     (Text     : String;
      Position : in out Positive;
      First    : out Positive;
      Last     : out Natural)
     with Pre => Position in Text'Range;
   --  Text (First .. Last) is the line at Position, without its line
   --  feed, and Position moves past the line feed. Text ends with one.

   procedure Nth_Line
     (Item    : Manifest;
      Keyword : String;
      Index   : Positive;
      First   : out Positive;
      Last    : out Natural);
   --  Item.Text (First .. Last) is the entry line at Index among those
   --  whose first field is Keyword

   function To_Digest
     (Hex : String)
      return Rose.Crypto.SHA_256.Digest
     with Pre => Is_Hash (Hex);

   -----------
   -- Check --
   -----------

   procedure Check (Item : in out Manifest) is
      Text           : String renames Item.Text;
      Position       : Positive := Text'First;
      Number         : Natural := 0;
      Line_First     : Positive;
      Line_Last      : Natural;
      Package_First  : Positive := 1;
      Package_Last   : Natural := 0;
      Last_Kind      : Entry_Kind := Command_Entry;
      Has_Previous   : Boolean := False;
      Previous_First : Positive := 1;
      Previous_Last  : Natural := 0;
      Major_First    : Positive := 1;
      Major_Last     : Natural := 0;
      Files          : Natural := 0;

      procedure Fail (Kind : Problem_Kind);
      --  Item's first problem is Kind, on line Number

      ----------
      -- Fail --
      ----------

      procedure Fail (Kind : Problem_Kind) is
      begin
         Item.Problem := Kind;
         Item.Line := Number;
      end Fail;

   begin
      Item.Problem := No_Problem;
      Item.Line := 0;
      Item.Commands := 0;
      Item.Entries := 0;
      Item.Needs := 0;

      if Text'Length = 0 or else Text (Text'Last) /= Line_Feed then
         Fail (No_Final_Line_Feed);
         return;
      end if;

      for Index in 1 .. Header_Lines loop
         if Position > Text'Last then
            Number := 0;
            Fail (Short_Header);
            return;
         end if;

         Next_Line (Text, Position, Line_First, Line_Last);
         Number := Index;

         declare
            Line  : String renames Text (Line_First .. Line_Last);
            Value : constant String := Field (Line, 2);
         begin
            if Field_Count (Line) /= 2
              or else Field (Line, 1) /= Header_Keyword (Index)
            then
               Fail (Bad_Header_Line);
               return;
            end if;

            case Index is
               when 1 =>
                  if Value /= "1" then
                     Fail (Unknown_Format);
                     return;
                  end if;
               when 2 =>
                  if not Is_Package_Name (Value) then
                     Fail (Bad_Package_Name);
                     return;
                  end if;
                  Field_Bounds (Line, 2, Package_First, Package_Last);
               when 3 =>
                  if not Versions.Is_Version (Value) then
                     Fail (Bad_Version);
                     return;
                  end if;
               when 4 =>
                  if not Versions.Is_Number (Value) then
                     Fail (Bad_State);
                     return;
                  end if;
               when 5 =>
                  if not Is_Series (Value) then
                     Fail (Bad_Series);
                     return;
                  end if;
               when 6 =>
                  if not Versions.Is_Number (Value) then
                     Fail (Bad_Level);
                     return;
                  end if;
               when others =>
                  if Value /= "i686" and then Value /= "x86_64" then
                     Fail (Bad_Target);
                     return;
                  end if;
            end case;
         end;
      end loop;

      while Position <= Text'Last loop
         Next_Line (Text, Position, Line_First, Line_Last);
         Number := Number + 1;

         declare
            Line      : String renames Text (Line_First .. Line_Last);
            Count     : constant Positive := Field_Count (Line);
            Keyword   : constant String := Field (Line, 1);
            Kind      : Entry_Kind;
            Key_First : Positive;
            Key_Last  : Natural;
         begin
            if Keyword = "command" then
               Kind := Command_Entry;
            elsif Keyword = "file" then
               Kind := File_Entry;
            elsif Keyword = "needs" then
               Kind := Needs_Entry;
            else
               Fail (Unknown_Line);
               return;
            end if;

            if Kind < Last_Kind then
               Fail (Out_Of_Order);
               return;
            elsif Kind > Last_Kind then
               Last_Kind := Kind;
               Has_Previous := False;
            end if;

            Field_Bounds (Line, 2, Key_First, Key_Last);

            declare
               Key : String renames Text (Key_First .. Key_Last);
            begin
               case Kind is
                  when Command_Entry =>
                     if Count not in 3 .. 4
                       or else not Is_Command_Name (Key)
                       or else not Is_Hash (Field (Line, 3))
                       or else (Count = 4
                                and then not Is_Hash (Field (Line, 4)))
                     then
                        Fail (Bad_Command);
                        return;
                     end if;

                     if Has_Previous
                       and then Key <= Text (Previous_First .. Previous_Last)
                     then
                        Fail (Not_Sorted);
                        return;
                     end if;

                     Item.Commands := Item.Commands + 1;
                     Item.Entries := Item.Entries + Count - 2;

                  when File_Entry =>
                     if Count /= 3
                       or else Key'Length <= Library_Prefix'Length
                       or else Key (Key'First .. Key'First + 7)
                                 /= Library_Prefix
                       or else not Is_Library_Path
                                     (Key (Key'First + 8 .. Key'Last))
                       or else not Is_Hash (Field (Line, 3))
                     then
                        Fail (Bad_File);
                        return;
                     end if;

                     if Has_Previous
                       and then Key <= Text (Previous_First .. Previous_Last)
                     then
                        Fail (Not_Sorted);
                        return;
                     end if;

                     Files := Files + 1;
                     Item.Entries := Item.Entries + 1;

                  when Needs_Entry =>
                     declare
                        Major_Field   : constant String := Field (Line, 3);
                        Version_Field : constant String := Field (Line, 4);
                        This_First    : Positive;
                        This_Last     : Natural;
                     begin
                        if Count /= 4
                          or else not Is_Package_Name (Key)
                          or else not Versions.Is_Major (Major_Field)
                          or else not Versions.Is_Version (Version_Field)
                        then
                           Fail (Bad_Needs);
                           return;
                        end if;

                        if not Versions.In_Major
                          (Version_Field, Major_Field)
                        then
                           Fail (Outside_Major);
                           return;
                        end if;

                        if Key = Text (Package_First .. Package_Last) then
                           Fail (Needs_Itself);
                           return;
                        end if;

                        Field_Bounds (Line, 3, This_First, This_Last);

                        if Has_Previous then
                           declare
                              Previous : String renames
                                Text (Previous_First .. Previous_Last);
                           begin
                              if Key < Previous
                                or else
                                  (Key = Previous
                                   and then Major_Field
                                     <= Text (Major_First .. Major_Last))
                              then
                                 Fail (Not_Sorted);
                                 return;
                              end if;
                           end;
                        end if;

                        Major_First := This_First;
                        Major_Last := This_Last;
                        Item.Needs := Item.Needs + 1;
                     end;
               end case;
            end;

            Has_Previous := True;
            Previous_First := Key_First;
            Previous_Last := Key_Last;
         end;
      end loop;

      if Item.Commands = 0 and then Files = 0 then
         Number := 0;
         Fail (Nothing_To_Install);
      end if;
   end Check;

   ------------------
   -- Command_Name --
   ------------------

   function Command_Name
     (Item  : Manifest;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, "command", Index, First, Last);
      return Field (Item.Text (First .. Last), 2);
   end Command_Name;

   ----------------
   -- Entry_Hash --
   ----------------

   function Entry_Hash
     (Item  : Manifest;
      Index : Positive)
      return Rose.Crypto.SHA_256.Digest
   is
      First : Positive;
      Last  : Natural;
      Caps  : Boolean;
   begin
      Find_Entry_Line (Item, Index, First, Last, Caps);
      return To_Digest
        (Field (Item.Text (First .. Last), (if Caps then 4 else 3)));
   end Entry_Hash;

   ----------------
   -- Entry_Path --
   ----------------

   function Entry_Path
     (Item  : Manifest;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
      Caps  : Boolean;
   begin
      Find_Entry_Line (Item, Index, First, Last, Caps);

      declare
         Line : String renames Item.Text (First .. Last);
         Name : constant String := Field (Line, 2);
      begin
         if Field (Line, 1) = "file" then
            return Name;
         elsif Caps then
            return "bin/" & Name & ".caps";
         else
            return "bin/" & Name;
         end if;
      end;
   end Entry_Path;

   -----------
   -- Field --
   -----------

   function Field
     (Line  : String;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Field_Bounds (Line, Index, First, Last);
      return Line (First .. Last);
   end Field;

   ------------------
   -- Field_Bounds --
   ------------------

   procedure Field_Bounds
     (Line  : String;
      Index : Positive;
      First : out Positive;
      Last  : out Natural)
   is
      Current : Positive := 1;
   begin
      First := Line'First;
      for I in Line'Range loop
         if Line (I) = ' ' then
            if Current = Index then
               Last := I - 1;
               return;
            end if;
            Current := Current + 1;
            First := I + 1;
         end if;
      end loop;

      if Current = Index then
         Last := Line'Last;
      else
         First := Line'First;
         Last := Line'First - 1;
      end if;
   end Field_Bounds;

   -----------------
   -- Field_Count --
   -----------------

   function Field_Count (Line : String) return Positive is
      Count : Positive := 1;
   begin
      for Ch of Line loop
         if Ch = ' ' then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Field_Count;

   ----------------
   -- Find_Entry --
   ----------------

   function Find_Entry
     (Item : Manifest;
      Path : String)
      return Natural
   is
      Text     : String renames Item.Text;
      Position : Positive := Text'First;
      First    : Positive;
      Last     : Natural;
      Count    : Natural := 0;
   begin
      for Index in 1 .. Header_Lines loop
         Next_Line (Text, Position, First, Last);
      end loop;

      while Position <= Text'Last loop
         Next_Line (Text, Position, First, Last);

         declare
            Line    : String renames Text (First .. Last);
            Keyword : constant String := Field (Line, 1);
            Name    : constant String := Field (Line, 2);
         begin
            if Keyword = "command" then
               Count := Count + 1;
               if Path = "bin/" & Name then
                  return Count;
               end if;

               if Field_Count (Line) = 4 then
                  Count := Count + 1;
                  if Path = "bin/" & Name & ".caps" then
                     return Count;
                  end if;
               end if;
            elsif Keyword = "file" then
               Count := Count + 1;
               if Path = Name then
                  return Count;
               end if;
            else
               exit;
            end if;
         end;
      end loop;

      return 0;
   end Find_Entry;

   ---------------------
   -- Find_Entry_Line --
   ---------------------

   procedure Find_Entry_Line
     (Item  : Manifest;
      Index : Positive;
      First : out Positive;
      Last  : out Natural;
      Caps  : out Boolean)
   is
      Text     : String renames Item.Text;
      Position : Positive := Text'First;
      Count    : Natural := 0;
   begin
      Caps := False;

      for Line in 1 .. Header_Lines loop
         Next_Line (Text, Position, First, Last);
      end loop;

      while Position <= Text'Last loop
         Next_Line (Text, Position, First, Last);

         declare
            Line : String renames Text (First .. Last);
         begin
            Count := Count + 1;
            exit when Count = Index;

            if Field (Line, 1) = "command" and then Field_Count (Line) = 4
            then
               Count := Count + 1;
               if Count = Index then
                  Caps := True;
                  exit;
               end if;
            end if;
         end;
      end loop;
   end Find_Entry_Line;

   --------------------
   -- Header_Keyword --
   --------------------

   function Header_Keyword (Number : Positive) return String is
   begin
      case Number is
         when 1 => return "format";
         when 2 => return "package";
         when 3 => return "version";
         when 4 => return "state";
         when 5 => return "series";
         when 6 => return "level";
         when others => return "target";
      end case;
   end Header_Keyword;

   ------------------
   -- Header_Value --
   ------------------

   function Header_Value
     (Item   : Manifest;
      Number : Positive)
      return String
   is
      Position : Positive := Item.Text'First;
      First    : Positive;
      Last     : Natural;
   begin
      for Line in 1 .. Number loop
         Next_Line (Item.Text, Position, First, Last);
      end loop;
      return Field (Item.Text (First .. Last), 2);
   end Header_Value;

   ---------------------
   -- Is_Command_Name --
   ---------------------

   function Is_Command_Name (Text : String) return Boolean is
   begin
      if Text'Length = 0 or else Text (Text'First) not in 'a' .. 'z' then
         return False;
      end if;

      for I in Text'First + 1 .. Text'Last loop
         case Text (I) is
            when 'a' .. 'z' | '0' .. '9' | '_' =>
               null;
            when '-' =>
               if I = Text'Last or else Text (I + 1) = '-' then
                  return False;
               end if;
            when others =>
               return False;
         end case;
      end loop;

      return True;
   end Is_Command_Name;

   -------------
   -- Is_Hash --
   -------------

   function Is_Hash (Text : String) return Boolean is
   begin
      if Text'Length /= 2 * Rose.Crypto.SHA_256.Digest_Length then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' | 'a' .. 'f' then
            return False;
         end if;
      end loop;

      return True;
   end Is_Hash;

   -------------------
   -- Is_Identifier --
   -------------------

   function Is_Identifier (Text : String) return Boolean is
   begin
      if Text'Length = 0
        or else Text (Text'First) not in 'A' .. 'Z' | 'a' .. 'z'
      then
         return False;
      end if;

      for I in Text'First + 1 .. Text'Last loop
         case Text (I) is
            when 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' =>
               null;
            when '_' =>
               if I = Text'Last or else Text (I + 1) = '_' then
                  return False;
               end if;
            when others =>
               return False;
         end case;
      end loop;

      return True;
   end Is_Identifier;

   ---------------------
   -- Is_Library_Path --
   ---------------------

   function Is_Library_Path (Text : String) return Boolean is
      Start : Positive := Text'First;
   begin
      for I in Text'Range loop
         if Text (I) = '/' then
            if not Is_Path_Part (Text (Start .. I - 1)) then
               return False;
            end if;
            Start := I + 1;
         end if;
      end loop;

      return Is_Path_Part (Text (Start .. Text'Last));
   end Is_Library_Path;

   ---------------------
   -- Is_Package_Name --
   ---------------------

   function Is_Package_Name (Text : String) return Boolean is
      Start : Positive := Text'First;
   begin
      for I in Text'Range loop
         if Text (I) = '.' then
            if not Is_Identifier (Text (Start .. I - 1)) then
               return False;
            end if;
            Start := I + 1;
         end if;
      end loop;

      return Is_Identifier (Text (Start .. Text'Last));
   end Is_Package_Name;

   ------------------
   -- Is_Path_Part --
   ------------------

   function Is_Path_Part (Text : String) return Boolean is
   begin
      if Text'Length = 0
        or else Text (Text'First) not in
          'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '+'
      then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in
           'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '_' | '+' | '-'
         then
            return False;
         end if;
      end loop;

      return True;
   end Is_Path_Part;

   ---------------
   -- Is_Series --
   ---------------

   function Is_Series (Text : String) return Boolean is
   begin
      for I in Text'Range loop
         if Text (I) = '.' then
            return Versions.Is_Number (Text (Text'First .. I - 1))
              and then Versions.Is_Number (Text (I + 1 .. Text'Last));
         end if;
      end loop;

      return False;
   end Is_Series;

   -----------
   -- Level --
   -----------

   function Level (Item : Manifest) return String
   is (Header_Value (Item, 6));

   -----------------
   -- Needs_Major --
   -----------------

   function Needs_Major
     (Item  : Manifest;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, "needs", Index, First, Last);
      return Field (Item.Text (First .. Last), 3);
   end Needs_Major;

   -------------------
   -- Needs_Package --
   -------------------

   function Needs_Package
     (Item  : Manifest;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, "needs", Index, First, Last);
      return Field (Item.Text (First .. Last), 2);
   end Needs_Package;

   -------------------
   -- Needs_Version --
   -------------------

   function Needs_Version
     (Item  : Manifest;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, "needs", Index, First, Last);
      return Field (Item.Text (First .. Last), 4);
   end Needs_Version;

   ---------------
   -- Next_Line --
   ---------------

   procedure Next_Line
     (Text     : String;
      Position : in out Positive;
      First    : out Positive;
      Last     : out Natural)
   is
   begin
      First := Position;
      Last := Text'Last;
      for I in Position .. Text'Last loop
         if Text (I) = Line_Feed then
            Last := I - 1;
            exit;
         end if;
      end loop;
      Position := Last + 2;
   end Next_Line;

   --------------
   -- Nth_Line --
   --------------

   procedure Nth_Line
     (Item    : Manifest;
      Keyword : String;
      Index   : Positive;
      First   : out Positive;
      Last    : out Natural)
   is
      Text     : String renames Item.Text;
      Position : Positive := Text'First;
      Count    : Natural := 0;
   begin
      for Line in 1 .. Header_Lines loop
         Next_Line (Text, Position, First, Last);
      end loop;

      while Position <= Text'Last loop
         Next_Line (Text, Position, First, Last);
         if Field (Text (First .. Last), 1) = Keyword then
            Count := Count + 1;
            exit when Count = Index;
         end if;
      end loop;
   end Nth_Line;

   ------------------
   -- Package_Name --
   ------------------

   function Package_Name (Item : Manifest) return String
   is (Header_Value (Item, 2));

   ------------
   -- Series --
   ------------

   function Series (Item : Manifest) return String
   is (Header_Value (Item, 5));

   -----------
   -- State --
   -----------

   function State (Item : Manifest) return String
   is (Header_Value (Item, 4));

   ------------
   -- Target --
   ------------

   function Target (Item : Manifest) return String
   is (Header_Value (Item, 7));

   ---------------
   -- To_Digest --
   ---------------

   function To_Digest
     (Hex : String)
      return Rose.Crypto.SHA_256.Digest
   is
      function Value (Ch : Character) return Storage_Element
      is (if Ch in '0' .. '9'
          then Character'Pos (Ch) - Character'Pos ('0')
          else Character'Pos (Ch) - Character'Pos ('a') + 10);

      Result : Rose.Crypto.SHA_256.Digest;
   begin
      for I in Result'Range loop
         declare
            At_Hex : constant Positive :=
              Hex'First + 2 * Natural (I - Result'First);
         begin
            Result (I) := 16 * Value (Hex (At_Hex))
              + Value (Hex (At_Hex + 1));
         end;
      end loop;
      return Result;
   end To_Digest;

   -----------------
   -- To_Manifest --
   -----------------

   function To_Manifest (Text : String) return Manifest is
   begin
      return Result : Manifest (Text'Length) do
         Result.Text := Text;
         Check (Result);
      end return;
   end To_Manifest;

   -------------
   -- Version --
   -------------

   function Version (Item : Manifest) return String
   is (Header_Value (Item, 3));

end Rose.Packages.Manifests;
