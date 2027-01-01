with Rose.Packages.Lines;
with Rose.Packages.Names;
with Rose.Packages.Sources;
with Rose.Packages.Versions;

package body Rose.Packages.Indexes is

   use Rose.Packages.Lines;

   Header_Lines : constant := 6;

   Withdrawn_Field   : constant := 6;
   Replacement_Field : constant := 7;
   Reason_Field      : constant := 8;

   procedure Check (Item : in out Index);
   --  Check Item's text, and set its problem and its count of versions

   procedure Find_Line
     (Item         : Index;
      Keyword      : String;
      Package_Name : String;
      First        : out Positive;
      Last         : out Natural);
   --  Item.Text (First .. Last) is the line of a valid index that starts
   --  with Keyword and Package_Name, or empty if there is none

   function Header_Keyword (Number : Positive) return String
     with Pre => Number <= Header_Lines;

   function Header_Value
     (Item   : Index;
      Number : Positive)
      return String
     with Pre => Number <= Header_Lines;
   --  The value on line Number of a valid index's header

   function Is_Archive_Of
     (Archive      : String;
      Package_Name : String;
      Version      : String)
      return Boolean;
   --  Archive is the name of that version's archive

   function Is_Reason (Text : String) return Boolean;
   --  Printable ASCII, from 1 to Max_Reason_Length characters, not
   --  starting or ending with a space

   procedure Nth_Line
     (Item   : Index;
      Number : Positive;
      First  : out Positive;
      Last   : out Natural);
   --  Item.Text (First .. Last) is the line of the version at Number

   function Rest_Of
     (Line  : String;
      Index : Positive)
      return String;
   --  The rest of Line from its field at Index: a withdrawn version's
   --  reason, or an about line's summary

   -----------
   -- About --
   -----------

   function About
     (Item         : Indexes.Index;
      Package_Name : String)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Find_Line (Item, "about", Package_Name, First, Last);
      if Last < First then
         return "";
      end if;
      return Rest_Of (Item.Text (First .. Last), 3);
   end About;

   -------------
   -- Archive --
   -------------

   function Archive
     (Item  : Indexes.Index;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return Field (Item.Text (First .. Last), 4);
   end Archive;

   ------------------
   -- Archive_Hash --
   ------------------

   function Archive_Hash
     (Item  : Indexes.Index;
      Index : Positive)
      return Rose.Crypto.SHA_256.Digest
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return To_Digest (Field (Item.Text (First .. Last), 5));
   end Archive_Hash;

   -----------
   -- Check --
   -----------

   procedure Check (Item : in out Index) is

      type Line_Kind is (No_Line, Version_Line, About_Line, Keywords_Line);

      Text           : String renames Item.Text;
      Position       : Positive := Text'First;
      Number         : Natural := 0;
      Line_First     : Positive;
      Line_Last      : Natural;
      Has_Previous   : Boolean := False;
      Previous_First : Positive := 1;
      Previous_Last  : Natural := 0;
      Previous_Kind  : Line_Kind := No_Line;
      Described      : Boolean := False;
      Undescribed    : Boolean := False;

      procedure Check_About_Line (Line : String);
      --  Check Line, an about or a keywords line (#2421)

      procedure Check_Version_Line (Line : String);
      --  Check Line, which should be a version line

      procedure Fail (Kind : Problem_Kind);
      --  Item's first problem is Kind, on line Number

      function Previous_Name return String;
      --  The package of the last version line

      ----------------------
      -- Check_About_Line --
      ----------------------

      procedure Check_About_Line (Line : String) is
         Count : constant Positive := Field_Count (Line);
         Name  : constant String := Field (Line, 2);
      begin
         if Field (Line, 1) = "about" then
            if Count < 3
              or else not Is_Package_Name (Name)
              or else not Manifests.Is_Summary (Rest_Of (Line, 3))
            then
               Fail (Bad_About_Line);
            elsif Previous_Kind /= Version_Line
              or else Name /= Previous_Name
            then
               Fail (Misplaced_About);
            else
               Previous_Kind := About_Line;
            end if;
            return;
         end if;

         if Count not in 3 .. Manifests.Max_Keywords + 2
           or else not Is_Package_Name (Name)
         then
            Fail (Bad_Keywords_Line);
            return;
         end if;

         for I in 3 .. Count loop
            if not Manifests.Is_Keyword (Field (Line, I))
              or else (I > 3
                       and then Field (Line, I - 1) >= Field (Line, I))
            then
               Fail (Bad_Keywords_Line);
               return;
            end if;
         end loop;

         if Previous_Kind /= About_Line or else Name /= Previous_Name then
            Fail (Misplaced_About);
         else
            Previous_Kind := Keywords_Line;
            Described := True;
         end if;
      end Check_About_Line;

      ------------------------
      -- Check_Version_Line --
      ------------------------

      procedure Check_Version_Line (Line : String) is
         Count : constant Positive := Field_Count (Line);
      begin
         if Field (Line, 1) /= "package" then
            Fail (Unknown_Line);
            return;
         end if;

         if Previous_Kind = About_Line then
            Fail (Misplaced_About);
            return;
         end if;

         if not (Count = 5
                 or else (Count >= Reason_Field
                          and then Field (Line, Withdrawn_Field)
                            = "withdrawn"))
           or else not Is_Package_Name (Field (Line, 2))
           or else not Versions.Is_Version (Field (Line, 3))
           or else not Is_Hash (Field (Line, 5))
         then
            Fail (Bad_Version_Line);
            return;
         end if;

         declare
            Name    : constant String := Field (Line, 2);
            Version : constant String := Field (Line, 3);
         begin
            if not Is_Archive_Of (Field (Line, 4), Name, Version) then
               Fail (Wrong_Archive);
               return;
            end if;

            if Count > 5 then
               declare
                  By : constant String :=
                    Field (Line, Replacement_Field);
               begin
                  if By /= "-"
                    and then (not Versions.Is_Version (By)
                              or else Versions.Major_Of (By)
                                /= Versions.Major_Of (Version)
                              or else By = Version)
                  then
                     Fail (Bad_Replacement);
                     return;
                  end if;
               end;

               if not Is_Reason (Rest_Of (Line, Reason_Field)) then
                  Fail (Bad_Reason);
                  return;
               end if;
            end if;

            if Has_Previous then
               declare
                  Previous         : String renames
                    Text (Previous_First .. Previous_Last);
                  Previous_Version : constant String :=
                    Field (Previous, 3);
               begin
                  if Name < Previous_Name
                    or else (Name = Previous_Name
                             and then not Versions.Earlier
                               (Previous_Version, Version))
                  then
                     Fail (Not_Sorted);
                     return;
                  end if;
               end;
            end if;

            --  A package's about and keywords lines follow its last
            --  version, and an index has them for every package or for
            --  none (#2421).

            if Previous_Kind = Keywords_Line and then Name = Previous_Name
            then
               Fail (Misplaced_About);
               return;
            end if;

            if Previous_Kind = Version_Line and then Name /= Previous_Name
            then
               Undescribed := True;
            end if;
         end;

         Has_Previous := True;
         Previous_First := Line'First;
         Previous_Last := Line'Last;
         Previous_Kind := Version_Line;
         Item.Count := Item.Count + 1;
      end Check_Version_Line;

      ----------
      -- Fail --
      ----------

      procedure Fail (Kind : Problem_Kind) is
      begin
         Item.Problem := Kind;
         Item.Line := Number;
      end Fail;

      -------------------
      -- Previous_Name --
      -------------------

      function Previous_Name return String is
      begin
         return Field (Text (Previous_First .. Previous_Last), 2);
      end Previous_Name;

   begin
      Item.Problem := No_Problem;
      Item.Line := 0;
      Item.Count := 0;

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
                  if not Sources.Is_Source_Name (Value) then
                     Fail (Bad_Source);
                     return;
                  end if;
               when 3 =>
                  if not Is_Series (Value) then
                     Fail (Bad_Series);
                     return;
                  end if;
               when 4 =>
                  if not Is_Target (Value) then
                     Fail (Bad_Target);
                     return;
                  end if;
               when 5 =>
                  if not Versions.Is_Number (Value) then
                     Fail (Bad_Sequence);
                     return;
                  end if;
               when others =>
                  if not Is_Published (Value) then
                     Fail (Bad_Published);
                     return;
                  end if;
            end case;
         end;
      end loop;

      while Position <= Text'Last loop
         Next_Line (Text, Position, Line_First, Line_Last);
         Number := Number + 1;

         declare
            Line : String renames Text (Line_First .. Line_Last);
            Kind : constant String := Field (Line, 1);
         begin
            if Kind = "about" or else Kind = "keywords" then
               Check_About_Line (Line);
            else
               Check_Version_Line (Line);
            end if;
         end;

         if Item.Problem /= No_Problem then
            return;
         end if;
      end loop;

      if Previous_Kind = About_Line then
         Fail (Misplaced_About);
         return;
      end if;

      if Described
        and then (Undescribed or else Previous_Kind = Version_Line)
      then
         Number := 0;
         Fail (Missing_About);
         return;
      end if;

      for Index in 1 .. Item.Count loop
         if Is_Withdrawn (Item, Index)
           and then Replacement (Item, Index) /= ""
           and then Find (Item, Package_Name (Item, Index),
                          Replacement (Item, Index)) = 0
         then
            Number := 0;
            Fail (Unknown_Replacement);
            return;
         end if;
      end loop;

      for Left in 1 .. Item.Count loop
         for Right in Left + 1 .. Item.Count loop
            if Package_Name (Item, Left) /= Package_Name (Item, Right)
              and then Names.Lower_Dashed (Package_Name (Item, Left))
                = Names.Lower_Dashed (Package_Name (Item, Right))
            then
               Number := 0;
               Fail (Colliding_Names);
               return;
            end if;
         end loop;
      end loop;
   end Check;

   ---------------------
   -- Check_Signature --
   ---------------------

   function Check_Signature
     (Item      : Index;
      Signature : System.Storage_Elements.Storage_Array;
      Keys      : Rose.Packages.Signatures.Trusted_Key_Array)
      return Rose.Packages.Signatures.Check_Result
   is (Rose.Packages.Signatures.Verify (Item.Text, Signature, Keys));

   ----------
   -- Find --
   ----------

   function Find
     (Item         : Indexes.Index;
      Package_Name : String;
      Version      : String)
      return Natural
   is
   begin
      for Index in 1 .. Item.Count loop
         if Indexes.Package_Name (Item, Index) = Package_Name
           and then Indexes.Version (Item, Index) = Version
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Find;

   ---------------
   -- Find_Line --
   ---------------

   procedure Find_Line
     (Item         : Index;
      Keyword      : String;
      Package_Name : String;
      First        : out Positive;
      Last         : out Natural)
   is
      Position : Positive := Item.Text'First;
   begin
      for Line in 1 .. Header_Lines loop
         Next_Line (Item.Text, Position, First, Last);
      end loop;

      while Position <= Item.Text'Last loop
         Next_Line (Item.Text, Position, First, Last);
         if Field (Item.Text (First .. Last), 1) = Keyword
           and then Field (Item.Text (First .. Last), 2) = Package_Name
         then
            return;
         end if;
      end loop;

      First := 1;
      Last := 0;
   end Find_Line;

   --------------------
   -- Header_Keyword --
   --------------------

   function Header_Keyword (Number : Positive) return String is
   begin
      case Number is
         when 1 => return "format";
         when 2 => return "source";
         when 3 => return "series";
         when 4 => return "target";
         when 5 => return "sequence";
         when others => return "published";
      end case;
   end Header_Keyword;

   ------------------
   -- Header_Value --
   ------------------

   function Header_Value
     (Item   : Index;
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

   -------------------
   -- Is_Archive_Of --
   -------------------

   function Is_Archive_Of
     (Archive      : String;
      Package_Name : String;
      Version      : String)
      return Boolean
   is (Archive = Names.Lower_Dashed (Package_Name) & "-" & Version
                   & ".zip");

   ------------------
   -- Is_Published --
   ------------------

   function Is_Published (Text : String) return Boolean is

      function Digits_At
        (First, Count : Positive)
         return Boolean;
      --  Text has Count decimal digits from its First'th character

      function Value_At
        (First, Count : Positive)
         return Natural
        with Pre => Digits_At (First, Count);
      --  The number of those digits

      ---------------
      -- Digits_At --
      ---------------

      function Digits_At
        (First, Count : Positive)
         return Boolean
      is
      begin
         for I in First .. First + Count - 1 loop
            if Text (Text'First + I - 1) not in '0' .. '9' then
               return False;
            end if;
         end loop;
         return True;
      end Digits_At;

      --------------
      -- Value_At --
      --------------

      function Value_At
        (First, Count : Positive)
         return Natural
      is
         Result : Natural := 0;
      begin
         for I in First .. First + Count - 1 loop
            Result := Result * 10
              + Character'Pos (Text (Text'First + I - 1))
              - Character'Pos ('0');
         end loop;
         return Result;
      end Value_At;

   begin
      if Text'Length /= 20
        or else Text (Text'First + 4) /= '-'
        or else Text (Text'First + 7) /= '-'
        or else Text (Text'First + 10) /= 'T'
        or else Text (Text'First + 13) /= ':'
        or else Text (Text'First + 16) /= ':'
        or else Text (Text'Last) /= 'Z'
        or else not Digits_At (1, 4)
        or else not Digits_At (6, 2)
        or else not Digits_At (9, 2)
        or else not Digits_At (12, 2)
        or else not Digits_At (15, 2)
        or else not Digits_At (18, 2)
      then
         return False;
      end if;

      declare
         Year      : constant Natural := Value_At (1, 4);
         Month     : constant Natural := Value_At (6, 2);
         Day       : constant Natural := Value_At (9, 2);
         Leap      : constant Boolean :=
           Year mod 4 = 0
           and then (Year mod 100 /= 0 or else Year mod 400 = 0);
         Month_End : Natural;
      begin
         if Year < 1970 or else Month not in 1 .. 12 then
            return False;
         end if;

         case Month is
            when 2 =>
               Month_End := (if Leap then 29 else 28);
            when 4 | 6 | 9 | 11 =>
               Month_End := 30;
            when others =>
               Month_End := 31;
         end case;

         return Day in 1 .. Month_End
           and then Value_At (12, 2) < 24
           and then Value_At (15, 2) < 60
           and then Value_At (18, 2) < 60;
      end;
   end Is_Published;

   ---------------
   -- Is_Reason --
   ---------------

   function Is_Reason (Text : String) return Boolean is
   begin
      if Text'Length not in 1 .. Max_Reason_Length
        or else Text (Text'First) = ' '
        or else Text (Text'Last) = ' '
      then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in ' ' .. '~' then
            return False;
         end if;
      end loop;

      return True;
   end Is_Reason;

   ------------------
   -- Is_Withdrawn --
   ------------------

   function Is_Withdrawn
     (Item  : Indexes.Index;
      Index : Positive)
      return Boolean
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return Field_Count (Item.Text (First .. Last)) > 5;
   end Is_Withdrawn;

   -------------
   -- Keyword --
   -------------

   function Keyword
     (Item         : Indexes.Index;
      Package_Name : String;
      Index        : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Find_Line (Item, "keywords", Package_Name, First, Last);
      return Field (Item.Text (First .. Last), Index + 2);
   end Keyword;

   -------------------
   -- Keyword_Count --
   -------------------

   function Keyword_Count
     (Item         : Indexes.Index;
      Package_Name : String)
      return Natural
   is
      First : Positive;
      Last  : Natural;
   begin
      Find_Line (Item, "keywords", Package_Name, First, Last);
      if Last < First then
         return 0;
      end if;
      return Field_Count (Item.Text (First .. Last)) - 2;
   end Keyword_Count;

   ------------
   -- Newest --
   ------------

   function Newest
     (Item         : Indexes.Index;
      Package_Name : String;
      Major        : String)
      return Natural
   is
      Result : Natural := 0;
   begin
      for Index in 1 .. Item.Count loop
         if Indexes.Package_Name (Item, Index) = Package_Name
           and then Versions.Major_Of (Version (Item, Index)) = Major
           and then not Is_Withdrawn (Item, Index)
         then
            Result := Index;
         end if;
      end loop;
      return Result;
   end Newest;

   --------------
   -- Nth_Line --
   --------------

   procedure Nth_Line
     (Item   : Index;
      Number : Positive;
      First  : out Positive;
      Last   : out Natural)
   is
      Position : Positive := Item.Text'First;
      Count    : Natural := 0;
   begin
      for Line in 1 .. Header_Lines loop
         Next_Line (Item.Text, Position, First, Last);
      end loop;

      --  The about and keywords lines come between the versions (#2421).

      loop
         Next_Line (Item.Text, Position, First, Last);
         if Field (Item.Text (First .. Last), 1) = "package" then
            Count := Count + 1;
            exit when Count = Number;
         end if;
      end loop;
   end Nth_Line;

   ------------------
   -- Package_Name --
   ------------------

   function Package_Name
     (Item  : Indexes.Index;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return Field (Item.Text (First .. Last), 2);
   end Package_Name;

   ---------------
   -- Published --
   ---------------

   function Published (Item : Index) return String
   is (Header_Value (Item, 6));

   ------------
   -- Reason --
   ------------

   function Reason
     (Item  : Indexes.Index;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return Rest_Of (Item.Text (First .. Last), Reason_Field);
   end Reason;

   -----------------
   -- Replacement --
   -----------------

   function Replacement
     (Item  : Indexes.Index;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);

      declare
         By : constant String :=
           Field (Item.Text (First .. Last), Replacement_Field);
      begin
         return (if By = "-" then "" else By);
      end;
   end Replacement;

   -------------
   -- Rest_Of --
   -------------

   function Rest_Of
     (Line  : String;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Field_Bounds (Line, Index, First, Last);
      return Line (First .. Line'Last);
   end Rest_Of;

   --------------
   -- Sequence --
   --------------

   function Sequence (Item : Index) return String
   is (Header_Value (Item, 5));

   ------------
   -- Series --
   ------------

   function Series (Item : Index) return String
   is (Header_Value (Item, 3));

   ------------
   -- Source --
   ------------

   function Source (Item : Index) return String
   is (Header_Value (Item, 2));

   ------------
   -- Target --
   ------------

   function Target (Item : Index) return String
   is (Header_Value (Item, 4));

   --------------
   -- To_Index --
   --------------

   function To_Index (Text : String) return Index is
   begin
      return Result : Index (Text'Length) do
         Result.Text := Text;
         Check (Result);
      end return;
   end To_Index;

   -------------
   -- Version --
   -------------

   function Version
     (Item  : Indexes.Index;
      Index : Positive)
      return String
   is
      First : Positive;
      Last  : Natural;
   begin
      Nth_Line (Item, Index, First, Last);
      return Field (Item.Text (First .. Last), 3);
   end Version;

end Rose.Packages.Indexes;
