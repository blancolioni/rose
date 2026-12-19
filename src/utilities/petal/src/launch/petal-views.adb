package body Petal.Views is

   use type Interfaces.Unsigned_64;

   type Line_Parts is
      record
         Valid        : Boolean := False;
         --  The line is a view: "view", its source, "as", its target.
         Has_Id       : Boolean := False;
         Id           : Interfaces.Unsigned_64 := 0;
         Is_Default   : Boolean := False;
         Source_First : Positive := 1;
         Source_Last  : Natural := 0;
         Target_First : Positive := 1;
         Target_Last  : Natural := 0;
         Fields_First : Positive := 1;
         Fields_Last  : Natural := 0;
      end record;
   --  A line of the table, by its parts, which are slices of the table.

   function Hex_Digit (Ch : Character) return Integer
   is (case Ch is
          when '0' .. '9' => Character'Pos (Ch) - Character'Pos ('0'),
          when 'A' .. 'F' => Character'Pos (Ch) - Character'Pos ('A') + 10,
          when 'a' .. 'f' => Character'Pos (Ch) - Character'Pos ('a') + 10,
          when others     => -1);

   function Parse
     (Table : String;
      First : Positive;
      Last  : Natural)
      return Line_Parts;
   --  The parts of the line Table (First .. Last).

   function Same_Name (Left, Right : String) return Boolean;
   --  Left and Right are the same name, without regard to case.

   generic
      with function Matches
        (Has_Id : Boolean;
         Id     : Interfaces.Unsigned_64;
         Name   : String)
         return Boolean;
   procedure Search_Columns
     (Table : String;
      Found : out Boolean;
      First : out Positive;
      Last  : out Natural);
   --  Look for the first columns line of Table, "[ID] columns RECORD
   --  FIELDS", whose id and record Match, and give its fields.

   generic
      with function Matches
        (Table : String;
         Parts : Line_Parts)
         return Boolean;
   procedure Search
     (Table  : String;
      Result : out Lookup_Result;
      Parts  : out Line_Parts);
   --  Look for the default views of Table whose line Matches: Result is
   --  No_View for none, Ambiguous for more than one, and Found for one,
   --  whose parts are Parts.

   ----------
   -- Find --
   ----------

   procedure Find
     (Table  : String;
      Source : String;
      Bound  : String;
      Result : out Lookup_Result;
      First  : out Positive;
      Last   : out Natural)
   is
      function Matches
        (Table : String;
         Parts : Line_Parts)
         return Boolean
      is (Same_Name (Table (Parts.Source_First .. Parts.Source_Last), Source)
          and then Same_Name
                     (Table (Parts.Target_First .. Parts.Target_Last),
                      Bound));

      procedure Search_Name is new Search (Matches);

      Parts : Line_Parts;
   begin
      First := 1;
      Last := 0;

      if Same_Name (Source, Bound) then
         Result := Found;
         return;
      end if;

      Search_Name (Table, Result, Parts);
      if Result = Found then
         First := Parts.Fields_First;
         Last := Parts.Fields_Last;
      end if;
   end Find;

   ------------------
   -- Find_Columns --
   ------------------

   procedure Find_Columns
     (Table  : String;
      Source : String;
      Found  : out Boolean;
      First  : out Positive;
      Last   : out Natural)
   is
      function Matches
        (Has_Id : Boolean;
         Id     : Interfaces.Unsigned_64;
         Name   : String)
         return Boolean;

      -------------
      -- Matches --
      -------------

      function Matches
        (Has_Id : Boolean;
         Id     : Interfaces.Unsigned_64;
         Name   : String)
         return Boolean
      is
         pragma Unreferenced (Has_Id, Id);
      begin
         return Same_Name (Name, Source);
      end Matches;

      procedure Search_Name is new Search_Columns (Matches);
   begin
      Search_Name (Table, Found, First, Last);
   end Find_Columns;

   ---------------------
   -- Find_Columns_Id --
   ---------------------

   procedure Find_Columns_Id
     (Table     : String;
      Source_Id : Interfaces.Unsigned_64;
      Found     : out Boolean;
      First     : out Positive;
      Last      : out Natural)
   is
      function Matches
        (Has_Id : Boolean;
         Id     : Interfaces.Unsigned_64;
         Name   : String)
         return Boolean;

      -------------
      -- Matches --
      -------------

      function Matches
        (Has_Id : Boolean;
         Id     : Interfaces.Unsigned_64;
         Name   : String)
         return Boolean
      is
         pragma Unreferenced (Name);
      begin
         return Has_Id and then Id = Source_Id;
      end Matches;

      procedure Search_Id is new Search_Columns (Matches);
   begin
      Search_Id (Table, Found, First, Last);
   end Find_Columns_Id;

   -------------
   -- Find_Id --
   -------------

   procedure Find_Id
     (Table        : String;
      Source_Id    : Interfaces.Unsigned_64;
      Bound        : String;
      Result       : out Lookup_Result;
      First        : out Positive;
      Last         : out Natural;
      Source_First : out Positive;
      Source_Last  : out Natural)
   is
      function Matches
        (Table : String;
         Parts : Line_Parts)
         return Boolean
      is (Parts.Has_Id and then Parts.Id = Source_Id
          and then Same_Name
                     (Table (Parts.Target_First .. Parts.Target_Last),
                      Bound));

      procedure Search_Id is new Search (Matches);

      Parts : Line_Parts;
   begin
      First := 1;
      Last := 0;
      Source_First := 1;
      Source_Last := 0;

      Search_Id (Table, Result, Parts);
      if Result = Found then
         First := Parts.Fields_First;
         Last := Parts.Fields_Last;
         Source_First := Parts.Source_First;
         Source_Last := Parts.Source_Last;
      end if;
   end Find_Id;

   --------------
   -- Id_Value --
   --------------

   function Id_Value (Word : String) return Interfaces.Unsigned_64 is
      Result : Interfaces.Unsigned_64 := 0;
   begin
      for Index in Word'First + 3 .. Word'Last - 1 loop
         if Word (Index) /= '_' then
            Result := Result * 16
              + Interfaces.Unsigned_64 (Hex_Digit (Word (Index)));
         end if;
      end loop;
      return Result;
   end Id_Value;

   -----------
   -- Is_Id --
   -----------

   function Is_Id (Word : String) return Boolean is
      Count : Natural := 0;
   begin
      if Word'Length < 5
        or else Word (Word'First .. Word'First + 2) /= "16#"
        or else Word (Word'Last) /= '#'
      then
         return False;
      end if;

      for Index in Word'First + 3 .. Word'Last - 1 loop
         if Word (Index) = '_' then
            if Index = Word'First + 3 or else Index = Word'Last - 1
              or else Word (Index - 1) = '_'
            then
               return False;
            end if;
         elsif Hex_Digit (Word (Index)) < 0 then
            return False;
         else
            Count := Count + 1;
         end if;
      end loop;

      --  At most 16 digits, so that the id fits in 64 bits.

      return Count in 1 .. 16;
   end Is_Id;

   -----------
   -- Parse --
   -----------

   function Parse
     (Table : String;
      First : Positive;
      Last  : Natural)
      return Line_Parts
   is
      Max_Words : constant := 7;
      Starts    : array (1 .. Max_Words) of Positive := (others => First);
      Ends      : array (1 .. Max_Words) of Natural := (others => 0);
      Count     : Natural := 0;
      Position  : Positive := First;
      Result    : Line_Parts;
      Base      : Natural := 0;
      --  The words before "view": none, or the type id.

      function Word (Index : Positive) return String
      is (Table (Starts (Index) .. Ends (Index)));

   begin

      --  The first words: an optional type id, view, then the source, as,
      --  the target and the start of the fields; or the name of a named
      --  view and of, and then the source.

      while Position <= Last and then Count < Max_Words loop
         if Table (Position) = ' ' then
            Position := Position + 1;
         else
            Count := Count + 1;
            Starts (Count) := Position;
            while Position <= Last and then Table (Position) /= ' ' loop
               Position := Position + 1;
            end loop;
            Ends (Count) := Position - 1;
         end if;
      end loop;

      if Count >= 1 and then Is_Id (Word (1)) then
         Result.Has_Id := True;
         Result.Id := Id_Value (Word (1));
         Base := 1;
      end if;

      if Count < Base + 4 or else Word (Base + 1) /= "view" then
         return (others => <>);
      end if;

      if Word (Base + 3) = "as" then
         Result.Is_Default := True;
         Result.Source_First := Starts (Base + 2);
         Result.Source_Last := Ends (Base + 2);
         Result.Target_First := Starts (Base + 4);
         Result.Target_Last := Ends (Base + 4);
         if Count >= Base + 5 then
            Result.Fields_First := Starts (Base + 5);
            Result.Fields_Last := Last;
         else
            Result.Fields_First := Last + 1;
            Result.Fields_Last := Last;
         end if;
      elsif Word (Base + 3) = "of" and then Count >= Base + 6
        and then Word (Base + 5) = "as"
      then
         Result.Is_Default := False;
         Result.Source_First := Starts (Base + 4);
         Result.Source_Last := Ends (Base + 4);
         Result.Target_First := Starts (Base + 6);
         Result.Target_Last := Ends (Base + 6);
      else
         return (others => <>);
      end if;

      Result.Valid := True;
      return Result;
   end Parse;

   ---------------
   -- Same_Name --
   ---------------

   function Same_Name (Left, Right : String) return Boolean is

      function Lower (Ch : Character) return Character
      is (if Ch in 'A' .. 'Z'
          then Character'Val (Character'Pos (Ch) + 32)
          else Ch);

   begin
      if Left'Length /= Right'Length then
         return False;
      end if;

      for Offset in 0 .. Left'Length - 1 loop
         if Lower (Left (Left'First + Offset))
           /= Lower (Right (Right'First + Offset))
         then
            return False;
         end if;
      end loop;
      return True;
   end Same_Name;

   ------------
   -- Search --
   ------------

   procedure Search
     (Table  : String;
      Result : out Lookup_Result;
      Parts  : out Line_Parts)
   is
      Line_First : Positive := Table'First;
      Line_Last  : Natural;
   begin
      Result := No_View;
      Parts := (others => <>);

      while Line_First <= Table'Last loop
         Line_Last := Line_First;
         while Line_Last <= Table'Last
           and then Table (Line_Last) /= ASCII.LF
         loop
            Line_Last := Line_Last + 1;
         end loop;

         --  Line_Last is the line feed, or one past the end of Table.

         declare
            Line_End : Natural := Line_Last - 1;
         begin
            if Line_End >= Line_First and then Table (Line_End) = ASCII.CR
            then
               Line_End := Line_End - 1;
            end if;

            if Line_End >= Line_First then
               declare
                  Line : constant Line_Parts :=
                    Parse (Table, Line_First, Line_End);
               begin
                  if Line.Valid and then Line.Is_Default
                    and then Matches (Table, Line)
                  then
                     if Result = No_View then
                        Result := Found;
                        Parts := Line;
                     else
                        Result := Ambiguous;
                     end if;
                  end if;
               end;
            end if;
         end;

         Line_First := Line_Last + 1;
      end loop;

      if Result /= Found then
         Parts := (others => <>);
      end if;
   end Search;

   --------------------
   -- Search_Columns --
   --------------------

   procedure Search_Columns
     (Table : String;
      Found : out Boolean;
      First : out Positive;
      Last  : out Natural)
   is
      Line_First : Positive := Table'First;
      Line_Last  : Natural;

      procedure Look (Line_Start : Positive; Line_End : Natural);
      --  Look at the line Table (Line_Start .. Line_End).

      ----------
      -- Look --
      ----------

      procedure Look (Line_Start : Positive; Line_End : Natural) is
         Max_Words : constant := 5;
         Starts    : array (1 .. Max_Words) of Positive :=
           (others => Line_Start);
         Ends      : array (1 .. Max_Words) of Natural := (others => 0);
         Count     : Natural := 0;
         Position  : Positive := Line_Start;
         Base      : Natural := 0;
         Has_Id    : Boolean := False;
         Id        : Interfaces.Unsigned_64 := 0;

         function Word (Index : Positive) return String
         is (Table (Starts (Index) .. Ends (Index)));

      begin
         while Position <= Line_End and then Count < Max_Words loop
            if Table (Position) = ' ' then
               Position := Position + 1;
            else
               Count := Count + 1;
               Starts (Count) := Position;
               while Position <= Line_End and then Table (Position) /= ' '
               loop
                  Position := Position + 1;
               end loop;
               Ends (Count) := Position - 1;
            end if;
         end loop;

         if Count >= 1 and then Is_Id (Word (1)) then
            Has_Id := True;
            Id := Id_Value (Word (1));
            Base := 1;
         end if;

         if Count = Base + 3
           and then Word (Base + 1) = "columns"
           and then Matches (Has_Id, Id, Word (Base + 2))
         then
            Found := True;
            First := Starts (Base + 3);
            Last := Ends (Base + 3);
         end if;
      end Look;

   begin
      Found := False;
      First := 1;
      Last := 0;

      while Line_First <= Table'Last and then not Found loop
         Line_Last := Line_First;
         while Line_Last <= Table'Last
           and then Table (Line_Last) /= ASCII.LF
         loop
            Line_Last := Line_Last + 1;
         end loop;

         declare
            Line_End : Natural := Line_Last - 1;
         begin
            if Line_End >= Line_First and then Table (Line_End) = ASCII.CR
            then
               Line_End := Line_End - 1;
            end if;
            if Line_End >= Line_First then
               Look (Line_First, Line_End);
            end if;
         end;

         Line_First := Line_Last + 1;
      end loop;
   end Search_Columns;

end Petal.Views;
