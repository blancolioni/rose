package body Rose.Packages.Versions is

   type Slice is
      record
         First : Positive;
         Last  : Natural;
      end record;
   --  Text (First .. Last), of the version being looked at

   type Slice_Array is array (Positive range <>) of Slice;

   type Rank is range 0 .. 3;
   Development_Rank : constant Rank := 0;
   Nightly_Rank     : constant Rank := 1;
   Candidate_Rank   : constant Rank := 2;
   Release_Rank     : constant Rank := 3;

   type Version_Parts is
      record
         Major, Minor, Patch : Slice;
         Kind                : Rank;
         Candidate           : Slice;
         --  N of -rcN, or YYYYMMDD of -dev.YYYYMMDD; empty for another
         --  kind
      end record;

   function Is_Date (Text : String) return Boolean;
   --  Eight digits, YYYYMMDD, with a month from 01 to 12 and a day from 01
   --  to 31

   procedure Split
     (Text  : String;
      Parts : out Version_Parts;
      Valid : out Boolean);
   --  Text's numbers and kind, if Valid, which is whether Text is a
   --  version

   -------------
   -- Earlier --
   -------------

   function Earlier
     (Left, Right : String)
      return Boolean
   is
      L, R    : Version_Parts;
      L_Valid : Boolean;
      R_Valid : Boolean;

      function Number_Of (Text : String; Part : Slice) return String
      is (Text (Part.First .. Part.Last));

      function Less (Left_Part, Right_Part : Slice) return Boolean
      is (Number_Less (Number_Of (Left, Left_Part),
                       Number_Of (Right, Right_Part)));

      function Same (Left_Part, Right_Part : Slice) return Boolean
      is (Number_Of (Left, Left_Part) = Number_Of (Right, Right_Part));

   begin
      Split (Left, L, L_Valid);
      Split (Right, R, R_Valid);
      pragma Assert (L_Valid and then R_Valid);

      if not Same (L.Major, R.Major) then
         return Less (L.Major, R.Major);
      elsif not Same (L.Minor, R.Minor) then
         return Less (L.Minor, R.Minor);
      elsif not Same (L.Patch, R.Patch) then
         return Less (L.Patch, R.Patch);
      elsif L.Kind /= R.Kind then
         return L.Kind < R.Kind;
      elsif L.Kind = Candidate_Rank then
         return Less (L.Candidate, R.Candidate);
      elsif L.Kind = Nightly_Rank then

         --  Two dates of eight digits compare as their digits do.

         return Number_Of (Left, L.Candidate)
           < Number_Of (Right, R.Candidate);
      else
         return False;
      end if;
   end Earlier;

   -------------
   -- Is_Date --
   -------------

   function Is_Date (Text : String) return Boolean is
   begin
      if Text'Length /= 8 then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return False;
         end if;
      end loop;

      declare
         Month : constant String := Text (Text'First + 4 .. Text'First + 5);
         Day   : constant String := Text (Text'First + 6 .. Text'Last);
      begin
         return Month in "01" | "02" | "03" | "04" | "05" | "06"
                       | "07" | "08" | "09" | "10" | "11" | "12"
           and then Day >= "01" and then Day <= "31";
      end;
   end Is_Date;

   --------------------
   -- Is_Development --
   --------------------

   function Is_Development (Version : String) return Boolean is
      Parts : Version_Parts;
      Valid : Boolean;
   begin
      Split (Version, Parts, Valid);
      return Valid
        and then Parts.Kind in Development_Rank | Nightly_Rank;
   end Is_Development;

   --------------
   -- Is_Major --
   --------------

   function Is_Major (Text : String) return Boolean is
   begin
      if Text'Length > 2
        and then Text (Text'First .. Text'First + 1) = "0."
      then
         return Is_Number (Text (Text'First + 2 .. Text'Last));
      else
         return Is_Number (Text) and then Text /= "0";
      end if;
   end Is_Major;

   ----------------
   -- Is_Nightly --
   ----------------

   function Is_Nightly (Version : String) return Boolean is
      Parts : Version_Parts;
      Valid : Boolean;
   begin
      Split (Version, Parts, Valid);
      return Valid and then Parts.Kind = Nightly_Rank;
   end Is_Nightly;

   ---------------
   -- Is_Number --
   ---------------

   function Is_Number (Text : String) return Boolean is
   begin
      if Text'Length = 0
        or else (Text'Length > 1 and then Text (Text'First) = '0')
      then
         return False;
      end if;

      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return False;
         end if;
      end loop;

      return True;
   end Is_Number;

   ----------------
   -- Is_Version --
   ----------------

   function Is_Version (Text : String) return Boolean is
      Parts : Version_Parts;
      Valid : Boolean;
   begin
      Split (Text, Parts, Valid);
      return Valid;
   end Is_Version;

   -------------
   -- Kind_Of --
   -------------

   function Kind_Of (Version : String) return Version_Kind is
      Parts : Version_Parts;
      Valid : Boolean;
   begin
      Split (Version, Parts, Valid);
      pragma Assert (Valid);
      return (case Parts.Kind is
                 when Development_Rank => Development_Version,
                 when Nightly_Rank     => Nightly_Version,
                 when Candidate_Rank   => Candidate_Version,
                 when Release_Rank     => Release_Version);
   end Kind_Of;

   ----------------
   -- Major_Less --
   ----------------

   function Major_Less
     (Left, Right : String)
      return Boolean
   is
      function Below_One (Major : String) return Boolean
      is (Major'Length > 2
          and then Major (Major'First .. Major'First + 1) = "0.");
      --  Major is "0.MINOR"

      function Minor (Major : String) return String
      is (Major (Major'First + 2 .. Major'Last));

   begin
      if Below_One (Left) then
         return not Below_One (Right)
           or else Number_Less (Minor (Left), Minor (Right));
      elsif Below_One (Right) then
         return False;
      else
         return Number_Less (Left, Right);
      end if;
   end Major_Less;

   --------------
   -- Major_Of --
   --------------

   function Major_Of (Version : String) return String is
      Parts : Version_Parts;
      Valid : Boolean;
   begin
      Split (Version, Parts, Valid);
      pragma Assert (Valid);

      declare
         Major : constant String :=
           Version (Parts.Major.First .. Parts.Major.Last);
         Minor : constant String :=
           Version (Parts.Minor.First .. Parts.Minor.Last);
      begin
         if Major = "0" then
            return "0." & Minor;
         else
            return Major;
         end if;
      end;
   end Major_Of;

   -----------------
   -- Number_Less --
   -----------------

   function Number_Less
     (Left, Right : String)
      return Boolean
   is
   begin

      --  Without leading zeros, a number with fewer digits is smaller,
      --  and two with as many compare as their digits do.

      if Left'Length /= Right'Length then
         return Left'Length < Right'Length;
      else
         return Left < Right;
      end if;
   end Number_Less;

   -----------
   -- Split --
   -----------

   procedure Split
     (Text  : String;
      Parts : out Version_Parts;
      Valid : out Boolean)
   is
      Empty      : constant Slice := (Text'First, Text'First - 1);
      Dash       : Natural := 0;
      First_Dot  : Natural := 0;
      Second_Dot : Natural := 0;
      Numbers    : Natural;
      --  The numbers are Text (Text'First .. Numbers)
   begin
      Parts := (Major | Minor | Patch | Candidate => Empty,
                Kind                            => Release_Rank);
      Valid := False;

      for I in Text'Range loop
         if Text (I) = '-' then
            Dash := I;
            exit;
         end if;
      end loop;

      Numbers := (if Dash = 0 then Text'Last else Dash - 1);

      for I in Text'First .. Numbers loop
         if Text (I) = '.' then
            if First_Dot = 0 then
               First_Dot := I;
            elsif Second_Dot = 0 then
               Second_Dot := I;
            else
               return;
            end if;
         end if;
      end loop;

      if Second_Dot = 0 then
         return;
      end if;

      Parts.Major := (Text'First, First_Dot - 1);
      Parts.Minor := (First_Dot + 1, Second_Dot - 1);
      Parts.Patch := (Second_Dot + 1, Numbers);

      for Part of Slice_Array'(Parts.Major, Parts.Minor, Parts.Patch) loop
         if not Is_Number (Text (Part.First .. Part.Last)) then
            return;
         end if;
      end loop;

      if Dash /= 0 then
         declare
            Suffix : constant String := Text (Dash .. Text'Last);
         begin
            if Suffix = "-dev" then
               Parts.Kind := Development_Rank;
            elsif Suffix'Length = 13
              and then Suffix (Dash .. Dash + 4) = "-dev."
              and then Is_Date (Suffix (Dash + 5 .. Suffix'Last))
            then
               Parts.Kind := Nightly_Rank;
               Parts.Candidate := (Dash + 5, Text'Last);
            elsif Suffix'Length > 3
              and then Suffix (Dash .. Dash + 2) = "-rc"
              and then Is_Number (Suffix (Dash + 3 .. Suffix'Last))
              and then Suffix (Dash + 3) /= '0'
            then
               Parts.Kind := Candidate_Rank;
               Parts.Candidate := (Dash + 3, Text'Last);
            else
               return;
            end if;
         end;
      end if;

      Valid := True;
   end Split;

end Rose.Packages.Versions;
