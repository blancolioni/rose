package body Petal.Command_Lines is

   -----------------
   -- Find_Stages --
   -----------------

   procedure Find_Stages
     (Line   : String;
      Words  : Word_Array;
      Count  : Natural;
      Stages : out Stage_Array;
      Number : out Natural;
      Result : out Stages_Result)
   is
      First : Positive := 1;
   begin
      Stages := (others => <>);
      Number := 0;

      if not (for some I in 1 .. Count => Is_Pipe (Line, Words (I))) then
         Result := No_Pipe;
         return;
      end if;

      for I in 1 .. Count + 1 loop
         if I > Count or else Is_Pipe (Line, Words (I)) then
            if I = First then
               Result := Missing_Command;
               Number := 0;
               return;
            elsif Number = Max_Stages then
               Result := Too_Many_Stages;
               Number := 0;
               return;
            end if;
            Number := Number + 1;
            Stages (Number) := (First, I - 1);
            First := I + 1;
         end if;
      end loop;

      Result := Pipeline;
   end Find_Stages;

   ------------------
   -- Last_Segment --
   ------------------

   function Last_Segment (Word : String) return String is
      Slash     : Natural := 0;
      Authority : Natural := 0;
      --  The second "/" of a "//" that starts an authority: at the start
      --  of Word, or after a scheme's ":".
      Colon     : Natural := 0;
   begin
      --  A URI's query and fragment aren't part of its path (RFC 3986,
      --  section 3), so a file takes its name from the path alone. A
      --  petal path has neither, and "?" and "#" can be in a name.

      for I in Word'Range loop
         exit when Word (I) = '/';
         if Word (I) = ':' then
            for J in I + 1 .. Word'Last loop
               if Word (J) = '?' or else Word (J) = '#' then
                  return Last_Segment (Word (Word'First .. J - 1));
               end if;
            end loop;
            exit;
         end if;
      end loop;

      for I in Word'Range loop
         if Word (I) = '/' then
            Slash := I;
         elsif Word (I) = ':' and then Slash = 0 and then Colon = 0 then
            Colon := I;
         end if;
      end loop;

      if Word'Length >= 2 and then Word (Word'First .. Word'First + 1) = "//"
      then
         Authority := Word'First + 1;
      elsif Colon > 0 and then Colon + 2 <= Word'Last
        and then Word (Colon + 1 .. Colon + 2) = "//"
      then
         Authority := Colon + 2;
      end if;

      if Slash > 0 and then Slash = Authority then
         return "";
      end if;

      declare
         Segment : constant String :=
           Word ((if Slash = 0 then Word'First else Slash + 1) .. Word'Last);
         --  Word is a slice of the command line, which needn't start at 1.
         Last    : Natural := Segment'Last;
      begin

         --  In a petal path, a segment's parameter, after ";", says what
         --  to view the file as (ADR 0074, section 9), and isn't part of
         --  its name.

         if Colon = 0 then
            for I in Segment'Range loop
               if Segment (I) = ';' then
                  Last := I - 1;
                  exit;
               end if;
            end loop;
         end if;

         declare
            Name : constant String := Segment (Segment'First .. Last);
         begin
            if Name = "" or else Name = "." or else Name = ".." then
               return "";
            else
               return Name;
            end if;
         end;
      end;
   end Last_Segment;

   -------------------
   -- Read_Prefixes --
   -------------------

   procedure Read_Prefixes
     (Line     : String;
      Words    : Word_Array;
      First    : Positive;
      Last     : Natural;
      Prefixes : out Prefix_Set;
      Result   : out Prefix_Result)
   is
      function Lower (Text : String) return String;

      function Word (Index : Positive) return String
      is (Lower (Line (Words (Index).First .. Words (Index).Last)));

      -----------
      -- Lower --
      -----------

      function Lower (Text : String) return String is
      begin
         return Folded : String := Text do
            for Ch of Folded loop
               if Ch in 'A' .. 'Z' then
                  Ch := Character'Val (Character'Pos (Ch) + 32);
               end if;
            end loop;
         end return;
      end Lower;

      Index       : Positive := First;
      Last_Prefix : Natural := 0;
      --  The number of the last prefix's name.

   begin
      Prefixes := (others => <>);
      Result := Prefixes_Read;

      while Index <= Last loop
         if Word (Index) = "sudo" then
            if Prefixes.Has_Sudo then
               Prefixes.Bad := Index;
               Result := Repeated_Prefix;
               return;
            elsif Index + 1 > Last then
               Prefixes.Bad := Index;
               Result := Missing_Command;
               return;
            end if;
            Prefixes.Has_Sudo := True;
            Prefixes.Sudo := Words (Index + 1);
            Last_Prefix := Index;
            Index := Index + 2;

         elsif Word (Index) = "toolbar" then
            if Prefixes.In_Toolbar then
               Prefixes.Bad := Index;
               Result := Repeated_Prefix;
               return;
            elsif Index + 2 > Last then
               Prefixes.Bad := Index;
               Result := Missing_Command;
               return;
            end if;

            if Word (Index + 1) = "left" then
               Prefixes.Side := Left_Side;
            elsif Word (Index + 1) = "right" then
               Prefixes.Side := Right_Side;
            else
               Prefixes.Bad := Index + 1;
               Result := Bad_Side;
               return;
            end if;

            declare
               Text  : constant String := Word (Index + 2);
               Width : Natural := 0;
            begin
               if Text'Length not in 1 .. 5
                 or else (for some Ch of Text => Ch not in '0' .. '9')
               then
                  Prefixes.Bad := Index + 2;
                  Result := Bad_Width;
                  return;
               end if;
               for Ch of Text loop
                  Width := Width * 10
                    + (Character'Pos (Ch) - Character'Pos ('0'));
               end loop;
               if Width not in 1 .. Max_Toolbar_Width then
                  Prefixes.Bad := Index + 2;
                  Result := Bad_Width;
                  return;
               end if;
               Prefixes.Width := Width;
            end;

            Prefixes.In_Toolbar := True;
            Last_Prefix := Index;
            Index := Index + 3;

         else
            exit;
         end if;
      end loop;

      if Index > Last then
         Prefixes.Bad := Last_Prefix;
         Result := Missing_Command;
         return;
      end if;

      Prefixes.Command := Index;
   end Read_Prefixes;

   ------------------------
   -- Runs_In_Background --
   ------------------------

   function Runs_In_Background (Line : String) return Boolean is
      Words : Word_Array;
      Count : Natural;
   begin
      Split (Line, Words, Count);
      if Count < 2 then
         return False;
      end if;

      --  As petal's Run reads the line: a last word that starts with &,
      --  unless it was written in quotes.

      declare
         Last : constant Slice := Words (Count);
      begin
         return Last.Last >= Last.First
           and then Line (Last.First) = '&'
           and then not (Last.First > Line'First
                         and then Line (Last.First - 1) = '"');
      end;
   end Runs_In_Background;

   -----------
   -- Split --
   -----------

   procedure Split
     (Line  : String;
      Words : out Word_Array;
      Count : out Natural)
   is
      Index : Positive := Line'First;
   begin
      Words := (others => <>);
      Count := 0;
      while Index <= Line'Last and then Count < Max_Words loop
         if Line (Index) = ' ' then
            Index := Index + 1;
         elsif Line (Index) = '|' then
            Count := Count + 1;
            Words (Count) := (Index, Index);
            Index := Index + 1;
         elsif Line (Index) = '"' then
            declare
               First : constant Positive := Index + 1;
            begin
               Index := First;
               while Index <= Line'Last and then Line (Index) /= '"' loop
                  Index := Index + 1;
               end loop;
               Count := Count + 1;
               Words (Count) := (First, Index - 1);
               Index := Index + 1;
            end;
         else
            declare
               First : constant Positive := Index;
            begin
               while Index <= Line'Last
                 and then Line (Index) /= ' '
                 and then Line (Index) /= '|'
               loop
                  Index := Index + 1;
               end loop;
               Count := Count + 1;
               Words (Count) := (First, Index - 1);
            end;
         end if;
      end loop;
   end Split;

end Petal.Command_Lines;
