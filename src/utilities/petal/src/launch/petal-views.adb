package body Petal.Views is

   function Same_Name (Left, Right : String) return Boolean;
   --  Left and Right are the same name, without regard to case.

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
      Line_First : Positive := Table'First;
      Line_Last  : Natural;

      procedure Look (Line_Start, Line_End : Positive);
      --  Look at the line Table (Line_Start .. Line_End).

      ----------
      -- Look --
      ----------

      procedure Look (Line_Start, Line_End : Positive) is
         Max_Words : constant := 5;
         Starts    : array (1 .. Max_Words) of Positive :=
           (others => Line_Start);
         Ends      : array (1 .. Max_Words) of Natural := (others => 0);
         Count     : Natural := 0;
         Position  : Positive := Line_Start;

         function Word (Index : Positive) return String
         is (Table (Starts (Index) .. Ends (Index)));

      begin

         --  The first words: view, then Source, as, the bound, and the
         --  start of the fields; or the name of a named view, and of.

         while Position <= Line_End and then Count < Max_Words loop
            if Table (Position) = ' ' then
               Position := Position + 1;
            else
               Count := Count + 1;
               Starts (Count) := Position;
               while Position <= Line_End
                 and then Table (Position) /= ' '
               loop
                  Position := Position + 1;
               end loop;
               Ends (Count) := Position - 1;
            end if;
         end loop;

         if Count < 4
           or else Word (1) /= "view"
           or else Word (3) /= "as"
           or else not Same_Name (Word (2), Source)
           or else not Same_Name (Word (4), Bound)
         then
            return;
         end if;

         if Result = Found then
            Result := Ambiguous;
         elsif Result = No_View then
            Result := Found;
            First := (if Count = 5 then Starts (5) else Line_End + 1);
            Last := Line_End;
         end if;
      end Look;

   begin
      Result := No_View;
      First := Table'First;
      Last := Table'First - 1;

      if Same_Name (Source, Bound) then
         Result := Found;
         return;
      end if;

      while Line_First <= Table'Last loop
         Line_Last := Line_First;
         while Line_Last <= Table'Last
           and then Table (Line_Last) /= ASCII.LF
         loop
            Line_Last := Line_Last + 1;
         end loop;

         --  Line_Last is the line feed, or one past the end of Table.

         if Line_Last > Line_First then
            declare
               Line_End : Positive := Line_Last - 1;
            begin
               if Table (Line_End) = ASCII.CR and then Line_End > Line_First
               then
                  Line_End := Line_End - 1;
               end if;
               Look (Line_First, Line_End);
            end;
         end if;

         Line_First := Line_Last + 1;
      end loop;

      if Result /= Found then
         First := Table'First;
         Last := Table'First - 1;
      end if;
   end Find;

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

end Petal.Views;
