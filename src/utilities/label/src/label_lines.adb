package body Label_Lines is

   -----------
   -- Shown --
   -----------

   function Shown
     (Line    : String;
      Columns : Natural)
      return String
   is
      Result : String (1 .. Columns);
      Count  : Natural := 0;
      Last   : Natural := Line'Last;
      Index  : Positive := Line'First;

      procedure Add (Item : Character);
      --  Add Item to Result, if there is room.

      function Continuation (Position : Positive) return Boolean
      is (Position <= Last
          and then Character'Pos (Line (Position)) in 16#80# .. 16#BF#);
      --  Line (Position) is a continuation byte of a UTF-8 sequence.

      ---------
      -- Add --
      ---------

      procedure Add (Item : Character) is
      begin
         if Count < Columns then
            Count := Count + 1;
            Result (Count) := Item;
         end if;
      end Add;

   begin
      if Last >= Line'First and then Line (Last) = Character'Val (13) then
         Last := Last - 1;
      end if;

      while Index <= Last and then Count < Columns loop
         declare
            Code : constant Natural := Character'Pos (Line (Index));
         begin
            case Code is
               when 0 .. 31 | 127 =>
                  Add (' ');
                  Index := Index + 1;

               when 32 .. 126 =>
                  Add (Line (Index));
                  Index := Index + 1;

               when 16#C2# .. 16#C3# =>

                  --  Two bytes, U+0080 to U+00FF: Latin-1, whose C1
                  --  controls, U+0080 to U+009F, become spaces.

                  if Continuation (Index + 1) then
                     declare
                        Point : constant Natural :=
                                  (Code - 16#C0#) * 64
                                  + Character'Pos (Line (Index + 1))
                                  - 16#80#;
                     begin
                        Add (if Point < 16#A0# then ' '
                             else Character'Val (Point));
                     end;
                     Index := Index + 2;
                  else
                     Add ('?');
                     Index := Index + 1;
                  end if;

               when 16#C4# .. 16#F4# =>

                  --  Outside Latin-1: one '?' for the whole sequence.

                  Add ('?');
                  Index := Index + 1;
                  while Continuation (Index) loop
                     Index := Index + 1;
                  end loop;

               when others =>
                  Add ('?');
                  Index := Index + 1;
            end case;
         end;
      end loop;

      return Result (1 .. Count);
   end Shown;

end Label_Lines;
