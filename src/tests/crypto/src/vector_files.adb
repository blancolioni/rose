package body Vector_Files is

   use System.Storage_Elements;

   --------------
   -- From_Hex --
   --------------

   function From_Hex (Text : String) return Storage_Array is

      function Digit (Item : Character) return Storage_Element
      is (case Item is
             when '0' .. '9' => Character'Pos (Item) - Character'Pos ('0'),
             when 'a' .. 'f' =>
                Character'Pos (Item) - Character'Pos ('a') + 10,
             when 'A' .. 'F' =>
                Character'Pos (Item) - Character'Pos ('A') + 10,
             when others     => raise Constraint_Error with
                                  "not hex: " & Item);

      Result : Storage_Array (1 .. Text'Length / 2);
   begin
      if Text = "-" then
         return (1 .. 0 => 0);
      end if;
      for I in Result'Range loop
         declare
            Next : constant Positive :=
                     Text'First + 2 * Natural (I - 1);
         begin
            Result (I) := 16 * Digit (Text (Next)) + Digit (Text (Next + 1));
         end;
      end loop;
      return Result;
   end From_Hex;

   -----------
   -- Split --
   -----------

   procedure Split
     (Line   : String;
      Fields : out Field_Array;
      Count  : out Natural)
   is
      Start : Natural := 0;
   begin
      Count := 0;
      for I in Line'First .. Line'Last + 1 loop
         if I > Line'Last or else Line (I) = ' ' then
            if Start > 0 then
               Count := Count + 1;
               Fields (Count) := (Start, I - 1);
               Start := 0;
            end if;
         elsif Start = 0 then
            Start := I;
         end if;
      end loop;
   end Split;

end Vector_Files;
