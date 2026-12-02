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
