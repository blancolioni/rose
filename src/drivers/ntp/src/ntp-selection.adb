package body NTP.Selection is

   --  The arithmetic is in doubled nanoseconds, so that half a round
   --  trip is exact: a sample's range is 2 * Offset, give or take
   --  Tolerance + Round_Trip.

   function Low (Item : Sample) return Nanoseconds
   is (2 * Item.Offset - (Tolerance + Item.Round_Trip));

   function High (Item : Sample) return Nanoseconds
   is (2 * Item.Offset + (Tolerance + Item.Round_Trip));

   -----------
   -- Agree --
   -----------

   function Agree (Left, Right : Sample) return Boolean is
   begin
      return Low (Left) <= High (Right) and then Low (Right) <= High (Left);
   end Agree;

   ------------
   -- Choose --
   ------------

   function Choose (Samples : Sample_Array) return Choice is

      type Member_Set is array (Samples'Range) of Boolean;

      Best       : Member_Set := (others => False);
      Best_Count : Natural := 0;
      Tied       : Boolean := False;

   begin

      --  The largest agreeing set has a point in common, and the highest
      --  of its members' low ends is such a point. So each sample's low
      --  end is tried, with the samples whose ranges cover it.

      for Candidate of Samples loop
         declare
            Point   : constant Nanoseconds := Low (Candidate);
            Members : Member_Set := (others => False);
            Count   : Natural := 0;
         begin
            for I in Samples'Range loop
               if Low (Samples (I)) <= Point
                 and then Point <= High (Samples (I))
               then
                  Members (I) := True;
                  Count := Count + 1;
               end if;
            end loop;

            if Count > Best_Count then
               Best := Members;
               Best_Count := Count;
               Tied := False;
            elsif Count = Best_Count and then Members /= Best then
               Tied := True;
            end if;
         end;
      end loop;

      if Best_Count < 2 or else Tied then
         return (Agreed => False, Count => Best_Count, Offset => 0);
      end if;

      --  The median of the set's offsets, sorted by insertion.

      declare
         Offsets : array (1 .. Best_Count) of Nanoseconds;
         Last    : Natural := 0;
         Middle  : Positive;
      begin
         for I in Samples'Range loop
            if Best (I) then
               Last := Last + 1;
               Offsets (Last) := Samples (I).Offset;
               for J in reverse 2 .. Last loop
                  exit when Offsets (J - 1) <= Offsets (J);
                  declare
                     Swap : constant Nanoseconds := Offsets (J);
                  begin
                     Offsets (J) := Offsets (J - 1);
                     Offsets (J - 1) := Swap;
                  end;
               end loop;
            end if;
         end loop;

         Middle := (Best_Count + 1) / 2;
         return (Agreed => True,
                 Count  => Best_Count,
                 Offset =>
                   (if Best_Count mod 2 = 1
                    then Offsets (Middle)
                    else (Offsets (Middle) + Offsets (Middle + 1)) / 2));
      end;
   end Choose;

end NTP.Selection;
