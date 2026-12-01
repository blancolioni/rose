package body Delve.Monsters is

   use Delve.Levels;

   ----------------
   -- Monster_At --
   ----------------

   function Monster_At
     (Monsters : Monster_List;
      Place    : Delve.Levels.Position)
      return Natural
   is
   begin
      for Index in Monsters.First_Index .. Monsters.Last_Index loop
         if Monsters (Index).Place = Place then
            return Index;
         end if;
      end loop;
      return 0;
   end Monster_At;

   -----------
   -- Place --
   -----------

   procedure Place
     (Map      : Delve.Levels.Level;
      Dice     : in out Delve.Dice.Generator;
      Monsters : out Monster_List)
   is
      Start_Room : constant Room_Count := Room_At (Map, Map.Start);
      Choices    : array (Room_Index) of Room_Index;
      Count      : Room_Count := 0;
      --  The first Count of Choices are the rooms that a pack can still
      --  go in.
   begin
      Monsters.Clear;

      for Index in 1 .. Map.Count loop
         if Index /= Start_Room then
            Count := Count + 1;
            Choices (Count) := Index;
         end if;
      end loop;

      for Pack in 1 .. Packs loop
         exit when Count = 0;

         declare
            Choice : constant Room_Index :=
              Room_Index (Delve.Dice.Roll (Dice, 1, Integer (Count)));
            Home   : constant Room := Map.Rooms (Choices (Choice));
            Size   : constant Positive :=
              Delve.Dice.Roll (Dice, Min_Pack_Size, Max_Pack_Size);
         begin
            Choices (Choice) := Choices (Count);
            Count := Count - 1;

            --  The smallest floor is 4 by 3 squares, which has room for
            --  the largest pack and the stairs, so each rat finds a
            --  square in the end.

            for Rat_Number in 1 .. Size loop
               loop
                  declare
                     Where : constant Position :=
                       (X => Delve.Dice.Roll
                               (Dice, Home.Left,
                                Home.Left + Home.Columns - 1),
                        Y => Delve.Dice.Roll
                               (Dice, Home.Top, Home.Top + Home.Rows - 1));
                  begin
                     if Map.Tiles (Where.X, Where.Y) = Floor
                       and then Monster_At (Monsters, Where) = 0
                     then
                        Monsters.Append
                          (Monster'
                             (Kind       => Rat,
                              Place      => Where,
                              Hit_Points => Stats (Rat).Hit_Points,
                              Energy     => 0,
                              Awake      => False));
                        exit;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end loop;
   end Place;

end Delve.Monsters;
