package body Delve.Levels is

   ------------
   -- Centre --
   ------------

   function Centre (Item : Room) return Position is
   begin
      return (X => Item.Left + Item.Columns / 2,
              Y => Item.Top + Item.Rows / 2);
   end Centre;

   --------------
   -- In_Floor --
   --------------

   function In_Floor
     (Item  : Room;
      Place : Position)
      return Boolean
   is
   begin
      return Place.X in Item.Left .. Item.Left + Item.Columns - 1
        and then Place.Y in Item.Top .. Item.Top + Item.Rows - 1;
   end In_Floor;

   -------------
   -- In_Wall --
   -------------

   function In_Wall
     (Item  : Room;
      Place : Position)
      return Boolean
   is
   begin
      return Place.X in Item.Left - 1 .. Item.Left + Item.Columns
        and then Place.Y in Item.Top - 1 .. Item.Top + Item.Rows
        and then not In_Floor (Item, Place);
   end In_Wall;

   -------------
   -- Room_At --
   -------------

   function Room_At
     (Item  : Level;
      Place : Position)
      return Room_Count
   is
   begin
      for Index in 1 .. Item.Count loop
         if In_Floor (Item.Rooms (Index), Place)
           or else In_Wall (Item.Rooms (Index), Place)
         then
            return Index;
         end if;
      end loop;
      return 0;
   end Room_At;

end Delve.Levels;
