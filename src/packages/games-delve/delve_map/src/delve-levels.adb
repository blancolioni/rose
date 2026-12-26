package body Delve.Levels is

   --------------
   -- Can_Step --
   --------------

   function Can_Step
     (Item : Level;
      From : Position;
      To   : Position)
      return Boolean
   is
      DX : constant Integer := To.X - From.X;
      DY : constant Integer := To.Y - From.Y;
   begin
      return abs DX <= 1 and then abs DY <= 1
        and then (DX /= 0 or else DY /= 0)
        and then Is_Passable (Item.Tiles (To.X, To.Y))
        and then (DX = 0 or else DY = 0
                  or else (not Is_Doorway (Item.Tiles (From.X, From.Y))
                           and then not Is_Doorway
                                          (Item.Tiles (To.X, To.Y))));
   end Can_Step;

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
