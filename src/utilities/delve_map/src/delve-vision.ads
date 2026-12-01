with Delve.Levels;

package Delve.Vision is

   --  What can be seen from a square of a level (#1272): the squares in
   --  sight within a radius, found by recursive shadowcasting, and the
   --  whole of a lit room from inside it or its doorway.

   use Delve.Levels;

   Default_Radius : constant := 6;
   --  How far the player sees; Wits will add to it (#1040).

   type Sight_Map is array (X_Coordinate, Y_Coordinate) of Boolean;

   function Blocks_Sight (Item : Tile) return Boolean
   is (Item in Rock | Wall | Door | Hidden_Door);
   --  Whether a square of Item hides what is behind it. The square itself
   --  can be seen.

   procedure Look
     (Map    : Level;
      From   : Position;
      Radius : Natural;
      Seen   : out Sight_Map);
   --  Seen is True for each square that can be seen from From: From
   --  itself, each square no more than Radius away whose view from From
   --  isn't hidden, and, if From is on the floor or the wall of a room,
   --  the whole of that room, its wall included. Every room is lit.

   function In_Range
     (DX, DY : Integer;
      Radius : Natural)
      return Boolean
   is (DX * DX + DY * DY <= Radius * Radius + Radius);
   --  Whether a square DX across and DY down from another is within
   --  Radius of it: inside a circle of Radius + 1/2, near enough.

end Delve.Vision;
