with Delve.Dice;

package Delve.Levels.Generation is

   --  Making a level (#1271). Between 6 and 9 rooms are placed at random,
   --  none within a square of another's wall, and joined by passages along
   --  a minimum spanning tree of their centres, with one or two more for
   --  loops. A passage goes through a room's wall only at a door, straight
   --  across, and never next to another door. The start is in a random
   --  room, and the stairs are in the room furthest from it by walking.
   --  Every open square can be reached from the start.

   procedure Generate
     (Item : out Level;
      Dice : in out Delve.Dice.Generator);
   --  Make a new level in Item, with numbers from Dice. The same numbers
   --  make the same level.

end Delve.Levels.Generation;
