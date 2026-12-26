private with Ada.Numerics.Discrete_Random;

package Delve.Dice is

   --  The game's random numbers. A generator that is reset with a seed
   --  gives the same numbers as any other reset with that seed, so a level
   --  can be made again from its seed.

   type Generator is limited private;

   type Throw is record
      Count : Positive := 1;
      Sides : Positive := 1;
   end record;
   --  Count dice of Sides sides each, such as 1d3.

   procedure Reset
     (Dice : in out Generator;
      Seed : Natural);
   --  Start the numbers of Dice from Seed.

   function Roll
     (Dice : in out Generator;
      Low  : Integer;
      High : Integer)
      return Integer
     with Pre => Low <= High;
   --  A number from Low to High, each as likely as the others. High - Low
   --  must be less than Natural'Last.

private

   package Natural_Random is
     new Ada.Numerics.Discrete_Random (Natural);

   type Generator is limited record
      Numbers : Natural_Random.Generator;
   end record;

end Delve.Dice;
