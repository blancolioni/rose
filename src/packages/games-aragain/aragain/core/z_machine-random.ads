private with Interfaces;

package Z_Machine.Random is

   pragma Pure;

   --  The random numbers of the random opcode (standard, section 2.4).
   --  The core has its own generator, an xorshift, so that a test with a
   --  fixed seed gives the same numbers on the host and on Rose.

   type Generator is private;

   procedure Reset
     (Item : out Generator;
      Seed : Positive);
   --  Random mode, starting from Seed.

   procedure Make_Predictable
     (Item : in out Generator;
      Seed : Positive);
   --  Predictable mode, as random with a negative argument asks. A seed
   --  under 1000 gives 1, 2, .. Seed in turn, as the standard suggests;
   --  a larger one starts the generator again from Seed.

   procedure Make_Random (Item : in out Generator);
   --  Back to random mode, carrying on from where it was before it was
   --  made predictable.

   procedure Next
     (Item  : in out Generator;
      Limit : Positive;
      Value : out Positive)
     with Post => Value <= Limit;
   --  A number from 1 to Limit.

private

   type Mode_Type is (Random_Mode, Counting_Mode, Seeded_Mode);

   type Generator is record
      Mode         : Mode_Type := Random_Mode;
      State        : Interfaces.Unsigned_32 := 1;
      Random_State : Interfaces.Unsigned_32 := 1;
      Counter      : Natural := 0;
      Count_Limit  : Positive := 1;
   end record;

end Z_Machine.Random;
