with Rose.Clock_Source;
with Rose.Random_Source;
with Rose.Words;

package body System.Random_Seed is

   --  Not GNAT's body, which seeds from Ada.Calendar.Clock (#496). A
   --  Rose program can read the random driver or the clock only if it has
   --  a cap for it, from its Entropy.Random_Service or Time.Clock_Service
   --  role. This seeds from the random driver when its role is open and
   --  the driver is seeded (#1876), and otherwise from the clock when it
   --  has been opened, and otherwise from GNAT's default seed, which a
   --  generator uses when it is never reset. With neither, Reset with no
   --  initiator gives the same sequence on every run.

   --  These generators, Ada.Numerics.Float_Random and Discrete_Random,
   --  give deterministic pseudo-random sequences, and a sequence can be
   --  worked out from enough of its values, however it was seeded. They
   --  are not a source of secrets: Rose.Random.Fill_Secret is (ADR 0016).

   Default_Seed : constant := 5489;
   --  Seed0 in System.Random_Numbers

   --------------
   -- Get_Seed --
   --------------

   function Get_Seed return Interfaces.Unsigned_64 is
      Value   : Rose.Words.Word_64;
      Success : Boolean;
   begin
      Rose.Random_Source.Read (Value, Success);
      if Success then
         return Interfaces.Unsigned_64 (Value);
      elsif Rose.Clock_Source.Has_Source then
         return Interfaces.Unsigned_64 (Rose.Clock_Source.Realtime);
      else
         return Default_Seed;
      end if;
   end Get_Seed;

end System.Random_Seed;
