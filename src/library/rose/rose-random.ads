with Interfaces;
with System.Storage_Elements;

package Rose.Random is

   --  Random bytes that are different each time, for salts (#455). They
   --  come from RDRAND if the processor has it, and otherwise from the
   --  timestamp counter, mixed. They are not good enough for secrets:
   --  the random driver's Entropy.Random is (ADR 0016).
   --
   --  The processor's instructions are here too, for the random driver,
   --  which mixes them into its pool (ADR 0016, section 4).

   procedure Fill (Item : out System.Storage_Elements.Storage_Array);

   function Has_Hardware return Boolean;
   --  True if the processor has RDRAND. Without it, Fill's bytes can be
   --  guessed by someone who can estimate the timestamp counter (#1260).

   function Has_Seed_Instruction return Boolean;
   --  True if the processor has RDSEED.

   procedure Hardware_Word
     (Value   : out Interfaces.Unsigned_32;
      Success : out Boolean)
     with Pre => Has_Hardware;
   --  A word from RDRAND, which can fail when its source is exhausted.

   procedure Seed_Word
     (Value   : out Interfaces.Unsigned_32;
      Success : out Boolean)
     with Pre => Has_Seed_Instruction;
   --  A word from RDSEED, which fails more often than RDRAND, since it
   --  waits for the processor's entropy source rather than its generator.

   function Timestamp return Interfaces.Unsigned_64;
   --  The timestamp counter, which user mode can read.

end Rose.Random;
