with Interfaces;
with System.Storage_Elements;

package Rose.Random is

   use type Interfaces.Unsigned_32;

   --  Random bytes for programs (#1876). A program with an
   --  Entropy.Random_Service role reads them from the random driver's
   --  Entropy.Random, which is good enough for secrets (ADR 0016): its
   --  generated main opens the role with Rose.Random_Service, which sets
   --  the source here. Without a source, or until the driver is seeded,
   --  Fill falls back to RDRAND if the processor has it, and otherwise to
   --  the timestamp counter, mixed: values that differ each time, which
   --  are good enough for salts, but not for secrets. Fill_Secret never
   --  falls back.
   --
   --  The store and the other boot servers compile this package too,
   --  with no source: the store is on the pager path, and can't call a
   --  persistent process, so they always fall back.
   --
   --  The processor's instructions are here too, for the random driver,
   --  which mixes them into its pool (ADR 0016, section 4).

   type Source_Reader is access procedure
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);
   --  Fill the whole of Item from the source, or set Success to False if
   --  it can't, because it isn't seeded or can't be reached.

   procedure Set_Source (Reader : Source_Reader);
   --  Read from Reader first. Rose.Random_Service.Open calls this.

   function Has_Service return Boolean;
   --  True if a source has been set: the program has the random
   --  driver's Entropy.Random.

   procedure Fill (Item : out System.Storage_Elements.Storage_Array);
   --  Item from the source, if it has one and it is seeded; otherwise
   --  from the fallback above.

   procedure Fill_Secret
     (Item    : out System.Storage_Elements.Storage_Array;
      Success : out Boolean);
   --  Item from the source only. Success is False, and Item is all zero,
   --  if there is no source or it isn't seeded yet.

   function Random_Word return Interfaces.Unsigned_32;
   --  Four bytes from Fill.

   function Uniform
     (Low, High : Interfaces.Unsigned_32)
      return Interfaces.Unsigned_32
     with Pre  => Low <= High,
          Post => Uniform'Result in Low .. High;
   --  A value from Low to High, each as likely as any other: words from
   --  Random_Word that would favour some values, by the modulo, are drawn
   --  again.

   function Has_Hardware return Boolean;
   --  True if the processor has RDRAND. Without it, and without a source,
   --  Fill's bytes can be guessed by someone who can estimate the
   --  timestamp counter (#1260).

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
