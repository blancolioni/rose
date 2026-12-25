private with Rose.Crypto.ChaCha20;
private with Rose.Crypto.SHA_256;

with Interfaces;
with System.Storage_Elements;

package Random.Engines with Pure is

   --  The pool and the generator of ADR 0016, sections 2 to 5. It needs
   --  nothing from Rose but Rose.Crypto, and takes the time and its input
   --  as arguments, so that the tests give it fixed ones.
   --
   --  The pool is an HMAC-SHA-256 digest, which each addition replaces
   --  with the HMAC, keyed by the digest, of the source, a counter, the
   --  length, the data and a timestamp; and a credit, in bits. The
   --  generator is a ChaCha20 key and a generation number. Each Read takes
   --  the next key from the first 32 bytes of its keystream, so the bytes
   --  it returned can't be found from the key that is left.
   --
   --  The engine is seeded once a reseed has taken 256 bits of credit
   --  from the pool. Once seeded, it reseeds on a schedule, whatever the
   --  credit: the first one second after it was seeded, and each one
   --  after twice as long as the one before, up to a minute.

   use Interfaces;
   use System.Storage_Elements;

   Max_Sources : constant := 16;
   --  The feeds that can claim credit, each by its own Entropy.Source.

   type Source_Number is range 0 .. Max_Sources;
   --  0 is the sources that claim nothing: Entropy.Sink, and the
   --  driver's own input.

   subtype Feed_Number is Source_Number range 1 .. Max_Sources;

   Full_Credit         : constant := 256;
   --  The credit that seeds the engine, and the most the pool holds.

   Max_Bits_Per_Second : constant := 64;
   --  The most credit that a feed adds in one second.

   Bytes_Per_Bit       : constant := 4;
   --  A feed is credited at most one bit for each 4 bytes of its data.

   Ticks_Per_Second    : constant := 100;

   Max_Read            : constant := 4096;

   First_Interval      : constant := 1_000;
   Last_Interval       : constant := 60_000;
   --  The reseed schedule, in milliseconds.

   type Engine is private;
   --  Unseeded, with an empty pool and a key of zeros. It is not to be
   --  read until it is seeded, and a new one is no more than its input.

   function Is_Seeded (Item : Engine) return Boolean;

   function Credit (Item : Engine) return Natural;
   --  The pool's credit, in bits.

   function Generation (Item : Engine) return Unsigned_64;

   function Interval (Item : Engine) return Natural;
   --  Milliseconds until the next reseed is due, while seeded.

   procedure Add
     (Item   : in out Engine;
      Source : Source_Number;
      Data   : Storage_Array;
      Stamp  : Unsigned_64);
   --  Mix Data into the pool, without credit. Stamp is the timestamp
   --  counter.

   procedure Add_Credited
     (Item   : in out Engine;
      Feed   : Feed_Number;
      Data   : Storage_Array;
      Bits   : Natural;
      Stamp  : Unsigned_64;
      Ticks  : Unsigned_64;
      Seeded : out Boolean);
   --  Mix Data into the pool, and credit the smaller of Bits, one bit for
   --  each Bytes_Per_Bit bytes, and what Feed has left of its
   --  Max_Bits_Per_Second in the second that Ticks is in. Seeded is True
   --  if this made the engine seeded.

   procedure Add_Trusted
     (Item   : in out Engine;
      Data   : Storage_Array;
      Bits   : Natural;
      Stamp  : Unsigned_64;
      Seeded : out Boolean);
   --  Mix Data, from the processor's generator, into the pool, and credit
   --  Bits, up to 8 for each byte. Seeded is True if this made the engine
   --  seeded.

   procedure Read
     (Item   : in out Engine;
      Result : out Storage_Array)
     with Pre => Is_Seeded (Item) and then Result'Length <= Max_Read;
   --  Fill Result, and replace the key.

   procedure Reseed (Item : in out Engine)
     with Pre => Is_Seeded (Item);
   --  A reseed that the schedule called for: the key from the pool,
   --  whatever its credit, and the next interval twice as long, up to
   --  Last_Interval.

   procedure Mix
     (Item  : in out Engine;
      Fresh : Storage_Array);
   --  Mix Fresh into the key, without credit: for a new version that has
   --  taken over, before it serves.

   procedure Restored
     (Item  : in out Engine;
      Fresh : Storage_Array);
   --  The system was restored (ADR 0016, section 5): unseeded, with the
   --  next generation, a key from the old one and Fresh, and an empty
   --  pool, whose credit starts again.

private

   type Window is
      record
         Second : Unsigned_64 := 0;
         Used   : Natural := 0;
      end record;
   --  The credit that a feed has added in one second, by tick count.

   type Window_Array is array (Feed_Number) of Window;

   type Engine is
      record
         Key        : Rose.Crypto.ChaCha20.Key := (others => 0);
         Generation : Unsigned_64 := 0;
         Seeded     : Boolean := False;
         Pool       : Rose.Crypto.SHA_256.Digest := (others => 0);
         Counter    : Unsigned_64 := 0;
         Credit     : Natural := 0;
         Windows    : Window_Array;
         Interval   : Natural := First_Interval;
      end record;

end Random.Engines;
