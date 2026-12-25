with Rose.Words;

package Rose.Random_Source is
   pragma Preelaborate;

   --  Where the run-time system gets random words, to seed Ada.Numerics'
   --  generators (#1876). It can't reach the random driver itself: a
   --  program has a cap for it from its Entropy.Random_Service role, and
   --  Rose.Random_Service.Open registers a reader here.

   type Reader is access procedure
     (Value   : out Rose.Words.Word_64;
      Success : out Boolean);
   --  A word from the source, or Success False if the source isn't
   --  seeded, or can't be reached.

   procedure Set (Source : Reader);
   --  Use Source for Read.

   function Has_Source return Boolean;

   procedure Read
     (Value   : out Rose.Words.Word_64;
      Success : out Boolean);
   --  A word from the source. Success is False, and Value 0, if there is
   --  none, or it can't give one.

end Rose.Random_Source;
