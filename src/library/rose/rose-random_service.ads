with Rose.Capabilities;

package Rose.Random_Service is

   --  The random driver's Entropy.Random (ADR 0016), for Rose.Random and
   --  for the run-time system's seeds (#1876). A program gets the cap
   --  from its Entropy.Random_Service role, which its generated main
   --  opens here, so that the program doesn't open it itself.

   procedure Open (Random : Rose.Capabilities.Capability);
   --  Read from Random, a cap for Entropy.Random: Rose.Random.Fill,
   --  Fill_Secret, and Reset with no argument in Ada.Numerics' generators.
   --  A null cap opens nothing; a second Open is ignored.

   function Is_Open return Boolean;

end Rose.Random_Service;
