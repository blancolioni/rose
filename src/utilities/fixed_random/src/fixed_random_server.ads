with Rose.Capabilities;

package Fixed_Random_Server is

   --  The generator of the fixed_random command (#2228): an
   --  Entropy.Random that is always seeded, and whose bytes are
   --  ChaCha20's keystream under a key and a nonce of zeros (RFC 8439,
   --  appendix A.1), from block 0. It is here, and not in the command's
   --  procedure, because it outlives the launch call: fixed_random
   --  completes with it, and then serves it until its bank is destroyed.

   function Create_Server return Rose.Capabilities.Capability;
   --  Make the generator, and return its cap, which fixed_random
   --  completes with.

   procedure Start_Server;
   --  Serve the generator, until fixed_random's bank is destroyed.

end Fixed_Random_Server;
