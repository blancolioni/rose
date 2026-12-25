with Rose.Capabilities;

package Random_Holder is

   --  Keep bytes from the random driver across a restore, and say each
   --  time the process is restored whether the driver refused to read
   --  until it was seeded again, and whether its bytes differ from those
   --  kept (ADR 0016, section 3; #1877).

   procedure Create_Server
     (Create_Signal : Rose.Capabilities.Capability;
      Random        : Rose.Capabilities.Capability);
   --  Make a signal cap with Create_Signal, and ask Random, the driver's
   --  Entropy.Random, to invoke it once it is seeded. Serve Restorable,
   --  so that the kernel says when the process is restored.

   procedure Start_Server;
   --  Serve. It does not return.

end Random_Holder;
