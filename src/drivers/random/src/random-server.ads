with Ada.Streams;

with Rose.Capabilities;
with Rose.Replacement;

package Random.Server is

   --  The server of Rose.Core.Random (ADR 0016). A new version of the
   --  program can take over from a running one (ADR 0032, #1094), with
   --  the pool and the generator as they were.

   Not_Seeded : exception;
   --  Read before the generator has been seeded (ADR 0016, section 3).

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps);
   --  The driver's state, for a new version.

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps);
   --  The state of the version that this one takes over from, which the
   --  main reads before it calls the command. It raises Bad_State if it
   --  can't read the format.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Random          : out Rose.Capabilities.Capability;
      Sink            : out Rose.Capabilities.Capability;
      Sources         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability);
   --  Take the install caps and the clock, and attach the driver's
   --  objects; one that took over attaches them with the identifiers that
   --  clients' caps name. Return the caps of Entropy.Random,
   --  Entropy.Sink, the Caps.Constructor that makes an Entropy.Source for
   --  each feed, and Replaceable. Cap_Set_Service is the cap set server's
   --  Constructor, for the handover.

   procedure Start_Server;
   --  Mix in the first input, or, for a version that took over, fresh
   --  input into the key, and serve, and never return.

end Random.Server;
