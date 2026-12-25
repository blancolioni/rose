with Rose.Capabilities;

package Random with Pure is

   --  The random driver (ADR 0016): random bytes good enough for secrets,
   --  from a pool that the feeds and the processor's generator fill, and
   --  a ChaCha20 generator seeded from it. Random.Engines is the pool and
   --  the generator, in plain Ada, which tests/ tests on the host;
   --  Random.Server serves them.

   Create_Endpoint_Cap : constant Rose.Capabilities.Capability := 3;
   Create_Signal_Cap   : constant Rose.Capabilities.Capability := 4;
   Timer_Cap           : constant Rose.Capabilities.Capability := 5;
   Ticks_Cap           : constant Rose.Capabilities.Capability := 6;
   Command_Line_Cap    : constant Rose.Capabilities.Capability := 7;
   Timings_Cap         : constant Rose.Capabilities.Capability := 8;
   Console_Cap         : constant Rose.Capabilities.Capability := 9;
   --  The caps of random.driver: endpoints, signals, the timer, the
   --  kernel's tick count, the kernel's command line, ata's
   --  Entropy.Timings, and the boot console's Writer (#1875). They come
   --  after the command's Process cap and its own endpoint (#1094), and
   --  an update keeps them in these slots.

end Random;
