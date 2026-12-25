with Rose.Capabilities;

package Rose.Entropy_Feeds is

   --  A feed of the random driver (ADR 0016, section 4; #1875): a program
   --  that sees events whose timing an outsider can't know to the cycle,
   --  keys, mouse movement and frames arriving, notes each one, and the
   --  timings go to the driver's Entropy.Source, which the install gives
   --  the program as its role Entropy.Source_Service. Only when an event
   --  happened is sent, never what it was: the low 32 bits of the
   --  timestamp counter. They are sent Batch at a time, claiming one bit
   --  for each, which is all that the driver credits for 4 bytes.
   --
   --  A batch is the program's state, and is checkpointed with it, so
   --  the timings of a batch that was not full at a checkpoint could be
   --  read from the disk. The counter starts again at each boot, so after
   --  a restore it is behind them: a batch whose timings go backwards is
   --  dropped rather than sent.

   Batch : constant := 16;

   procedure Open (Source_Cap : Rose.Capabilities.Capability);
   --  Send the timings to the Entropy.Source whose cap is Source_Cap.
   --  With a null cap, as when random isn't installed, Note does
   --  nothing.

   procedure Note;
   --  Note that an event happened now, and send the batch if it is
   --  full. If random can't be reached, the batch is lost, and the next
   --  one is sent as usual.

end Rose.Entropy_Feeds;
