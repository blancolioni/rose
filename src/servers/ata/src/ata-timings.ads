with System.Storage_Elements;

package ATA.Timings is

   --  The timings of the drives' completions, for the random driver (ADR
   --  0016, section 4, as amended by #1875). ata is on the pager path, so
   --  it never calls the random driver, which could be waiting for a page
   --  that ata is to read: the driver takes them, through
   --  Entropy.Timings.

   procedure Note;
   --  A command's interrupt has arrived: keep the low 32 bits of the
   --  timestamp counter. Only the latest Max_Timings are kept.

   procedure Take
     (Buffer : out System.Storage_Elements.Storage_Array;
      Last   : out System.Storage_Elements.Storage_Offset);
   --  Put the kept timings in Buffer, oldest first, four bytes each with
   --  the low byte first, as many whole ones as fit, and forget them.
   --  Last is Buffer'First - 1 if there are none.

   Max_Timings : constant := 64;

end ATA.Timings;
