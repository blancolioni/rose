with System;

with Rose.Capabilities;

package Restore.Heap is

   --  The restore server's heap (#1511, #1467): mem's Heap interface for
   --  it, whose segment starts empty and grows when it is asked to. The
   --  restore server keeps its tables of processes here, sized from the
   --  processes in the entry it reads, instead of in .bss sized for the
   --  most a checkpoint can have.
   --
   --  Space is reserved from the bottom up, and given back by going back
   --  to a mark: what is reserved after it is released, and its pages
   --  are kept for the next reservation. Pages that the heap had before
   --  hold whatever was last written to them.

   procedure Initialize (Heap_Cap : Rose.Capabilities.Capability);
   --  Open the heap. Until then, and if Heap_Cap is null, every
   --  reservation fails.

   type Mark is private;

   function Current return Mark;
   --  Where the next reservation starts.

   procedure Release (To : Mark);
   --  Give back everything reserved since To was current.

   procedure Release_All;
   --  Give back everything.

   procedure Reserve
     (Bytes   : Natural;
      Address : out System.Address;
      Success : out Boolean);
   --  Reserve Bytes, aligned to 16, growing the heap if it needs more
   --  pages. Success is False, and nothing is reserved, if the memory
   --  server didn't grow it.

private

   type Mark is new Natural;

end Restore.Heap;
