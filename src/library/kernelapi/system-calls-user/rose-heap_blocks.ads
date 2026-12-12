--  The blocks of a heap that grows upwards from a base, for the userland
--  run-time system's malloc, free and realloc (Rose.CRTL, #1561).
--
--  Every block has a header in front of its data, which keeps the data
--  aligned to Standard'Maximum_Alignment.
--
--  * A small block, of up to 512 bytes of data, belongs to a size class.
--    A freed small block goes on its class's free list, and an allocation
--    takes the first block from that list, so both take a constant time
--    and touch only the block. Small blocks are never split or merged.
--
--  * A large block comes from a list of the free large blocks only: the
--    smallest that is big enough (first-fit fragmented the heap too much
--    in the tests), and the rest of the block is split off if it is big
--    enough to be another large block. A freed large block is merged at
--    once with any free large block on either side of it: a free large
--    block has its size at its end as well as in its header, and the block
--    after it has a flag that says so.
--
--  * Either kind is cut from the top of the heap when no free block fits,
--    and a freed large block at the top goes back to it. Grow makes the
--    heap bigger when the top is reached. Since the top is kept, growing
--    the heap needs no walk of the blocks.
--
--  This package doesn't call Rose, so the host can test it
--  ("make test-heap-blocks"). It is not safe to call from two threads at
--  once: the run-time system has no tasking yet (#363).

with System.Storage_Elements;

generic
   with function Grow (Wanted : System.Address) return System.Address;
   --  Make the heap end at Wanted or above, and return where it ends now:
   --  below Wanted if it can't grow that far.
package Rose.Heap_Blocks is

   procedure Start (Base : System.Address);
   --  The heap starts, empty, at Base, which is aligned at least to
   --  Standard'Maximum_Alignment, and ends there until Grow is called.
   --  Start again forgets every block.

   function Allocate
     (Size : System.Storage_Elements.Storage_Count)
      return System.Address;
   --  The address of a new block of Size bytes, aligned to
   --  Standard'Maximum_Alignment. Null_Address if Size is 0, or if the heap
   --  can't grow enough to hold the block.

   procedure Deallocate (Ptr : System.Address);
   --  Free the block at Ptr, which Allocate or Reallocate gave. Nothing
   --  happens if Ptr is Null_Address or its block is free already.

   function Reallocate
     (Ptr  : System.Address;
      Size : System.Storage_Elements.Storage_Count)
      return System.Address;
   --  A block of Size bytes that starts with the data of the block at Ptr.
   --  That is Ptr itself if its block is big enough. Otherwise the data is
   --  copied to a new block, and the block at Ptr is freed, unless no new
   --  block can be had, when the result is Null_Address and Ptr is kept.
   --  The same as Allocate if Ptr is Null_Address.

   function Is_Consistent return Boolean;
   --  True if the blocks and the free lists agree with each other, as the
   --  description above says they should. For the tests: it walks every
   --  block.

   function Free_Large_Blocks return Natural;
   --  The number of blocks on the free list of large blocks. For the tests.

end Rose.Heap_Blocks;
