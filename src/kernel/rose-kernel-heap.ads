package Rose.Kernel.Heap is

   --  Kernel heap manager

   procedure Initialise_Heap
     (Required : Physical_Bytes);

   function Available_Heap return Physical_Bytes;
   --  The heap below the bound that is not yet allocated, and the pages
   --  that Free_Page gave back.

   function Contiguous_Heap return Virtual_Bytes;
   --  The heap below the bound that is not yet allocated: the most that
   --  Allocate can take at once without exhausting the heap.

   procedure Increase_Heap_Bound
     (Start  : Physical_Address;
      Amount : Physical_Bytes);
   --  Add the memory from Start to the heap, as a new region. The kernel
   --  panics if Regions_Full.

   function Regions_Full return Boolean;
   --  True if the heap can take no more regions, so the kernel must not
   --  ask mem for more memory (#1468).

   --  Allocate Count bytes, which are all zeroed.
   function Allocate
     (Count : Virtual_Bytes;
      Align : Virtual_Bytes := 4)
     return Rose.Addresses.Virtual_Address;

   --  Page at a time allocation (also zeroed).
   --  Both versions are identical, except for the address they return
   function Allocate_Page return Rose.Addresses.Virtual_Page_Address;
   function Allocate_Page return Rose.Addresses.Physical_Page_Address;

   procedure Free (Addr : Rose.Addresses.Virtual_Address);

   procedure Free_Page (Page : Rose.Addresses.Virtual_Page_Address);
   --  Give back Page, which Allocate_Page returned. Allocate_Page uses
   --  freed pages before it takes new ones from the heap.

   function Get_Physical_Page
     (Virtual_Page : Virtual_Page_Address)
      return Physical_Page_Address;

   function Get_Virtual_Page
     (Physical_Page : Physical_Page_Address)
      return Virtual_Page_Address;

   function Get_Physical_Address
     (Virtual : Virtual_Address)
      return Physical_Address;

   function Get_Virtual_Address
     (Physical : Physical_Address)
      return Virtual_Address;

   function Push_IPC_Page return Rose.Addresses.Virtual_Page_Address;
   procedure Pop_IPC_Page;

   procedure Get_Status
     (Allocated : out Physical_Bytes;
      Available : out Physical_Bytes);

end Rose.Kernel.Heap;
