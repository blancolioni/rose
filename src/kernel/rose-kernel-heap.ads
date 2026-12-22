with System;

package Rose.Kernel.Heap is

   --  Kernel heap manager
   --
   --  The heap is one range of the kernel's address space, from
   --  Kernel_Virtual_Base up: first the memory that boot.s maps there, and
   --  then each region that Increase_Heap_Bound adds, mapped after it. A
   --  page of the heap is known by its frame, a Physical_Page_Address,
   --  which is the same on every architecture; Page_Address gives the
   --  address the kernel reaches it at (#187).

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

   function Allocate_Page return Rose.Addresses.Physical_Page_Address;
   --  A page of the heap, zeroed.

   procedure Free (Addr : Rose.Addresses.Virtual_Address);

   procedure Free_Page (Page : Rose.Addresses.Physical_Page_Address);
   --  Give back Page, which Allocate_Page returned. Allocate_Page uses
   --  freed pages before it takes new ones from the heap.

   function Page_Address
     (Page : Rose.Addresses.Physical_Page_Address)
      return System.Address;
   --  The address of the heap page whose frame is Page.

   function Address_Page
     (Address : System.Address)
      return Rose.Addresses.Physical_Page_Address;
   --  The frame of the heap page at Address.

   function Get_Physical_Address
     (Virtual : Virtual_Address)
      return Physical_Address;
   --  The physical address of Virtual, an address in the heap.

   function Get_Virtual_Address
     (Physical : Physical_Address)
      return Virtual_Address;
   --  The address in the heap of Physical, a physical address in a page
   --  of the heap.

   procedure Get_Status
     (Allocated : out Physical_Bytes;
      Available : out Physical_Bytes);

end Rose.Kernel.Heap;
