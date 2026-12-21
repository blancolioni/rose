with Rose.Addresses;
with Rose.Objects;

package Mem.Page_Cache is

   --  Physical pages that hold pages of read-only segments, by the store
   --  page they hold (#200). A fault on such a page that is already in
   --  memory maps the same physical page, without reading the store, so
   --  the processes that map it share it. Each cached page counts its
   --  mappings; one that nothing maps stays cached until its memory is
   --  needed.

   procedure Initialize;
   --  Size the cache from mem's physical pages, and map its tables: once,
   --  when mem starts, after the page table (#1834). Until then, and if
   --  mem has no pages for them, nothing is cached.

   function Find
     (Page : Rose.Objects.Page_Object_Id)
      return Rose.Addresses.Physical_Page_Address;
   --  The physical page that holds the store page Page, or zero if none
   --  does.

   procedure Add
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Replaced : out Rose.Addresses.Physical_Page_Address);
   --  Cache Physical, which holds the store page Page and has just been
   --  mapped once. If the cache is full, the page that has gone unmapped
   --  longest makes way for it, and Replaced is that page, which the
   --  caller frees; otherwise Replaced is zero. If every cached page is
   --  mapped, Physical is not cached.

   procedure Add_Unmapped
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Added    : out Boolean);
   --  Cache Physical, which holds the store page Page and which nothing
   --  maps yet: a page read ahead of a fault (#1835). It takes only an
   --  entry that is free, and never makes another page give way, so that
   --  a page that may never be used doesn't push out one that was. Added
   --  is False if no entry is free; the caller then frees Physical.

   function Free_Entries return Natural;
   --  How many pages Add_Unmapped can take now.

   procedure Acquire (Physical : Rose.Addresses.Physical_Page_Address);
   --  Count one more mapping of the cached page Physical.

   procedure Release
     (Physical : Rose.Addresses.Physical_Page_Address;
      Cached   : out Boolean);
   --  Count one mapping fewer of Physical. Cached is False if Physical is
   --  not a cached page, in which case the caller frees it.

   procedure Evict
     (Physical : out Rose.Addresses.Physical_Page_Address;
      Success  : out Boolean);
   --  Take out of the cache a page that nothing maps, so that its memory
   --  can be used again. Success is False if there is none.

   function Is_Last_Mapping
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Boolean;
   --  Physical is not a cached page, or only one process maps it: a page
   --  that can be unmapped to use its memory again (#1116).

   procedure Forget_Range
     (Base  : Rose.Objects.Object_Id;
      Bound : Rose.Objects.Object_Id);
   --  Take every store page from Base to Bound - 1 out of the cache: the
   --  store has released their region, and gives the pages to another
   --  once mem has taken the range (#1297), so a cached copy would be
   --  read in place of the new region's page. A page that nothing maps
   --  is freed. A mapped one is freed by whoever unmaps it last, as a
   --  page that was never cached is (Release).

   procedure Forget (Physical : Rose.Addresses.Physical_Page_Address);
   --  Take Physical out of the cache, if it is there, because its last
   --  mapping has gone and its memory is used again.

end Mem.Page_Cache;
