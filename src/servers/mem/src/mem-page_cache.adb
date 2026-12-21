with System;

with Rose.Console_IO;

with Mem.Own_Pages;
with Mem.Physical_Map;

package body Mem.Page_Cache is

   use type Rose.Addresses.Physical_Page_Address;
   use type Rose.Objects.Object_Id;

   --  The cache is sized when mem starts, from its physical pages, and
   --  mapped into mem at these addresses from mem's own pages, as the
   --  page table is (#998). Each part has room for the largest cache,
   --  and only the pages that this one needs are mapped (#1834).

   Max_Entries : constant := 65_536;
   Max_Buckets : constant := 2 * Max_Entries;

   Min_Entries : constant := 2048;
   --  With 512, the persistent processes' pages filled the cache, every
   --  one mapped, and no command's page was ever cached (#1834).

   Pages_Per_Entry : constant := 4;
   --  One entry for each four of mem's physical pages: room for what the
   --  persistent processes map, and for commands' pages, which Reclaim
   --  gives back when memory is short and no clean page of a process is
   --  left.

   Cache_Base       : constant := 16#1500_0000#;
   By_Page_Base     : constant := 16#1580_0000#;
   By_Physical_Base : constant := 16#15C0_0000#;

   subtype Entry_Index is Natural range 0 .. Max_Entries;
   --  Zero ends a list.

   type Cached_Page is
      record
         Used      : Boolean;
         Page      : Rose.Objects.Page_Object_Id;
         Physical  : Rose.Addresses.Physical_Page_Address;
         Mappings  : Natural;
         Next_Page : Entry_Index;
         --  The next entry in Page's bucket, or the next free entry
         Next_Phys : Entry_Index;
         --  The next entry in Physical's bucket
         Older     : Entry_Index;
         Newer     : Entry_Index;
         --  Neighbours in the list of entries that nothing maps
      end record;
   --  Own_Pages fills the cache with zeros: an entry that isn't used.

   type Cache_Array is array (1 .. Max_Entries) of Cached_Page;
   type Bucket_Array is array (0 .. Max_Buckets - 1) of Entry_Index;

   Entry_Bytes : constant Positive := Cache_Array'Component_Size / 8;
   --  The bytes from one entry to the next

   Cache : Cache_Array
     with Import, Address => System'To_Address (Cache_Base);

   By_Page : Bucket_Array
     with Import, Address => System'To_Address (By_Page_Base);

   By_Physical : Bucket_Array
     with Import, Address => System'To_Address (By_Physical_Base);
   --  Entries are found through two hash tables, one by store page and
   --  one by physical page, each with at least twice as many buckets as
   --  entries, so that a fault doesn't scan the whole cache (#1834).

   Cache_Table       : Mem.Own_Pages.Own_Table :=
                         (Base   => System'To_Address (Cache_Base),
                          Mapped => 0);
   By_Page_Table     : Mem.Own_Pages.Own_Table :=
                         (Base   => System'To_Address (By_Page_Base),
                          Mapped => 0);
   By_Physical_Table : Mem.Own_Pages.Own_Table :=
                         (Base   => System'To_Address (By_Physical_Base),
                          Mapped => 0);

   Last_Entry   : Entry_Index := 0;
   --  The entries that Initialize mapped. Zero until then, and if it
   --  could map none, so that nothing is cached.
   Bucket_Count : Positive := 1;
   --  A power of two, so that a bucket is a store or physical page
   --  masked with Bucket_Count - 1: mem has no 64-bit division.

   Free_List   : Entry_Index := 0;
   --  Entries given back, linked by Next_Page
   Free_Count  : Natural := 0;
   --  How many entries Free_List has
   Never_Used  : Entry_Index := 1;
   --  The first entry that has never been used, or zero when all have

   Oldest      : Entry_Index := 0;
   Newest      : Entry_Index := 0;
   --  The entries that nothing maps, in the order in which their last
   --  mapping went. Oldest is the one that has gone unused longest.

   function Page_Bucket
     (Page : Rose.Objects.Page_Object_Id)
      return Natural
   is (Natural (Page and Rose.Objects.Object_Id (Bucket_Count - 1)));

   function Physical_Bucket
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Natural
   is (Natural
         (Physical
          and Rose.Addresses.Physical_Page_Address (Bucket_Count - 1)));

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Entry_Index;
   --  The entry that caches Physical, or zero.

   procedure Append_Unmapped (Index : Positive);
   --  Nothing maps entry Index now: put it at the new end of the list.

   procedure Remove_Unmapped (Index : Positive);
   --  Take entry Index out of the list of entries that nothing maps.

   procedure Remove (Index : Positive);
   --  Take entry Index out of the cache, and give it back.

   function Take_Free return Entry_Index;
   --  An entry that is free, from those given back or else one that has
   --  never been used, or zero if there is none.

   procedure Insert
     (Index    : Positive;
      Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Mappings : Natural);
   --  Use the free entry Index for Physical, which holds Page.

   -------------
   -- Acquire --
   -------------

   procedure Acquire (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Entry_Index := Index_Of (Physical);
   begin
      if Index /= 0 then
         if Cache (Index).Mappings = 0 then
            Remove_Unmapped (Index);
         end if;
         Cache (Index).Mappings := Cache (Index).Mappings + 1;
      end if;
   end Acquire;

   ---------
   -- Add --
   ---------

   procedure Add
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Replaced : out Rose.Addresses.Physical_Page_Address)
   is
      Index : Entry_Index := Take_Free;
   begin
      Replaced := 0;

      if Index = 0 and then Oldest /= 0 then
         Replaced := Cache (Oldest).Physical;
         Remove (Oldest);
         Index := Take_Free;
      end if;

      if Index /= 0 then
         Insert (Index, Page, Physical, Mappings => 1);
      end if;
   end Add;

   ------------------
   -- Add_Unmapped --
   ------------------

   procedure Add_Unmapped
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Added    : out Boolean)
   is
      Index : constant Entry_Index := Take_Free;
   begin
      Added := Index /= 0;
      if Added then
         Insert (Index, Page, Physical, Mappings => 0);
         Append_Unmapped (Index);
      end if;
   end Add_Unmapped;

   ---------------------
   -- Append_Unmapped --
   ---------------------

   procedure Append_Unmapped (Index : Positive) is
   begin
      Cache (Index).Older := Newest;
      Cache (Index).Newer := 0;
      if Newest = 0 then
         Oldest := Index;
      else
         Cache (Newest).Newer := Index;
      end if;
      Newest := Index;
   end Append_Unmapped;

   -----------
   -- Evict --
   -----------

   procedure Evict
     (Physical : out Rose.Addresses.Physical_Page_Address;
      Success  : out Boolean)
   is
   begin
      if Oldest = 0 then
         Physical := 0;
         Success := False;
      else
         Physical := Cache (Oldest).Physical;
         Remove (Oldest);
         Success := True;
      end if;
   end Evict;

   ----------
   -- Find --
   ----------

   function Find
     (Page : Rose.Objects.Page_Object_Id)
      return Rose.Addresses.Physical_Page_Address
   is
      Index : Entry_Index :=
                (if Last_Entry = 0 then 0 else By_Page (Page_Bucket (Page)));
   begin
      while Index /= 0 loop
         if Cache (Index).Page = Page then
            return Cache (Index).Physical;
         end if;
         Index := Cache (Index).Next_Page;
      end loop;
      return 0;
   end Find;

   ------------
   -- Forget --
   ------------

   procedure Forget (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Entry_Index := Index_Of (Physical);
   begin
      if Index /= 0 then
         Remove (Index);
      end if;
   end Forget;

   ------------------
   -- Forget_Range --
   ------------------

   procedure Forget_Range
     (Base  : Rose.Objects.Object_Id;
      Bound : Rose.Objects.Object_Id)
   is
   begin
      --  A region is released rarely, so this goes through every entry
      --  rather than every page of the range, which can be far larger.

      for Index in 1 .. Last_Entry loop
         if Cache (Index).Used
           and then Cache (Index).Page >= Base
           and then Cache (Index).Page < Bound
         then
            if Cache (Index).Mappings = 0 then
               Mem.Physical_Map.Deallocate_Page (Cache (Index).Physical);
            end if;
            Remove (Index);
         end if;
      end loop;
   end Forget_Range;

   ------------------
   -- Free_Entries --
   ------------------

   function Free_Entries return Natural is
   begin
      return Free_Count
        + (if Never_Used = 0 or else Never_Used > Last_Entry then 0
           else Last_Entry - Never_Used + 1);
   end Free_Entries;

   --------------
   -- Index_Of --
   --------------

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Entry_Index
   is
      Index : Entry_Index :=
                (if Last_Entry = 0 then 0
                 else By_Physical (Physical_Bucket (Physical)));
   begin
      while Index /= 0 loop
         if Cache (Index).Physical = Physical then
            return Index;
         end if;
         Index := Cache (Index).Next_Phys;
      end loop;
      return 0;
   end Index_Of;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is
      Physical : constant Natural :=
                   Natural (Mem.Physical_Map.Available_Pages);
      Entries  : constant Natural :=
                   Natural'Min
                     (Max_Entries,
                      Natural'Max (Min_Entries,
                                   Physical / Pages_Per_Entry));
      Buckets  : Positive := 1;
      Success  : Boolean;
   begin
      while Buckets < 2 * Entries loop
         Buckets := Buckets * 2;
      end loop;

      --  Own_Pages fills the pages with zeros, so every bucket starts out
      --  empty, and every entry unused.

      Mem.Own_Pages.Extend (By_Page_Table, Buckets * 4, Success);
      if Success then
         Mem.Own_Pages.Extend (By_Physical_Table, Buckets * 4, Success);
      end if;

      if not Success then
         Rose.Console_IO.Put_Line ("mem: no memory for the page cache");
         return;
      end if;

      Mem.Own_Pages.Extend (Cache_Table, Entries * Entry_Bytes, Success);

      --  Without every page, the cache has the entries that it has pages
      --  for.

      Bucket_Count := Buckets;
      Last_Entry :=
        Natural'Min (Entries, Cache_Table.Mapped / Entry_Bytes);

      Rose.Console_IO.Put ("mem: page cache: ");
      Rose.Console_IO.Put (Last_Entry);
      Rose.Console_IO.Put (" entries, ");
      Rose.Console_IO.Put (Bucket_Count);
      Rose.Console_IO.Put_Line (" buckets");
   end Initialize;

   ------------
   -- Insert --
   ------------

   procedure Insert
     (Index    : Positive;
      Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Mappings : Natural)
   is
   begin
      Cache (Index) := (Used      => True,
                        Page      => Page,
                        Physical  => Physical,
                        Mappings  => Mappings,
                        Next_Page => By_Page (Page_Bucket (Page)),
                        Next_Phys => By_Physical (Physical_Bucket (Physical)),
                        Older     => 0,
                        Newer     => 0);
      By_Page (Page_Bucket (Page)) := Index;
      By_Physical (Physical_Bucket (Physical)) := Index;
   end Insert;

   ---------------------
   -- Is_Last_Mapping --
   ---------------------

   function Is_Last_Mapping
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Boolean
   is
      Index : constant Entry_Index := Index_Of (Physical);
   begin
      return Index = 0 or else Cache (Index).Mappings <= 1;
   end Is_Last_Mapping;

   -------------
   -- Release --
   -------------

   procedure Release
     (Physical : Rose.Addresses.Physical_Page_Address;
      Cached   : out Boolean)
   is
      Index : constant Entry_Index := Index_Of (Physical);
   begin
      Cached := Index /= 0;
      if Cached and then Cache (Index).Mappings > 0 then
         Cache (Index).Mappings := Cache (Index).Mappings - 1;
         if Cache (Index).Mappings = 0 then
            Append_Unmapped (Index);
         end if;
      end if;
   end Release;

   ------------
   -- Remove --
   ------------

   procedure Remove (Index : Positive) is
      Item : Cached_Page renames Cache (Index);

      procedure Unlink_Page;
      procedure Unlink_Physical;

      -----------------
      -- Unlink_Page --
      -----------------

      procedure Unlink_Page is
         Bucket : constant Natural := Page_Bucket (Item.Page);
         Prev   : Entry_Index := 0;
         Next   : Entry_Index := By_Page (Bucket);
      begin
         while Next /= 0 and then Next /= Index loop
            Prev := Next;
            Next := Cache (Next).Next_Page;
         end loop;
         if Next = Index then
            if Prev = 0 then
               By_Page (Bucket) := Item.Next_Page;
            else
               Cache (Prev).Next_Page := Item.Next_Page;
            end if;
         end if;
      end Unlink_Page;

      ---------------------
      -- Unlink_Physical --
      ---------------------

      procedure Unlink_Physical is
         Bucket : constant Natural := Physical_Bucket (Item.Physical);
         Prev   : Entry_Index := 0;
         Next   : Entry_Index := By_Physical (Bucket);
      begin
         while Next /= 0 and then Next /= Index loop
            Prev := Next;
            Next := Cache (Next).Next_Phys;
         end loop;
         if Next = Index then
            if Prev = 0 then
               By_Physical (Bucket) := Item.Next_Phys;
            else
               Cache (Prev).Next_Phys := Item.Next_Phys;
            end if;
         end if;
      end Unlink_Physical;

   begin
      if not Item.Used then
         return;
      end if;

      Unlink_Page;
      Unlink_Physical;
      if Item.Mappings = 0 then
         Remove_Unmapped (Index);
      end if;

      Item.Used := False;
      Item.Physical := 0;
      Item.Mappings := 0;
      Item.Next_Phys := 0;
      Item.Next_Page := Free_List;
      Free_List := Index;
      Free_Count := Free_Count + 1;
   end Remove;

   ---------------------
   -- Remove_Unmapped --
   ---------------------

   procedure Remove_Unmapped (Index : Positive) is
      Item : Cached_Page renames Cache (Index);
   begin
      if Item.Older = 0 then
         Oldest := Item.Newer;
      else
         Cache (Item.Older).Newer := Item.Newer;
      end if;
      if Item.Newer = 0 then
         Newest := Item.Older;
      else
         Cache (Item.Newer).Older := Item.Older;
      end if;
      Item.Older := 0;
      Item.Newer := 0;
   end Remove_Unmapped;

   ---------------
   -- Take_Free --
   ---------------

   function Take_Free return Entry_Index is
      Index : Entry_Index := 0;
   begin
      if Free_List /= 0 then
         Index := Free_List;
         Free_List := Cache (Index).Next_Page;
         Free_Count := Free_Count - 1;
      elsif Never_Used /= 0 and then Never_Used <= Last_Entry then
         Index := Never_Used;
         Never_Used :=
           (if Never_Used = Last_Entry then 0 else Never_Used + 1);
      end if;
      return Index;
   end Take_Free;

end Mem.Page_Cache;
