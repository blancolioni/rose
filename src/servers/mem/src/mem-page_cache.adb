with Mem.Physical_Map;

package body Mem.Page_Cache is

   use type Rose.Addresses.Physical_Page_Address;
   use type Rose.Objects.Object_Id;

   Max_Cached_Pages : constant := 2048;
   --  Enough for the read-only pages that the persistent processes map
   --  after a restore, with room left for commands' pages (#1834). With
   --  512, the persistent processes' pages filled the cache, every one
   --  mapped, and no command's page was ever cached.

   Bucket_Count : constant := 4096;
   --  Entries are found through two hash tables, one by store page and
   --  one by physical page, each with twice as many buckets as entries,
   --  so that a fault doesn't scan the whole cache (#1834).

   subtype Entry_Index is Natural range 0 .. Max_Cached_Pages;
   --  Zero ends a list.

   subtype Bucket_Index is Natural range 0 .. Bucket_Count - 1;

   type Cached_Page is
      record
         Used      : Boolean := False;
         Page      : Rose.Objects.Page_Object_Id;
         Physical  : Rose.Addresses.Physical_Page_Address := 0;
         Mappings  : Natural := 0;
         Next_Page : Entry_Index := 0;
         --  The next entry in Page's bucket, or the next free entry
         Next_Phys : Entry_Index := 0;
         --  The next entry in Physical's bucket
         Older     : Entry_Index := 0;
         Newer     : Entry_Index := 0;
         --  Neighbours in the list of entries that nothing maps
      end record;

   Cache : array (1 .. Max_Cached_Pages) of Cached_Page;

   By_Page     : array (Bucket_Index) of Entry_Index := (others => 0);
   By_Physical : array (Bucket_Index) of Entry_Index := (others => 0);

   Free_List   : Entry_Index := 0;
   --  Entries given back, linked by Next_Page
   Never_Used  : Entry_Index := 1;
   --  The first entry that has never been used, or zero when all have

   Oldest      : Entry_Index := 0;
   Newest      : Entry_Index := 0;
   --  The entries that nothing maps, in the order in which their last
   --  mapping went. Oldest is the one that has gone unused longest.

   function Page_Bucket
     (Page : Rose.Objects.Page_Object_Id)
      return Bucket_Index
   is (Bucket_Index (Page mod Bucket_Count));

   function Physical_Bucket
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Bucket_Index
   is (Bucket_Index (Physical mod Bucket_Count));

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
      Index : Entry_Index;
   begin
      Replaced := 0;

      if Free_List /= 0 then
         Index := Free_List;
         Free_List := Cache (Index).Next_Page;
      elsif Never_Used /= 0 then
         Index := Never_Used;
         Never_Used :=
           (if Never_Used = Max_Cached_Pages then 0 else Never_Used + 1);
      elsif Oldest /= 0 then
         Replaced := Cache (Oldest).Physical;
         Remove (Oldest);
         Index := Free_List;
         Free_List := Cache (Index).Next_Page;
      else
         return;
      end if;

      Cache (Index) := (Used      => True,
                        Page      => Page,
                        Physical  => Physical,
                        Mappings  => 1,
                        Next_Page => By_Page (Page_Bucket (Page)),
                        Next_Phys => By_Physical (Physical_Bucket (Physical)),
                        Older     => 0,
                        Newer     => 0);
      By_Page (Page_Bucket (Page)) := Index;
      By_Physical (Physical_Bucket (Physical)) := Index;
   end Add;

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
      Index : Entry_Index := By_Page (Page_Bucket (Page));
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

      for Index in Cache'Range loop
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

   --------------
   -- Index_Of --
   --------------

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Entry_Index
   is
      Index : Entry_Index := By_Physical (Physical_Bucket (Physical));
   begin
      while Index /= 0 loop
         if Cache (Index).Physical = Physical then
            return Index;
         end if;
         Index := Cache (Index).Next_Phys;
      end loop;
      return 0;
   end Index_Of;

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
         Bucket : constant Bucket_Index := Page_Bucket (Item.Page);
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
         Bucket : constant Bucket_Index := Physical_Bucket (Item.Physical);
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

end Mem.Page_Cache;
