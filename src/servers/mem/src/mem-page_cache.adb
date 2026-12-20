with Mem.Physical_Map;

package body Mem.Page_Cache is

   use type Rose.Addresses.Physical_Page_Address;
   use type Rose.Objects.Object_Id;

   Max_Cached_Pages : constant := 2048;
   --  Enough for the read-only pages that the persistent processes map
   --  after a restore, with room left for commands' pages (#1834). With
   --  512, the persistent processes' pages filled the cache, every one
   --  mapped, and no command's page was ever cached.

   type Cached_Page is
      record
         Used     : Boolean := False;
         Page     : Rose.Objects.Page_Object_Id;
         Physical : Rose.Addresses.Physical_Page_Address := 0;
         Mappings : Natural := 0;
         Used_At  : Natural := 0;
      end record;

   Cache : array (1 .. Max_Cached_Pages) of Cached_Page;

   Clock : Natural := 0;
   --  Counts uses of cached pages, for Used_At: the entry with the
   --  lowest is the one used longest ago.

   procedure Touch (Index : Positive);
   --  Entry Index has just been used.

   function Oldest_Unmapped return Natural;
   --  The entry that nothing maps and that was used longest ago, or zero.

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Natural;
   --  The entry that caches Physical, or zero.

   -------------
   -- Acquire --
   -------------

   procedure Acquire (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Natural := Index_Of (Physical);
   begin
      if Index /= 0 then
         Cache (Index).Mappings := Cache (Index).Mappings + 1;
         Touch (Index);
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
      Index : Natural := 0;
   begin
      Replaced := 0;
      for I in Cache'Range loop
         if not Cache (I).Used then
            Index := I;
            exit;
         end if;
      end loop;

      if Index = 0 then
         Index := Oldest_Unmapped;
         if Index = 0 then
            return;
         end if;
         Replaced := Cache (Index).Physical;
      end if;

      Cache (Index) := (Used     => True,
                        Page     => Page,
                        Physical => Physical,
                        Mappings => 1,
                        Used_At  => 0);
      Touch (Index);
   end Add;

   -----------
   -- Evict --
   -----------

   procedure Evict
     (Physical : out Rose.Addresses.Physical_Page_Address;
      Success  : out Boolean)
   is
      Index : constant Natural := Oldest_Unmapped;
   begin
      if Index = 0 then
         Physical := 0;
         Success := False;
      else
         Physical := Cache (Index).Physical;
         Cache (Index).Used := False;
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
   begin
      for Item of Cache loop
         if Item.Used and then Item.Page = Page then
            return Item.Physical;
         end if;
      end loop;
      return 0;
   end Find;

   ------------
   -- Forget --
   ------------

   procedure Forget (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Natural := Index_Of (Physical);
   begin
      if Index /= 0 then
         Cache (Index).Used := False;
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
      for Item of Cache loop
         if Item.Used
           and then Item.Page >= Base
           and then Item.Page < Bound
         then
            Item.Used := False;
            if Item.Mappings = 0 then
               Mem.Physical_Map.Deallocate_Page (Item.Physical);
            end if;
         end if;
      end loop;
   end Forget_Range;

   --------------
   -- Index_Of --
   --------------

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Natural
   is
   begin
      for Index in Cache'Range loop
         if Cache (Index).Used and then Cache (Index).Physical = Physical then
            return Index;
         end if;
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
      Index : constant Natural := Index_Of (Physical);
   begin
      return Index = 0 or else Cache (Index).Mappings <= 1;
   end Is_Last_Mapping;

   ---------------------
   -- Oldest_Unmapped --
   ---------------------

   function Oldest_Unmapped return Natural is
      Result : Natural := 0;
   begin
      for I in Cache'Range loop
         if Cache (I).Used
           and then Cache (I).Mappings = 0
           and then (Result = 0
                     or else Cache (I).Used_At < Cache (Result).Used_At)
         then
            Result := I;
         end if;
      end loop;
      return Result;
   end Oldest_Unmapped;

   -------------
   -- Release --
   -------------

   procedure Release
     (Physical : Rose.Addresses.Physical_Page_Address;
      Cached   : out Boolean)
   is
      Index : constant Natural := Index_Of (Physical);
   begin
      Cached := Index /= 0;
      if Cached and then Cache (Index).Mappings > 0 then
         Cache (Index).Mappings := Cache (Index).Mappings - 1;
      end if;
   end Release;

   -----------
   -- Touch --
   -----------

   procedure Touch (Index : Positive) is
   begin
      if Clock = Natural'Last then
         for Item of Cache loop
            Item.Used_At := Item.Used_At / 2;
         end loop;
         Clock := Clock / 2;
      end if;
      Clock := Clock + 1;
      Cache (Index).Used_At := Clock;
   end Touch;

end Mem.Page_Cache;
