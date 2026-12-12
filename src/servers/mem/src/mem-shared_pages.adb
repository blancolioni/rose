with System.Storage_Elements;

with Rose.Console_IO;
with Rose.Limits;

with Mem.Calls;
with Mem.Physical_Map;

package body Mem.Shared_Pages is

   use type Rose.Addresses.Physical_Page_Address;
   use type Rose.Objects.Object_Id;

   Max_Shared_Pages : constant := 16384;
   --  64 MB of shared pages: eight full-screen 1920 x 1080 buffers of
   --  32-bit pixels (#1586), or twenty 1024 x 768 ones, for the screen
   --  and the display server's surfaces, with room for a resize, while a
   --  surface's old and new buffers both exist (#583).

   type Shared_Page is
      record
         Modified : Boolean := False;
         Unsaved  : Boolean := False;
         Page     : Rose.Objects.Object_Id := 0;
         Physical : Rose.Addresses.Physical_Page_Address := 0;
         Mappings : Natural := 0;
      end record;
   --  Modified is True if the page has been written since it was read
   --  from its region, and Unsaved if it has been written since the last
   --  checkpoint.

   type Shared_Page_Array is array (1 .. Max_Shared_Pages) of Shared_Page;

   type Index_Array is array (1 .. Max_Shared_Pages) of Positive;

   type Released_Array is
     array (1 .. Max_Shared_Pages) of Rose.Objects.Object_Id;

   --  The tables are mapped into mem at these addresses when it starts,
   --  from mem's own pages, as the page table is (#998), and not kept in
   --  its image: 32 KB more in mem's image broke every install (#1364).
   --  They come after the page table's, which end at 16#1240_0000#.

   Table_Base       : constant := 16#1300_0000#;
   By_Physical_Base : constant := 16#1310_0000#;
   Released_Base    : constant := 16#1320_0000#;

   --  Each table has 1 MB, and the largest, Table, needs 16384 entries of
   --  under 32 bytes each.

   Table : Shared_Page_Array
     with Import, Address => System'To_Address (Table_Base);
   Used_Count : Natural := 0;
   --  The pages are Table (1 .. Used_Count), with no gaps: Release moves
   --  the last into the place of the one it removes.

   By_Physical : Index_Array
     with Import, Address => System'To_Address (By_Physical_Base);
   --  By_Physical (1 .. Used_Count) has the indices of Table
   --  (1 .. Used_Count), in order of their physical pages, so that
   --  Index_Of is a binary search. A checkpoint asks Is_Shared about
   --  every dirty page, and its log index asks again for every leaf. A
   --  framebuffer has 768 shared pages or more, and a linear search of
   --  them kept mem in the index for seconds, while a fault waited
   --  (#745).

   Released : Released_Array
     with Import, Address => System'To_Address (Released_Base);
   Released_Count : Natural := 0;
   --  The pages released since the last checkpoint.

   --  Only the first Used_Count and Released_Count entries are read, so
   --  the mapped pages need no clearing.

   procedure Add_Released (Page : Rose.Objects.Object_Id);

   procedure Append
     (Item    : Shared_Page;
      Success : out Boolean);
   --  Add Item at the end of the table, unless it is full.

   function First_Position
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Positive;
   --  The first position in By_Physical (1 .. Used_Count) whose page isn't
   --  below Physical, or Used_Count + 1 if there is none.

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Natural;
   --  The entry for Physical, or zero.

   function Position_Of (Index : Positive) return Positive;
   --  The position of Table (Index) in By_Physical (1 .. Used_Count).

   -------------
   -- Acquire --
   -------------

   procedure Acquire (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Natural := Index_Of (Physical);
   begin
      if Index /= 0 then
         Table (Index).Mappings := Table (Index).Mappings + 1;
      end if;
   end Acquire;

   ---------
   -- Add --
   ---------

   procedure Add
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Success  : out Boolean)
   is
   begin
      Append ((Modified => False,
               Unsaved  => False,
               Page     => Page,
               Physical => Physical,
               Mappings => 1),
              Success);
   end Add;

   ------------------
   -- Add_Released --
   ------------------

   procedure Add_Released (Page : Rose.Objects.Object_Id) is
   begin
      for Item of Released (1 .. Released_Count) loop
         if Item = Page then
            return;
         end if;
      end loop;

      if Released_Count = Released'Last then
         Rose.Console_IO.Put_Line
           ("mem: too many released shared pages for one checkpoint");
         return;
      end if;

      Released_Count := Released_Count + 1;
      Released (Released_Count) := Page;
   end Add_Released;

   ------------
   -- Append --
   ------------

   procedure Append
     (Item    : Shared_Page;
      Success : out Boolean)
   is
   begin
      if Used_Count = Max_Shared_Pages then
         Success := False;
      else
         declare
            Position : constant Positive := First_Position (Item.Physical);
         begin
            By_Physical (Position + 1 .. Used_Count + 1) :=
              By_Physical (Position .. Used_Count);
            Used_Count := Used_Count + 1;
            Table (Used_Count) := Item;
            By_Physical (Position) := Used_Count;
         end;
         Success := True;
      end if;
   end Append;

   ----------------------------
   -- Clear_Checkpoint_Pages --
   ----------------------------

   procedure Clear_Checkpoint_Pages is
   begin
      for Item of Table (1 .. Used_Count) loop
         Item.Unsaved := False;
      end loop;
      Released_Count := 0;
   end Clear_Checkpoint_Pages;

   ----------
   -- Find --
   ----------

   function Find
     (Page : Rose.Objects.Page_Object_Id)
      return Rose.Addresses.Physical_Page_Address
   is
   begin
      for Item of Table (1 .. Used_Count) loop
         if Item.Page = Page then
            return Item.Physical;
         end if;
      end loop;
      return 0;
   end Find;

   --------------------
   -- First_Position --
   --------------------

   function First_Position
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Positive
   is
      Low  : Positive := 1;
      High : Positive := Used_Count + 1;
   begin
      while Low < High loop
         declare
            Middle : constant Positive := Low + (High - Low) / 2;
         begin
            if Table (By_Physical (Middle)).Physical < Physical then
               Low := Middle + 1;
            else
               High := Middle;
            end if;
         end;
      end loop;
      return Low;
   end First_Position;

   --------------------------
   -- Has_Checkpoint_Pages --
   --------------------------

   function Has_Checkpoint_Pages return Boolean is
   begin
      return Released_Count > 0
        or else (for some Item of Table (1 .. Used_Count) => Item.Unsaved);
   end Has_Checkpoint_Pages;

   --------------
   -- Index_Of --
   --------------

   function Index_Of
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Natural
   is
      Position : constant Positive := First_Position (Physical);
   begin
      if Position <= Used_Count
        and then Table (By_Physical (Position)).Physical = Physical
      then
         return By_Physical (Position);
      end if;
      return 0;
   end Index_Of;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize is

      Success : Boolean := True;

      procedure Map_Pages
        (Base  : System.Address;
         Bytes : Natural);
      --  Map pages of mem's own from Base, enough for Bytes.

      ---------------
      -- Map_Pages --
      ---------------

      procedure Map_Pages
        (Base  : System.Address;
         Bytes : Natural)
      is
         use System.Storage_Elements;
         Page  : Rose.Addresses.Physical_Page_Address;
      begin
         for I in 0 .. (Bytes + Rose.Limits.Page_Size - 1)
           / Rose.Limits.Page_Size - 1
         loop
            exit when not Success;
            Mem.Physical_Map.Allocate_Page (Page, Success);
            if Success then
               Mem.Calls.Load_Page
                 (Page,
                  Base + Storage_Offset (I * Rose.Limits.Page_Size));
            end if;
         end loop;
      end Map_Pages;

   begin
      Map_Pages (Table'Address,
                 Shared_Page_Array'Size / System.Storage_Unit);
      Map_Pages (By_Physical'Address,
                 Index_Array'Size / System.Storage_Unit);
      Map_Pages (Released'Address,
                 Released_Array'Size / System.Storage_Unit);

      if not Success then
         Rose.Console_IO.Put_Line
           ("mem: no memory for the shared page table");
      end if;
   end Initialize;

   ---------------
   -- Is_Shared --
   ---------------

   function Is_Shared
     (Physical : Rose.Addresses.Physical_Page_Address)
      return Boolean
   is
   begin
      return Index_Of (Physical) /= 0;
   end Is_Shared;

   ----------------------
   -- Iterate_Released --
   ----------------------

   procedure Iterate_Released
     (Action : not null access
        procedure (Page : Rose.Objects.Page_Object_Id))
   is
   begin
      for Page of Released (1 .. Released_Count) loop
         Action (Page);
      end loop;
   end Iterate_Released;

   ---------------------
   -- Iterate_Unsaved --
   ---------------------

   procedure Iterate_Unsaved
     (Action : not null access
        procedure (Page     : Rose.Objects.Page_Object_Id;
                   Physical : Rose.Addresses.Physical_Page_Address))
   is
   begin
      for Item of Table (1 .. Used_Count) loop
         if Item.Unsaved then
            Action (Item.Page, Item.Physical);
         end if;
      end loop;
   end Iterate_Unsaved;

   -----------------
   -- Position_Of --
   -----------------

   function Position_Of (Index : Positive) return Positive is
      Position : Positive := First_Position (Table (Index).Physical);
   begin

      --  Two entries never have the same physical page, so this is the
      --  first position, but stepping on keeps it right if they did.

      while Position < Used_Count and then By_Physical (Position) /= Index loop
         Position := Position + 1;
      end loop;
      return Position;
   end Position_Of;

   -------------
   -- Release --
   -------------

   procedure Release
     (Physical : Rose.Addresses.Physical_Page_Address;
      Last     : out Boolean;
      Modified : out Boolean)
   is
      Index : constant Natural := Index_Of (Physical);
   begin
      Last := False;
      Modified := False;

      if Index = 0 then
         return;
      end if;

      if Table (Index).Mappings > 1 then
         Table (Index).Mappings := Table (Index).Mappings - 1;
      else
         Last := True;
         Modified := Table (Index).Modified;
         Add_Released (Table (Index).Page);

         --  Both positions are found before By_Physical changes. The last
         --  entry moves to Index, so its position names Index from now on.

         declare
            Removed : constant Positive := Position_Of (Index);
         begin
            if Index /= Used_Count then
               By_Physical (Position_Of (Used_Count)) := Index;
            end if;
            By_Physical (Removed .. Used_Count - 1) :=
              By_Physical (Removed + 1 .. Used_Count);
         end;

         Table (Index) := Table (Used_Count);
         Table (Used_Count) := (others => <>);
         Used_Count := Used_Count - 1;
      end if;
   end Release;

   -------------
   -- Restore --
   -------------

   procedure Restore
     (Page     : Rose.Objects.Page_Object_Id;
      Physical : Rose.Addresses.Physical_Page_Address;
      Success  : out Boolean)
   is
   begin
      if Find (Page) /= 0 then
         Success := False;
         return;
      end if;

      Append ((Modified => True,
               Unsaved  => True,
               Page     => Page,
               Physical => Physical,
               Mappings => 0),
              Success);
   end Restore;

   ------------------
   -- Set_Modified --
   ------------------

   procedure Set_Modified (Physical : Rose.Addresses.Physical_Page_Address) is
      Index : constant Natural := Index_Of (Physical);
   begin
      if Index /= 0 then
         Table (Index).Modified := True;
         Table (Index).Unsaved := True;
      end if;
   end Set_Modified;

   ---------------------
   -- Unsave_Modified --
   ---------------------

   procedure Unsave_Modified is
   begin
      for Item of Table (1 .. Used_Count) loop
         if Item.Modified then
            Item.Unsaved := True;
         end if;
      end loop;
   end Unsave_Modified;

end Mem.Shared_Pages;
