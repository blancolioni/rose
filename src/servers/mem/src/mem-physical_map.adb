with Rose.Console_IO;
with Rose.Limits;

package body Mem.Physical_Map is

   use Rose.Addresses;

   type Allocated_Block is new Rose.Words.Word_64;

   Allocated_Block_Count : constant :=
                             Rose.Limits.Max_Physical_Pages
                               / Allocated_Block'Size;

   type Allocated_Block_Array is
     array (Physical_Page_Address range 0 .. Allocated_Block_Count - 1)
     of Allocated_Block;

   Allocation_Map : Allocated_Block_Array := (others => 0);

   Total_Pages    : Rose.Words.Word := 0;
   Current_Allocated_Pages : Rose.Words.Word := 0;

   type Physical_Region is
      record
         Base, Bound    : Physical_Page_Address;
         Map_Base       : Physical_Page_Address;
         Map_Bound      : Physical_Page_Address;
         Map_Page_Cap   : Rose.Capabilities.Capability;
         Unmap_Page_Cap : Rose.Capabilities.Capability;
         Set_Page_Cap   : Rose.Capabilities.Capability;
      end record;

   Max_Regions : constant := 4;
   type Region_Count is range 0 .. Max_Regions;
   subtype Region_Index is Region_Count range 1 .. Region_Count'Last;

   Region_Table      : array (Region_Index) of Physical_Region;
   Number_Of_Regions : Region_Count := 0;

   ----------------
   -- Add_Region --
   ----------------

   procedure Add_Region
     (Base, Bound    : Rose.Addresses.Physical_Page_Address;
      Map_Page_Cap   : Rose.Capabilities.Capability;
      Unmap_Page_Cap : Rose.Capabilities.Capability;
      Set_Page_Cap   : Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Map_Start : constant Physical_Page_Address :=
                    (if Number_Of_Regions = 0
                     then 0
                     else Region_Table (Number_Of_Regions).Map_Bound);
      --  Map_Bound is the block after the region's last. Starting the
      --  next region one further on left a block that was in no region,
      --  which Allocate_Page took as the next region's, and gave out the
      --  pages below its base (#1773).
      Max_Pages : constant Physical_Page_Address :=
                    (if Map_Start > Allocation_Map'Last
                     then 0
                     else (Allocation_Map'Last + 1 - Map_Start)
                     * Allocated_Block'Size);
      --  The pages of the allocation map that are left for this region
      Last      : constant Physical_Page_Address :=
                    (if Bound - Base > Max_Pages
                     then Base + Max_Pages
                     else Bound);
      --  The region's bound, if the map has room for all of it
      Used_Bits : constant Physical_Page_Address :=
                    (Last - Base) mod Allocated_Block'Size;
      Map_Bound : constant Physical_Page_Address :=
                    Map_Start
                      + (Last - Base + Allocated_Block'Size - 1)
                    / Allocated_Block'Size;
   begin
      if Number_Of_Regions = Max_Regions or else Last = Base then
         Rose.Console_IO.Put ("mem: no room for physical memory region ");
         Rose.Console_IO.Put (Rose.Words.Word (Base) * 4096);
         Rose.Console_IO.Put (" - ");
         Rose.Console_IO.Put (Rose.Words.Word (Bound) * 4096);
         Rose.Console_IO.New_Line;
         return;
      end if;

      if Last /= Bound then
         Rose.Console_IO.Put ("mem: using physical memory up to ");
         Rose.Console_IO.Put (Rose.Words.Word (Last) * 4096);
         Rose.Console_IO.Put (" of ");
         Rose.Console_IO.Put (Rose.Words.Word (Bound) * 4096);
         Rose.Console_IO.New_Line;
      end if;

      Number_Of_Regions := Number_Of_Regions + 1;
      Region_Table (Number_Of_Regions) :=
        (Base, Last, Map_Start, Map_Bound,
         Map_Page_Cap, Unmap_Page_Cap, Set_Page_Cap);

      --  Blocks count pages from Base, and the last one may be only partly
      --  in the region: its pages past Last are marked allocated, so that
      --  they are never given out (#1690).

      if Used_Bits /= 0 then
         Allocation_Map (Map_Bound - 1) :=
           Allocated_Block'Last - (2 ** Natural (Used_Bits) - 1);
      end if;
      Total_Pages := Total_Pages + Rose.Words.Word (Last - Base);

   end Add_Region;

   -------------------
   -- Allocate_Page --
   -------------------

   procedure Allocate_Page
     (Page    : out Rose.Addresses.Physical_Page_Address;
      Success : out Boolean)
   is
      use type Rose.Words.Word;
      Region : Region_Index := Region_Index'First;
   begin
      for I in Allocation_Map'Range loop
         if Region_Table (Region).Map_Bound <= I then
            if Region = Number_Of_Regions then
               Success := False;
               return;
            end if;
            Region := Region + 1;
         end if;

         if Allocation_Map (I) /= Allocated_Block'Last then
            Page := Region_Table (Region).Base
              + Allocated_Block'Size * (I - Region_Table (Region).Map_Base);
            declare
               It : Allocated_Block := Allocation_Map (I);
               Offset : Natural := 0;
            begin
               while It mod 2 = 1 loop
                  It := It / 2;
                  Offset := Offset + 1;
               end loop;
               Allocation_Map (I) := Allocation_Map (I)
                 or 2 ** Offset;
               Page := Page + Physical_Page_Address (Offset);
               Success := True;
               Current_Allocated_Pages := Current_Allocated_Pages + 1;
               return;
            end;
         end if;
      end loop;
      Success := False;
   end Allocate_Page;

   ---------------------
   -- Allocated_Pages --
   ---------------------

   function Allocated_Pages return Rose.Words.Word is
   begin
      return Current_Allocated_Pages;
   end Allocated_Pages;

   ---------------------
   -- Available_Pages --
   ---------------------

   function Available_Pages return Rose.Words.Word is
      use type Rose.Words.Word;
   begin
      return Total_Pages - Current_Allocated_Pages;
   end Available_Pages;

   ---------------------
   -- Deallocate_Page --
   ---------------------

   procedure Deallocate_Page (Page : Rose.Addresses.Physical_Page_Address) is
      use type Rose.Words.Word;
   begin
      for I in 1 .. Number_Of_Regions loop
         if Page in Region_Table (I).Base .. Region_Table (I).Bound - 1 then
            declare
               M : Allocated_Block renames
                     Allocation_Map (Region_Table (I).Map_Base
                                     + (Page - Region_Table (I).Base)
                                     / Allocated_Block'Size);
            begin
               M := M and not
                 (2 ** Natural ((Page - Region_Table (I).Base)
                                mod Allocated_Block'Size));
            end;
            Current_Allocated_Pages := Current_Allocated_Pages - 1;
            return;
         end if;
      end loop;
   end Deallocate_Page;

   ----------------
   -- Region_Cap --
   ----------------

   function Region_Map_Page_Cap
     (Page : Rose.Addresses.Physical_Page_Address)
      return Rose.Capabilities.Capability
   is
   begin
      for Region of Region_Table loop
         if Page in Region.Base .. Region.Bound - 1 then
            return Region.Map_Page_Cap;
         end if;
      end loop;
      return 0;
   end Region_Map_Page_Cap;

   -------------------------
   -- Region_Set_Page_Cap --
   -------------------------

   function Region_Set_Page_Cap
     (Page : Rose.Addresses.Physical_Page_Address)
      return Rose.Capabilities.Capability
   is
   begin
      for Region of Region_Table loop
         if Page in Region.Base .. Region.Bound - 1 then
            return Region.Set_Page_Cap;
         end if;
      end loop;
      return 0;
   end Region_Set_Page_Cap;

   ---------------------------
   -- Region_Unmap_Page_Cap --
   ---------------------------

   function Region_Unmap_Page_Cap
      return Rose.Capabilities.Capability
   is
   begin
      return Region_Table (1).Unmap_Page_Cap;
   end Region_Unmap_Page_Cap;

   -----------------
   -- Take_Memory --
   -----------------

   --  The kernel's heap needs contiguous pages. They are the highest run
   --  of free pages in the first region that has enough, and are marked
   --  allocated, so that no process is given one of them afterwards.
   --  Taking the top of the region by moving its bound gave the kernel
   --  pages that processes had, and left them in the allocation map, so
   --  that processes were given pages of the kernel's heap later, and the
   --  kernel's writes to them overwrote the processes' memory. The first
   --  region can be small: on an install from memory, it is what is left
   --  of the room that GRUB made for the kernel's heap below the install
   --  image (#1773).

   procedure Take_Memory
     (Size   : Rose.Addresses.Physical_Bytes;
      Start  : out Rose.Addresses.Physical_Address;
      Amount : out Rose.Addresses.Physical_Bytes)
   is
      use type Rose.Words.Word;
      Page_Count : constant Physical_Page_Address :=
                     Physical_Page_Address (Size / Rose.Limits.Page_Size);

      function Block
        (Region : Physical_Region;
         Page   : Physical_Page_Address)
         return Physical_Page_Address
      is (Region.Map_Base + (Page - Region.Base) / Allocated_Block'Size);

      function Bit
        (Region : Physical_Region;
         Page   : Physical_Page_Address)
         return Allocated_Block
      is (2 ** Natural ((Page - Region.Base) mod Allocated_Block'Size));

      Best_Region : Region_Index := Region_Index'First;
      Best_Start  : Physical_Page_Address := 0;
      Best_Count  : Physical_Page_Address := 0;
      --  The longest run seen so far, which is taken if there is none of
      --  Page_Count pages.
   begin
      Start := 0;
      Amount := 0;

      if Number_Of_Regions = 0 or else Page_Count = 0 then
         return;
      end if;

      for Index in 1 .. Number_Of_Regions loop
         declare
            Region : Physical_Region renames Region_Table (Index);
            Page   : Physical_Page_Address := Region.Bound;
            Run    : Physical_Page_Address := 0;
            --  The free pages from Page up, below the last allocated page
            --  that was seen.
         begin
            while Page > Region.Base loop
               Page := Page - 1;
               if (Allocation_Map (Block (Region, Page))
                   and Bit (Region, Page)) = 0
               then
                  Run := Run + 1;
                  if Run > Best_Count then
                     Best_Region := Index;
                     Best_Start := Page;
                     Best_Count := Run;
                  end if;
                  exit when Run = Page_Count;
               else
                  Run := 0;
               end if;
            end loop;
         end;
         exit when Best_Count = Page_Count;
      end loop;

      if Best_Count = 0 then
         return;
      end if;

      declare
         Region : Physical_Region renames Region_Table (Best_Region);
      begin
         for Taken in Best_Start .. Best_Start + Best_Count - 1 loop
            Allocation_Map (Block (Region, Taken)) :=
              Allocation_Map (Block (Region, Taken)) or Bit (Region, Taken);
         end loop;
      end;
      Current_Allocated_Pages :=
        Current_Allocated_Pages + Rose.Words.Word (Best_Count);

      Start := Physical_Page_To_Address (Best_Start);
      Amount :=
        Rose.Addresses.Physical_Bytes (Best_Count) * Rose.Limits.Page_Size;
   end Take_Memory;

end Mem.Physical_Map;
