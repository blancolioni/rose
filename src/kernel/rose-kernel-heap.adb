with System.Storage_Elements;

with Rose.Boot.Console;

with Rose.Words;
with Rose.Kernel.Page_Table;
with Rose.Kernel.Panic;
with Rose.Kernel.Physical_Memory;

with Rose.Kernel.Processes.Debug;

package body Rose.Kernel.Heap is

   Log_Heap : constant Boolean := False;

   Boot_Mapped_Bound : Physical_Address;
   pragma Import (C, Boot_Mapped_Bound, "boot_mapped_bound");
   --  boot.s maps physical memory below this at Kernel_Virtual_Base

   Heap_Start : Virtual_Address;
   Heap_Bound : Virtual_Address;
   Heap_End   : Virtual_Address;

   type Heap_Page is mod 2 ** 20;
   --  A page of the heap's address range, counted from
   --  Kernel_Virtual_Base. The range is at most 4 GB on every
   --  architecture, so the count fits in 20 bits.

   function To_Heap_Page (Address : Virtual_Address) return Heap_Page
   is (Heap_Page ((Address - Kernel_Virtual_Base) / Virtual_Page_Bytes));

   function Heap_Page_Address (Page : Heap_Page) return Virtual_Address
   is (Kernel_Virtual_Base + Virtual_Address (Page) * Virtual_Page_Bytes);

   type Heap_Region_Page_Count is mod 2 ** 14;

   type Heap_Region_Record is
      record
         Physical_Base  : Physical_Page_Address  := 0;
         Heap_Base      : Heap_Page              := 0;
         Page_Count     : Heap_Region_Page_Count := 0;
      end record
   with Pack, Size => 64;

   Heap_Region_Pages : constant := 4;
   --  Mem adds a few pages at a time when it has little free, and each
   --  addition is a region, so the table fills long before memory runs
   --  out (#1468).

   Max_Heap_Regions : constant := Heap_Region_Pages * 4096 * 8 / 64;
   type Heap_Region_Index is mod Max_Heap_Regions;

   type Heap_Region_Array is array (Heap_Region_Index) of Heap_Region_Record
     with Pack, Size => Heap_Region_Pages * 4096 * 8;

   Heap_Regions        : Heap_Region_Array;

   Free_Pages : Physical_Page_Address := 0;
   --  The first of the pages given back by Free_Page, or zero. Each free
   --  page holds the next in its first word.
   Free_Page_Count : Natural := 0;
   --  How many pages Free_Pages holds, which Available_Heap counts: a
   --  process's pages go back there when it ends (#1286).
   Next_Region         : Heap_Region_Index := 0;
   Initial_Physical_Bound : Physical_Page_Address;
   Initial_Heap_Bound     : Heap_Page;

   function Frame_Of (Page : Heap_Page) return Physical_Page_Address;
   --  The frame mapped at Page.

   function Heap_Page_Of (Frame : Physical_Page_Address) return Heap_Page;
   --  Where Frame is in the heap.

   ------------------
   -- Address_Page --
   ------------------

   function Address_Page
     (Address : System.Address)
      return Rose.Addresses.Physical_Page_Address
   is (Physical_Address_To_Page
         (Get_Physical_Address (To_Virtual_Address (Address))));

   --------------
   -- Allocate --
   --------------

   function Allocate
     (Count : Virtual_Bytes;
      Align : Virtual_Bytes := 4)
     return Virtual_Address
   is
      Original_Start : constant Virtual_Address := Heap_End;
      Result         : constant Virtual_Address :=
                         Align_Up_To_Unit (Heap_End, Align);
   begin

      Heap_End := Align_Up_To_Unit (Heap_End + Count, Align);

      if Log_Heap then
         Rose.Boot.Console.Put ("Heap: allocating ");
         Rose.Boot.Console.Put (Physical_Address (Count));
         Rose.Boot.Console.Put (" bytes at ");
         Rose.Boot.Console.Put (Get_Physical_Address (Result));
         Rose.Boot.Console.Put (" ");
         Rose.Boot.Console.Put (Rose.Words.Word (Result));
         Rose.Boot.Console.New_Line;
      end if;

      if Heap_End > Heap_Bound then
         Rose.Boot.Console.Enable_Display;
         Rose.Boot.Console.Put ("kernel heap: ");
         Rose.Boot.Console.Put (Natural (Count));
         Rose.Boot.Console.Put (" bytes requested, ");
         Rose.Boot.Console.Put (Natural (Heap_Bound - Original_Start));
         Rose.Boot.Console.Put (" left");
         Rose.Boot.Console.New_Line;
         Kernel.Panic.Panic ("Kernel heap exhausted ", Heap_Bound);
      end if;

      declare
         use System.Storage_Elements;
         Addr  : constant System.Address := System'To_Address (Original_Start);
         Block : Storage_Array
           (1 .. Storage_Offset (Heap_End - 1 - Original_Start));
         for Block'Address use Addr;
         pragma Import (Ada, Block);
      begin
         Block := (others => 0);
      end;
      return Result;
   end Allocate;

   -------------------
   -- Allocate_Page --
   -------------------

   function Allocate_Page return Physical_Page_Address is
   begin
      if Free_Pages /= 0 then
         declare
            use System.Storage_Elements;
            Page : constant Physical_Page_Address := Free_Pages;
            Next : Physical_Page_Address;
            for Next'Address use Page_Address (Page);
            pragma Import (Ada, Next);
            Block : Storage_Array (1 .. Storage_Offset (Virtual_Page_Bytes));
            for Block'Address use Page_Address (Page);
            pragma Import (Ada, Block);
         begin
            Free_Pages := Next;
            Free_Page_Count := Free_Page_Count - 1;
            Block := (others => 0);
            return Page;
         end;
      end if;

      Heap_End := Align_Up_To_Unit (Heap_End, Virtual_Page_Bytes);
      return Address_Page
        (To_System_Address (Allocate (Virtual_Page_Bytes)));
   end Allocate_Page;

   --------------------
   -- Available_Heap --
   --------------------

   function Available_Heap return Physical_Bytes is
   begin
      return Physical_Bytes (Heap_Bound - Heap_End)
        + Physical_Bytes (Free_Page_Count) * Physical_Page_Bytes;
   end Available_Heap;

   ---------------------
   -- Contiguous_Heap --
   ---------------------

   function Contiguous_Heap return Virtual_Bytes is
   begin
      return Virtual_Bytes (Heap_Bound - Heap_End);
   end Contiguous_Heap;

   --------------
   -- Frame_Of --
   --------------

   function Frame_Of (Page : Heap_Page) return Physical_Page_Address is
      Frame : Physical_Page_Address := 16#DEAD_0#;
   begin
      if Next_Region = 0
        or else Page < Initial_Heap_Bound
      then
         Frame := Physical_Page_Address (Page);
      else
         for Index in 0 .. Next_Region - 1 loop
            declare
               R     : Heap_Region_Record renames Heap_Regions (Index);
               Base  : constant Heap_Page := R.Heap_Base;
               Bound : constant Heap_Page :=
                         Base + Heap_Page (R.Page_Count);
            begin
               if Page in Base .. Bound - 1 then
                  Frame :=
                    Physical_Page_Address (Page - Base) + R.Physical_Base;
                  exit;
               end if;
            end;
         end loop;
      end if;

      return Frame;
   end Frame_Of;

   ----------
   -- Free --
   ----------

   procedure Free (Addr : Virtual_Address) is
      pragma Unreferenced (Addr);   --  ummmaaaaaaaa
   begin
      null;    --  UMMMMMAAAAAAAAAAAAA
   end Free;

   ---------------
   -- Free_Page --
   ---------------

   procedure Free_Page (Page : Physical_Page_Address) is
      Next : Physical_Page_Address;
      for Next'Address use Page_Address (Page);
      pragma Import (Ada, Next);
   begin
      Next := Free_Pages;
      Free_Pages := Page;
      Free_Page_Count := Free_Page_Count + 1;
   end Free_Page;

   --------------------------
   -- Get_Physical_Address --
   --------------------------

   function Get_Physical_Address
     (Virtual : Virtual_Address)
      return Physical_Address
   is
      Page : constant Heap_Page := To_Heap_Page (Virtual);
   begin
      return Physical_Page_To_Address (Frame_Of (Page))
        + Physical_Address (Virtual - Heap_Page_Address (Page));
   end Get_Physical_Address;

   ----------------
   -- Get_Status --
   ----------------

   procedure Get_Status
     (Allocated : out Physical_Bytes;
      Available : out Physical_Bytes)
   is
   begin
      Allocated := Physical_Bytes (Heap_End - Heap_Start);
      Available := Physical_Bytes (Heap_Bound - Heap_End);
   end Get_Status;

   -------------------------
   -- Get_Virtual_Address --
   -------------------------

   function Get_Virtual_Address
     (Physical : Physical_Address)
      return Virtual_Address
   is
      Frame : constant Physical_Page_Address :=
                Physical_Address_To_Page (Physical);
   begin
      return Heap_Page_Address (Heap_Page_Of (Frame))
        + Virtual_Address (Physical - Physical_Page_To_Address (Frame));
   end Get_Virtual_Address;

   ------------------
   -- Heap_Page_Of --
   ------------------

   function Heap_Page_Of (Frame : Physical_Page_Address) return Heap_Page is
      Page : Heap_Page := 16#DEAD_0#;
   begin
      if Next_Region = 0
        or else Frame < Initial_Physical_Bound
      then
         Page := Heap_Page (Frame);
      else
         for Index in 0 .. Next_Region - 1 loop
            declare
               R     : Heap_Region_Record renames Heap_Regions (Index);
               Base  : constant Physical_Page_Address := R.Physical_Base;
               Bound : constant Physical_Page_Address :=
                         Base + Physical_Page_Address (R.Page_Count);
            begin
               if Frame in Base .. Bound - 1 then
                  Page := Heap_Page (Frame - Base) + R.Heap_Base;
                  exit;
               end if;
            end;
         end loop;
      end if;

      return Page;
   end Heap_Page_Of;

   -------------------------
   -- Increase_Heap_Bound --
   -------------------------

   procedure Increase_Heap_Bound
     (Start  : Physical_Address;
      Amount : Physical_Bytes)
   is
      use Rose.Words;
      Base_Page     : constant Heap_Page := To_Heap_Page (Heap_Bound);
      Bound_Page    : constant Heap_Page :=
                        To_Heap_Page
                          (Align_Up_To_Page_Boundary
                             (Heap_Bound + Virtual_Bytes (Amount)));
      Physical_Page : Physical_Page_Address :=
                        Physical_Address_To_Page (Start);
      Region_Index  : constant Heap_Region_Index := Next_Region;
   begin

      if Amount = 0 then
         Rose.Boot.Console.Put_Line ("request to increase heap bound by 0");
         Rose.Kernel.Processes.Debug.Report_Process
           (Rose.Kernel.Processes.Current_Process_Id);
         return;
      end if;

      --  A page table added past the boot mapping would be in the master
      --  directory only, and processes created before it would fault when
      --  the kernel touched the heap (#264).

      if Heap_Page_Address (Bound_Page)
        > Virtual_Address (Boot_Mapped_Bound) + Kernel_Virtual_Base
      then
         Kernel.Panic.Panic
           ("kernel heap would pass the boot mapping: ",
            Heap_Page_Address (Bound_Page));
      end if;

      --  The index is modular, so a full table would start again at 0 and
      --  lose the first regions (#1051).

      if Next_Region = Heap_Region_Index'Last then
         Kernel.Panic.Panic ("kernel heap: too many regions");
      end if;

      Next_Region := Next_Region + 1;

      Heap_Regions (Region_Index) :=
        Heap_Region_Record'
          (Physical_Base => Physical_Page,
           Heap_Base     => Base_Page,
           Page_Count    => Heap_Region_Page_Count (Bound_Page - Base_Page));

      for Page in Base_Page .. Bound_Page - 1 loop
         Rose.Kernel.Page_Table.Map_Kernel_Page
           (Address       => Heap_Page_Address (Page),
            Physical_Page => Physical_Page,
            Readable      => True,
            Writable      => True,
            Executable    => False,
            User          => False);
         Physical_Page := Physical_Page + 1;
      end loop;
      Rose.Boot.Console.Put ("kernel: added ");
      Rose.Boot.Console.Put (Natural (Amount) / 1024);
      Rose.Boot.Console.Put ("K starting at ");
      Rose.Boot.Console.Put (Rose.Words.Word (Start));
      Rose.Boot.Console.Put (" physical ");
      Rose.Boot.Console.Put (Rose.Words.Word (Heap_Bound));
      Rose.Boot.Console.Put (" virtual");
      Rose.Boot.Console.New_Line;
      Rose.Boot.Console.Put ("kernel: region=");
      Rose.Boot.Console.Put (Natural (Region_Index));
      Rose.Boot.Console.Put (" virt base=");
      Rose.Boot.Console.Put
        (Rose.Words.Word (Heap_Page_Address (Base_Page)));
      Rose.Boot.Console.Put (" phys base=");
      Rose.Boot.Console.Put
        (Rose.Words.Word (Heap_Regions (Region_Index).Physical_Base) * 4096);
      Rose.Boot.Console.Put (" page count=");
      Rose.Boot.Console.Put
        (Rose.Words.Word (Heap_Regions (Region_Index).Page_Count));
      Rose.Boot.Console.Put (" virt bound=");
      Rose.Boot.Console.Put
        (Rose.Words.Word (Heap_Page_Address (Bound_Page)));
      Rose.Boot.Console.Put (" phys bound=");
      Rose.Boot.Console.Put
        (Rose.Words.Word (Heap_Regions (Region_Index).Physical_Base) * 4096
         + Rose.Words.Word (Heap_Regions (Region_Index).Page_Count) * 4096);
      Rose.Boot.Console.New_Line;

      Heap_Bound := Heap_Page_Address (Bound_Page);
   end Increase_Heap_Bound;

   ---------------------
   -- Initialise_Heap --
   ---------------------

   procedure Initialise_Heap (Required : Physical_Bytes) is
      Heap_Phys_Start : Physical_Address;
      Heap_Phys_Bound : Physical_Address;
   begin

      --  the heap is addressed through the boot mapping, so it has
      --  to lie below Boot_Mapped_Bound
      Heap_Phys_Start :=
        Physical_Memory.Allocate_Bytes
        (Constraint => Physical_Memory.Page_Aligned,
         Size       => Required,
         Usage      => Physical_Memory.Kernel_Mem,
         Limit      => Boot_Mapped_Bound);

      Heap_Start :=
        Virtual_Address (Heap_Phys_Start) + Kernel_Virtual_Base;
      Heap_Phys_Bound :=
        Align_Up_To_Page_Boundary (Heap_Phys_Start + Required);
      Heap_Bound :=
        Virtual_Address (Heap_Phys_Bound) + Kernel_Virtual_Base;

      if Heap_Phys_Bound > Boot_Mapped_Bound then
         Kernel.Panic.Panic
           ("kernel heap is above the boot mapping: ", Heap_Phys_Bound);
      end if;

      Initial_Physical_Bound := Physical_Address_To_Page (Heap_Phys_Bound);
      Initial_Heap_Bound     := To_Heap_Page (Heap_Bound);

      Rose.Boot.Console.Put ("   heap start: ");
      Rose.Boot.Console.Put (Heap_Phys_Start);
      Rose.Boot.Console.Put (" (");
      Rose.Boot.Console.Put (Heap_Start);
      Rose.Boot.Console.Put (")");
      Rose.Boot.Console.New_Line;

      Rose.Boot.Console.Put ("   heap bound: ");
      Rose.Boot.Console.Put (Heap_Phys_Bound);
      Rose.Boot.Console.Put (" (");
      Rose.Boot.Console.Put (Heap_Bound);
      Rose.Boot.Console.Put (")");
      Rose.Boot.Console.New_Line;

      Rose.Boot.Console.New_Line;

      Heap_End := Heap_Start;

   end Initialise_Heap;

   ------------------
   -- Page_Address --
   ------------------

   function Page_Address
     (Page : Rose.Addresses.Physical_Page_Address)
      return System.Address
   is (To_System_Address
         (Get_Virtual_Address (Physical_Page_To_Address (Page))));

   ------------------
   -- Regions_Full --
   ------------------

   function Regions_Full return Boolean is
   begin
      return Next_Region = Heap_Region_Index'Last;
   end Regions_Full;

end Rose.Kernel.Heap;
