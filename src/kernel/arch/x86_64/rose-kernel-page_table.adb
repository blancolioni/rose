with System;                            use System;
with System.Machine_Code;

with Rose.Addresses;
with Rose.Words;

with Rose.Arch.Layout;
with Rose.Boot.Console;
with Rose.Kernel.Checkpoint_Copies;
with Rose.Kernel.Heap;
with Rose.Kernel.Panic;

package body Rose.Kernel.Page_Table is

   --  Four levels of table, each a page of 512 entries: the top table
   --  (PML4), which is what a process entry calls its page directory,
   --  then a page directory pointer table, a page directory and a page
   --  table.
   --
   --  The kernel reaches every table through the map of all physical
   --  memory that boot.s makes at Rose.Arch.Layout.Physical_Map_Base, so
   --  it needs no windows to copy a frame or to change a table.

   Log_Page_Table : constant Boolean := False;

   Entries_Per_Table : constant := Physical_Page_Bytes / 8;

   type High_Frame_Bits is mod 2 ** 20;
   type High_Available_Bits is mod 2 ** 11;

   type Page_Entry is
      record
         Execute_Disable      : Boolean               := False;
         High_Available       : High_Available_Bits   := 0;
         High_Frame           : High_Frame_Bits       := 0;
         PFA                  : Physical_Page_Address := 0;
         Write_Tracked        : Boolean               := False;
         Managed              : Boolean               := False;
         Checkpoint_Read_Only : Boolean               := False;
         Global               : Boolean               := False;
         Zero                 : Boolean               := False;
         Dirty                : Boolean               := False;
         Accessed             : Boolean               := False;
         Cache_Disable        : Boolean               := False;
         Transparent_Write    : Boolean               := False;
         User                 : Boolean               := False;
         Writable             : Boolean               := False;
         Present              : Boolean               := False;
      end record;

   --  The low 32 bits are as on i686, Rose's flags among them. Physical
   --  memory is below 4 GB (ADR 0069, decision 2), so the rest of the
   --  frame number, High_Frame, is always 0.

   for Page_Entry use
      record
         Present              at 0 range 0 .. 0;
         Writable             at 0 range 1 .. 1;
         User                 at 0 range 2 .. 2;
         Transparent_Write    at 0 range 3 .. 3;
         Cache_Disable        at 0 range 4 .. 4;
         Accessed             at 0 range 5 .. 5;
         Dirty                at 0 range 6 .. 6;
         Zero                 at 0 range 7 .. 7;
         Global               at 0 range 8 .. 8;
         Checkpoint_Read_Only at 0 range 9 .. 9;
         Managed              at 0 range 10 .. 10;
         Write_Tracked        at 0 range 11 .. 11;
         PFA                  at 0 range 12 .. 31;
         High_Frame           at 0 range 32 .. 51;
         High_Available       at 0 range 52 .. 62;
         Execute_Disable      at 0 range 63 .. 63;
      end record;

   for Page_Entry'Size use 64;

   type Page_Entry_Index is range 0 .. Entries_Per_Table - 1;

   type Page_Table_Array is
     array (Page_Entry_Index) of Page_Entry
     with Pack, Size => Entries_Per_Table * 64;

   Empty_Table : constant Page_Table_Array := (others => <>);
   --  Clearing a table overlaid on a frame with an aggregate builds the
   --  4K aggregate on the stack first, and a few of those overflow the
   --  16K kernel stack (#1769): copy this constant instead.

   type Table_Level is range 1 .. 4;
   --  4 is the top table, and 1 a page table.

   Level_Shift : constant array (Table_Level) of Natural :=
                   (1 => 12, 2 => 21, 3 => 30, 4 => 39);

   First_Kernel_Top_Index : constant := Entries_Per_Table / 2;
   --  The top half of the top table maps the higher half, which is the
   --  kernel's: every process shares the kernel's entries there.

   subtype User_Top_Index is
     Page_Entry_Index range 0 .. First_Kernel_Top_Index - 1;

   subtype Kernel_Top_Index is
     Page_Entry_Index range First_Kernel_Top_Index .. Page_Entry_Index'Last;

   User_Directories : constant := 4;
   --  A process's pages are in the low 4 GB (ADR 0069, decision 2): the
   --  first four entries of the table under top entry 0. A process has
   --  all four page directories from the start, so Map_Page takes at most
   --  a page table from the heap (Needs_Page_Table).

   pragma Compile_Time_Error
     (Directory_Pages /= 2 + User_Directories,
      "Directory_Pages is the top table, one PDPT and the directories");

   Page_Directory : Page_Table_Array;
   pragma Import (C, Page_Directory, "boot_page_directory");
   --  The kernel's top table, which boot.s makes with entries for the
   --  physical memory map, the heap and the image (#185).

   Change_Total : Change_Count := 0;

   procedure Count_Change;
   --  Count a change for Changes.

   function Frame_Address
     (Frame : Rose.Addresses.Physical_Page_Address)
      return System.Address;
   --  Where the kernel reaches Frame, in the physical memory map.

   function Index_Of
     (Address  : Rose.Addresses.Virtual_Address;
      At_Level : Table_Level)
      return Page_Entry_Index;
   --  The entry for Address in a table at At_Level.

   function Table_Entry
     (Frame : Rose.Addresses.Physical_Page_Address;
      User  : Boolean)
      return Page_Entry;
   --  An entry that points to the table at Frame.

   function Find_Entry
     (Top     : System.Address;
      Address : Rose.Addresses.Virtual_Address;
      Create  : Boolean)
      return System.Address;
   --  The address of the page table entry for Address, under the top
   --  table at Top. If a table on the way is missing, then if Create a
   --  page of the heap becomes that table, and otherwise the result is
   --  Null_Address.

   procedure Scan_User_Pages
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Process        : not null access
        procedure (Address : Rose.Addresses.Virtual_Address;
                   Item    : in out Page_Entry));
   --  Call Process for every present page in the user half of the
   --  address space whose top table is at Directory_Page.

   procedure Show_Page_Entry (Page : Page_Entry);

   function User_Page_Entry
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Page_Entry;
   --  The page table entry of Virtual_Page, or an entry that is not
   --  present if it has no page table.

   procedure Invalidate_Page
     (Address : Rose.Addresses.Virtual_Address);
   --  Drop the TLB entry for Address in the current address space

   procedure Set_Page_Entry
     (Entry_Address  : System.Address;
      Address        : Rose.Addresses.Virtual_Address;
      Physical_Page  : Rose.Addresses.Physical_Page_Address;
      Writable       : Boolean;
      User           : Boolean;
      Managed        : Boolean;
      Write_Tracked  : Boolean;
      Cache_Disable  : Boolean := False);
   --  Fill in the page table entry at Entry_Address, which maps Address.

   -----------------------------
   -- Activate_Page_Directory --
   -----------------------------

   procedure Activate_Page_Directory
     (Directory_Page : Rose.Addresses.Physical_Page_Address)
   is
      use System.Machine_Code;
   begin
      Asm ("mov %0, %%cr3",
           Inputs   =>
             Rose.Words.Word'Asm_Input
               ("r",
                Rose.Words.Word
                  (Rose.Addresses.Physical_Page_To_Address
                     (Directory_Page))),
           Clobber  => "memory",
           Volatile => True);
   end Activate_Page_Directory;

   -------------
   -- Changes --
   -------------

   function Changes return Change_Count is
   begin
      return Change_Total;
   end Changes;

   ---------------------
   -- Checkpoint_Kind --
   ---------------------

   function Checkpoint_Kind
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Checkpoint_Page_Kind
   is
      Item : constant Page_Entry :=
               User_Page_Entry (Directory_Page, Virtual_Page);
   begin
      if not Item.Present
        or else not Item.User
        or else not Item.Managed
        or else Item.Writable
      then
         return Other_Page;
      elsif Item.Checkpoint_Read_Only then
         return Checkpoint_Read_Only_Page;
      elsif Item.Write_Tracked then
         return Write_Tracked_Page;
      else
         return Other_Page;
      end if;
   end Checkpoint_Kind;

   ----------------
   -- Copy_Frame --
   ----------------

   procedure Copy_Frame
     (From : Rose.Addresses.Physical_Page_Address;
      To   : Rose.Addresses.Physical_Page_Address)
   is
   begin
      Copy_Frame (From, Frame_Address (To));
   end Copy_Frame;

   ----------------
   -- Copy_Frame --
   ----------------

   procedure Copy_Frame
     (From : Rose.Addresses.Physical_Page_Address;
      To   : System.Address)
   is
      type Page_Words is array (1 .. Physical_Page_Bytes / 8)
        of Rose.Words.Word_64;
      Source : Page_Words
        with Import, Address => Frame_Address (From);
      Target : Page_Words
        with Import, Address => To;
   begin
      Target := Source;
   end Copy_Frame;

   ------------------
   -- Count_Change --
   ------------------

   procedure Count_Change is
   begin
      Change_Total := Change_Total + 1;
   end Count_Change;

   -------------------------
   -- Disable_Page_Writes --
   -------------------------

   procedure Disable_Page_Writes
     (Directory_Page : Rose.Addresses.Physical_Page_Address)
   is
      procedure Disable
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry);

      -------------
      -- Disable --
      -------------

      procedure Disable
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry)
      is
         pragma Unreferenced (Address);
      begin
         if Item.Managed and then Item.Writable then
            Item.Writable := False;
            Item.Checkpoint_Read_Only := True;
            Rose.Kernel.Checkpoint_Copies.Note_Changed (Item.PFA);
            if Log_Checkpoint_Pages then
               Show_Page_Entry (Item);
            end if;
         end if;
      end Disable;

   begin
      Scan_User_Pages (Directory_Page, Disable'Access);
   end Disable_Page_Writes;

   ---------------------
   -- End_Page_Writes --
   ---------------------

   procedure End_Page_Writes
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Saved          : Boolean)
   is
      procedure End_Writes
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry);

      ----------------
      -- End_Writes --
      ----------------

      procedure End_Writes
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry)
      is
         pragma Unreferenced (Address);
      begin
         if Item.Checkpoint_Read_Only then

            --  The page is still read-only, so its next write goes to
            --  the memory server, or to the kernel if it is Write_Tracked
            --  and a checkpoint is running.

            Item.Checkpoint_Read_Only := False;
            Item.Write_Tracked := Saved;
            if Log_Checkpoint_Pages then
               Show_Page_Entry (Item);
            end if;
         end if;
      end End_Writes;

   begin
      Scan_User_Pages (Directory_Page, End_Writes'Access);
   end End_Page_Writes;

   ----------------
   -- Find_Entry --
   ----------------

   function Find_Entry
     (Top     : System.Address;
      Address : Rose.Addresses.Virtual_Address;
      Create  : Boolean)
      return System.Address
   is
      Table_Address : System.Address := Top;
      User          : constant Boolean :=
                        Index_Of (Address, 4) in User_Top_Index;
   begin
      for Level in reverse Table_Level range 2 .. 4 loop
         declare
            Table : Page_Table_Array
              with Import, Address => Table_Address;
            Item  : Page_Entry renames Table (Index_Of (Address, Level));
         begin
            if not Item.Present then
               if not Create then
                  return System.Null_Address;
               end if;

               declare
                  Frame     : constant Physical_Page_Address :=
                                Rose.Kernel.Heap.Allocate_Page;
                  New_Table : Page_Table_Array
                    with Import, Address => Frame_Address (Frame);
               begin
                  if Log_Page_Table then
                     Rose.Boot.Console.Put ("initialising table page");
                     Rose.Boot.Console.New_Line;
                  end if;

                  New_Table := Empty_Table;
                  Item := Table_Entry (Frame, User);
               end;
            end if;

            Table_Address := Frame_Address (Item.PFA);
         end;
      end loop;

      declare
         Table : Page_Table_Array
           with Import, Address => Table_Address;
      begin
         return Table (Index_Of (Address, 1))'Address;
      end;
   end Find_Entry;

   -------------------
   -- Frame_Address --
   -------------------

   function Frame_Address
     (Frame : Rose.Addresses.Physical_Page_Address)
      return System.Address
   is (System'To_Address
         (Rose.Arch.Layout.Physical_Map_Base
          + Virtual_Address (Frame) * Physical_Page_Bytes));

   ------------------------------
   -- Free_Process_Page_Tables --
   ------------------------------

   procedure Free_Process_Page_Tables
     (Directory_Page : Rose.Addresses.Physical_Page_Address)
   is
      Directory : Page_Table_Array
        with Import, Address => Frame_Address (Directory_Page);
   begin
      Count_Change;

      --  Leave this directory, so that the next return to user mode
      --  reloads cr3, even if the page is reused for that process.

      System.Machine_Code.Asm
        ("mov %0, %%cr3",
         Inputs   => Rose.Words.Word'Asm_Input
                       ("r", Rose.Words.Word (Kernel_Page_Directory)),
         Clobber  => "memory",
         Volatile => True);

      --  The top half is the kernel's, shared with every process. The
      --  tables under the bottom half are the process's own.

      for Top_Entry of Directory (User_Top_Index) loop
         if Top_Entry.Present then
            declare
               Pointer_Table : Page_Table_Array
                 with Import, Address => Frame_Address (Top_Entry.PFA);
            begin
               for Pointer_Entry of Pointer_Table loop
                  if Pointer_Entry.Present then
                     declare
                        Directory_Table : Page_Table_Array
                          with Import,
                          Address => Frame_Address (Pointer_Entry.PFA);
                     begin
                        for Directory_Entry of Directory_Table loop
                           if Directory_Entry.Present then
                              Rose.Kernel.Heap.Free_Page
                                (Directory_Entry.PFA);
                           end if;
                        end loop;
                     end;
                     Rose.Kernel.Heap.Free_Page (Pointer_Entry.PFA);
                  end if;
               end loop;
            end;
            Rose.Kernel.Heap.Free_Page (Top_Entry.PFA);
            Top_Entry := (others => <>);
         end if;
      end loop;
   end Free_Process_Page_Tables;

   --------------
   -- Index_Of --
   --------------

   function Index_Of
     (Address  : Rose.Addresses.Virtual_Address;
      At_Level : Table_Level)
      return Page_Entry_Index
   is (Page_Entry_Index
         ((Address / 2 ** Level_Shift (At_Level)) mod Entries_Per_Table));

   ---------------------
   -- Init_Page_Table --
   ---------------------

   procedure Init_Page_Table is
   begin
      --  Drop the boot identity map, which is all that boot.s put in the
      --  bottom half. Nothing below 4 GB is the kernel's after this.

      Page_Directory (User_Top_Index) := Empty_Table (User_Top_Index);
      Activate_Page_Directory
        (Physical_Address_To_Page (Kernel_Page_Directory));
   end Init_Page_Table;

   ------------------------------
   -- Init_User_Page_Directory --
   ------------------------------

   procedure Init_User_Page_Directory
     (Directory_Page : Rose.Addresses.Physical_Page_Address)
   is
      Directory     : Page_Table_Array
        with Import, Address => Frame_Address (Directory_Page);
      Pointer_Frame : constant Physical_Page_Address :=
                        Rose.Kernel.Heap.Allocate_Page;
      Pointer_Table : Page_Table_Array
        with Import, Address => Frame_Address (Pointer_Frame);
   begin
      Count_Change;
      Directory := Empty_Table;
      Directory (Kernel_Top_Index) := Page_Directory (Kernel_Top_Index);

      Pointer_Table := Empty_Table;
      for Index in 0 .. User_Directories - 1 loop
         declare
            Frame           : constant Physical_Page_Address :=
                                Rose.Kernel.Heap.Allocate_Page;
            Directory_Table : Page_Table_Array
              with Import, Address => Frame_Address (Frame);
         begin
            Directory_Table := Empty_Table;
            Pointer_Table (Page_Entry_Index (Index)) :=
              Table_Entry (Frame, User => True);
         end;
      end loop;

      Directory (0) := Table_Entry (Pointer_Frame, User => True);
   end Init_User_Page_Directory;

   ---------------------
   -- Invalidate_Page --
   ---------------------

   procedure Invalidate_Page
     (Address : Rose.Addresses.Virtual_Address)
   is
      use System.Machine_Code;
   begin
      --  The TLB is otherwise flushed only when cr3 is reloaded, so a
      --  process that stays current would go on using the old mapping
      --  (#461).

      Asm ("invlpg (%0)",
           Inputs   => Rose.Words.Word'Asm_Input
                         ("r", Rose.Words.Word (Address)),
           Clobber  => "memory",
           Volatile => True);
   end Invalidate_Page;

   ------------------
   -- Is_User_Page --
   ------------------

   function Is_User_Page
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      Item : constant Page_Entry :=
               User_Page_Entry (Directory_Page, Virtual_Page);
   begin
      return Item.Present and then Item.User;
   end Is_User_Page;

   ---------------------------
   -- Is_Writable_User_Page --
   ---------------------------

   function Is_Writable_User_Page
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
      Item : constant Page_Entry :=
               User_Page_Entry (Directory_Page, Virtual_Page);
   begin
      return Item.Present and then Item.User and then Item.Writable;
   end Is_Writable_User_Page;

   ---------------------------
   -- Kernel_Page_Directory --
   ---------------------------

   function Kernel_Page_Directory
     return Rose.Addresses.Physical_Address
   is (Image_Physical_Address (Page_Directory'Address));

   ------------------
   -- Make_Written --
   ------------------

   procedure Make_Written
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
   is
      Address : constant Virtual_Address :=
                  Virtual_Page_To_Address (Virtual_Page);
      Addr    : constant System.Address :=
                  Find_Entry
                    (Frame_Address (Directory_Page), Address,
                     Create => False);
   begin
      if Addr = System.Null_Address then
         return;
      end if;

      declare
         Item : Page_Entry with Import, Address => Addr;
      begin
         Item.Writable := True;
         Item.Checkpoint_Read_Only := False;
         Item.Write_Tracked := False;
      end;

      --  Only the current address space can hold the old entry: any other
      --  is flushed when cr3 is loaded with it.

      Invalidate_Page (Address);
   end Make_Written;

   ---------------------
   -- Map_Kernel_Page --
   ---------------------

   procedure Map_Kernel_Page
     (Address        : Rose.Addresses.Virtual_Address;
      Physical_Page  : Rose.Addresses.Physical_Page_Address;
      Readable       : Boolean;
      Writable       : Boolean;
      Executable     : Boolean;
      User           : Boolean)
   is
      pragma Unreferenced (Readable, Executable);
   begin
      --  A process has a copy of the kernel's top entries, made when it
      --  was, so a new one would be missing from every process there is.
      --  boot.s makes all that the kernel uses.

      if not Page_Directory (Index_Of (Address, 4)).Present then
         Rose.Kernel.Panic.Panic
           ("Map_Kernel_Page: no top table entry for this address");
      end if;

      Set_Page_Entry
        (Find_Entry (Page_Directory'Address, Address, Create => True),
         Address, Physical_Page, Writable, User,
         Managed => False, Write_Tracked => False);
   end Map_Kernel_Page;

   --------------
   -- Map_Page --
   --------------

   procedure Map_Page
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address;
      Physical_Page  : Rose.Addresses.Physical_Page_Address;
      Readable       : Boolean;
      Writable       : Boolean;
      Executable     : Boolean;
      User           : Boolean;
      Managed        : Boolean := False;
      Write_Tracked  : Boolean := False;
      Cache_Disable  : Boolean := False)
   is
      pragma Unreferenced (Readable, Executable);
      --  No page is execute-disabled until boot.s sets EFER.NXE: until
      --  then, bit 63 of an entry is reserved, and setting it faults.

      Address : constant Virtual_Address :=
                  Virtual_Page_To_Address (Virtual_Page);
   begin
      Set_Page_Entry
        (Find_Entry (Frame_Address (Directory_Page), Address,
                     Create => True),
         Address, Physical_Page, Writable, User, Managed, Write_Tracked,
         Cache_Disable);
   end Map_Page;

   --------------------------
   -- Mapped_Physical_Page --
   --------------------------

   function Mapped_Physical_Page
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Rose.Addresses.Physical_Page_Address
   is
      Item : constant Page_Entry :=
               User_Page_Entry (Directory_Page, Virtual_Page);
   begin
      return (if Item.Present then Item.PFA else 0);
   end Mapped_Physical_Page;

   ----------------------
   -- Needs_Page_Table --
   ----------------------

   function Needs_Page_Table
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Boolean
   is
   begin
      --  A process has every table above its page tables from the start
      --  (Init_User_Page_Directory), so a missing table is a page table.

      return Find_Entry
        (Frame_Address (Directory_Page),
         Virtual_Page_To_Address (Virtual_Page),
         Create => False) = System.Null_Address;
   end Needs_Page_Table;

   -------------------------
   -- Report_Mapped_Pages --
   -------------------------

   procedure Report_Mapped_Pages
     (Directory_Page : Rose.Addresses.Physical_Address)
   is
      procedure Report
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry);

      ------------
      -- Report --
      ------------

      procedure Report
        (Address : Rose.Addresses.Virtual_Address;
         Item    : in out Page_Entry)
      is
      begin
         Rose.Boot.Console.Put ("   ");
         Rose.Boot.Console.Put (Address);
         Rose.Boot.Console.Put ("  ");
         Show_Page_Entry (Item);
      end Report;

   begin
      Rose.Boot.Console.Put ("directory page: ");
      Rose.Boot.Console.Put (Directory_Page);
      Rose.Boot.Console.New_Line;
      Scan_User_Pages
        (Physical_Address_To_Page (Directory_Page), Report'Access);
   end Report_Mapped_Pages;

   ---------------------
   -- Scan_User_Pages --
   ---------------------

   procedure Scan_User_Pages
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Process        : not null access
        procedure (Address : Rose.Addresses.Virtual_Address;
                   Item    : in out Page_Entry))
   is
      Directory : Page_Table_Array
        with Import, Address => Frame_Address (Directory_Page);
   begin
      for Top_Index in User_Top_Index loop
         if Directory (Top_Index).Present then
            declare
               Pointer_Table : Page_Table_Array
                 with Import,
                 Address => Frame_Address (Directory (Top_Index).PFA);
            begin
               for Pointer_Index in Page_Entry_Index loop
                  if Pointer_Table (Pointer_Index).Present then
                     declare
                        Directory_Table : Page_Table_Array
                          with Import,
                          Address =>
                            Frame_Address
                              (Pointer_Table (Pointer_Index).PFA);
                     begin
                        for Directory_Index in Page_Entry_Index loop
                           if Directory_Table (Directory_Index).Present then
                              declare
                                 Base : constant Virtual_Address :=
                                          Virtual_Address (Top_Index)
                                          * 2 ** Level_Shift (4)
                                          + Virtual_Address (Pointer_Index)
                                          * 2 ** Level_Shift (3)
                                          + Virtual_Address (Directory_Index)
                                          * 2 ** Level_Shift (2);
                                 Page_Table : Page_Table_Array
                                   with Import,
                                   Address =>
                                     Frame_Address
                                       (Directory_Table
                                          (Directory_Index).PFA);
                              begin
                                 for Index in Page_Entry_Index loop
                                    if Page_Table (Index).Present then
                                       Process
                                         (Base
                                          + Virtual_Address (Index)
                                          * Physical_Page_Bytes,
                                          Page_Table (Index));
                                    end if;
                                 end loop;
                              end;
                           end if;
                        end loop;
                     end;
                  end if;
               end loop;
            end;
         end if;
      end loop;
   end Scan_User_Pages;

   --------------------
   -- Set_Page_Entry --
   --------------------

   procedure Set_Page_Entry
     (Entry_Address  : System.Address;
      Address        : Rose.Addresses.Virtual_Address;
      Physical_Page  : Rose.Addresses.Physical_Page_Address;
      Writable       : Boolean;
      User           : Boolean;
      Managed        : Boolean;
      Write_Tracked  : Boolean;
      Cache_Disable  : Boolean := False)
   is
      Item : Page_Entry with Import, Address => Entry_Address;
   begin
      Count_Change;

      Item := (PFA           => Physical_Page,
               Present       => True,
               Writable      => Writable,
               User          => User,
               Managed       => Managed,
               Write_Tracked => Write_Tracked and then not Writable,
               Cache_Disable     => Cache_Disable,
               Transparent_Write => Cache_Disable,
               others        => <>);

      if Log_Page_Table then
         Rose.Boot.Console.Put ("Map_Page: ");
         Rose.Boot.Console.Put (Address);
         Rose.Boot.Console.Put (" --> ");
         Show_Page_Entry (Item);
      end if;

      Invalidate_Page (Address);
   end Set_Page_Entry;

   ---------------------
   -- Show_Page_Entry --
   ---------------------

   procedure Show_Page_Entry (Page : Page_Entry) is
      W : Rose.Words.Word_64
        with Import, Address => Page'Address;

      procedure Put_Flag (Value : Boolean;
                          Name  : String);

      --------------
      -- Put_Flag --
      --------------

      procedure Put_Flag (Value : Boolean;
                          Name  : String)
      is
      begin
         Rose.Boot.Console.Put (if Value then Name else "-");
      end Put_Flag;

   begin
      Rose.Boot.Console.Put (W);
      Rose.Boot.Console.Put (": ");
      Rose.Boot.Console.Put (Physical_Page_To_Address (Page.PFA));
      Rose.Boot.Console.Put (" ");
      Put_Flag (Page.Write_Tracked, "z");
      Put_Flag (Page.Managed, "y");
      Put_Flag (Page.Checkpoint_Read_Only, "r");
      Put_Flag (Page.Global, "g");
      Put_Flag (Page.Zero, "0");
      Put_Flag (Page.Dirty, "d");
      Put_Flag (Page.Accessed, "a");
      Put_Flag (Page.Cache_Disable, "c");
      Put_Flag (Page.Transparent_Write, "t");
      Put_Flag (Page.User, "u");
      Put_Flag (Page.Writable, "w");
      Put_Flag (Page.Present, "p");
      Rose.Boot.Console.New_Line;
   end Show_Page_Entry;

   -----------------
   -- Table_Entry --
   -----------------

   function Table_Entry
     (Frame : Rose.Addresses.Physical_Page_Address;
      User  : Boolean)
      return Page_Entry
   is ((PFA      => Frame,
        Present  => True,
        Writable => True,
        User     => User,
        others   => <>));

   ----------------
   -- Unmap_Page --
   ----------------

   procedure Unmap_Page
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
   is
      Address : constant Virtual_Address :=
                  Virtual_Page_To_Address (Virtual_Page);
      Addr    : constant System.Address :=
                  Find_Entry
                    (Frame_Address (Directory_Page), Address,
                     Create => False);
   begin
      Count_Change;

      if Addr /= System.Null_Address then
         declare
            Item : Page_Entry with Import, Address => Addr;
         begin
            Item := (others => <>);
         end;
         Invalidate_Page (Address);
      end if;
   end Unmap_Page;

   ---------------------
   -- User_Page_Entry --
   ---------------------

   function User_Page_Entry
     (Directory_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address)
      return Page_Entry
   is
      Addr : constant System.Address :=
               Find_Entry
                 (Frame_Address (Directory_Page),
                  Virtual_Page_To_Address (Virtual_Page),
                  Create => False);
   begin
      if Addr = System.Null_Address then
         return (others => <>);
      end if;

      declare
         Item : constant Page_Entry with Import, Address => Addr;
      begin
         return Item;
      end;
   end User_Page_Entry;

end Rose.Kernel.Page_Table;
