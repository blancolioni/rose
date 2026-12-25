with Rose.Addresses;

package Mem.Page_Table is

   type Cursor is private;

   function Has_Element (Position : Cursor) return Boolean;

   function Is_Mapped (Position : Cursor) return Boolean;
   function Is_Readable (Position : Cursor) return Boolean;
   function Is_Writable (Position : Cursor) return Boolean;
   function Is_Executable (Position : Cursor) return Boolean;
   function Is_Dirty (Position : Cursor) return Boolean;
   function Is_Persistent (Position : Cursor) return Boolean;
   --  True if checkpoints save the page: a private page of a persistent
   --  segment of a process that isn't transient.

   function Process
     (Position : Cursor)
      return Process_Id;

   function Virtual_Address
     (Position : Cursor)
      return Rose.Addresses.Virtual_Page_Address;

   function Physical_Address
     (Position : Cursor)
      return Rose.Addresses.Physical_Page_Address;

   procedure Set_Physical_Address
     (Position : Cursor;
      Phys     : Rose.Addresses.Physical_Page_Address);

   procedure Initialize;
   --  Size the table from mem's physical pages, at twice as many and at
   --  least Rose.Limits.Min_Mapped_Pages, and map it into mem from pages
   --  of its own (#998). Mem calls it once it has its memory map, before
   --  it tracks any page. The table grows later (Ensure_Entries).

   procedure Set_Writable (Position : Cursor);
   --  Has_Element (Position) must be True.
   --  Is_Writable (Position) must be False.
   --  Makes the page writable, and dirty. A persistent page that wasn't
   --  dirty is added to the dirty page list. The caller keeps the list
   --  within Dirty_Limit where it can wait (Would_Pass_Dirty_Limit);
   --  past it, the page is still added, and the kernel's log says so.

   function Would_Pass_Dirty_Limit (Position : Cursor) return Boolean;
   --  True if Set_Writable (Position) would add the page to a dirty page
   --  list that already has Dirty_Limit pages (#998).

   function Dirty_Limit return Natural;
   --  How many persistent pages may be changed between checkpoints:
   --  Rose.Limits.Max_Dirty_Pages, or fewer while the log is below its
   --  reserve (Set_Dirty_Limit).

   procedure Set_Dirty_Limit (Pages : Natural);
   --  Change Dirty_Limit to Pages, at most Rose.Limits.Max_Dirty_Pages.
   --  Pages already changed past it stay changed.

   procedure Set_Read_Only (Position : Cursor);
   --  Has_Element (Position) must be True.
   --  Makes the page read only. It stays dirty, and in the dirty page
   --  list, until Clear_Dirty_Pages: a checkpoint that fails leaves it
   --  there, to be saved by the next one.

   procedure Insert
     (Process    : Process_Id;
      Virtual    : Rose.Addresses.Virtual_Page_Address;
      Physical   : Rose.Addresses.Physical_Page_Address;
      Mapped     : Boolean;
      Readable   : Boolean;
      Writable   : Boolean;
      Executable : Boolean;
      Persistent : Boolean);

   procedure Delete_All
     (Process : Process_Id);

   procedure Delete (Position : Cursor);
   --  Forget the page at Position, without freeing its physical page or
   --  unmapping it. The next checkpoint doesn't save it.

   procedure Sweep_Clean_Pages
     (Try_Page : not null access
        procedure (Position : Cursor;
                   Taken    : out Boolean);
      Position : out Cursor);
   --  Move a clock hand round the table, once at most, offering Try_Page
   --  each page that is mapped, persistent, clean and read only, from the
   --  page after the one the hand last stopped at: the pages that have
   --  been longest since the hand passed them come first (#973). Stop at
   --  the first page that Try_Page takes, and return it, or zero if it
   --  took none. Try_Page must not change the table.

   procedure Sweep_Changed_Pages
     (Try_Page : not null access
        procedure (Position : Cursor;
                   Taken    : out Boolean);
      Position : out Cursor);
   --  As Sweep_Clean_Pages, with the same clock hand, for each page that
   --  is mapped, persistent and dirty: a page to page out to the log
   --  (#974).

   procedure Iterate_Process_Pages
     (Process : Process_Id;
      Base    : Rose.Addresses.Virtual_Page_Address;
      Bound   : Rose.Addresses.Virtual_Page_Address;
      Action  : not null access procedure (Position : Cursor));
   --  Call Action for each page of Process from Base to Bound - 1. Action
   --  may Delete the page it is given.

   function Find
     (Process    : Process_Id;
      Virtual    : Rose.Addresses.Virtual_Page_Address)
      return Cursor;

   procedure Iterate_Dirty_Pages
     (Process : not null access
        procedure (Position : Cursor));

   procedure Clear_Dirty_Pages;
   --  Every page in the dirty page list is clean, and the list is empty:
   --  a checkpoint has saved them. A page marked Set_Next_Checkpoint stays
   --  dirty and in the list, and loses the mark.

   procedure Set_Next_Checkpoint
     (Position : Cursor;
      Next     : Boolean);
   --  Next: the dirty page at Position isn't in the checkpoint that is
   --  running, since its frame was filled after the checkpoint started.
   --  The next checkpoint saves it (ADR 0030, section 1).

   function Is_Next_Checkpoint (Position : Cursor) return Boolean;

   procedure Set_Written (Position : Cursor);
   --  The kernel made the page at Position writable during a checkpoint,
   --  and a process wrote it (ADR 0030, section 5). As Set_Writable, but
   --  the page is already mapped writable, and is added to the dirty page
   --  list even past Rose.Limits.Max_Dirty_Pages, which is why the log's
   --  reserve has room for Rose.Limits.Checkpoint_Written_Pages more.

   function Dirty_Page_Count return Natural;

   function Free_Entries return Natural;
   --  How many more pages Insert can track (#591).

   function Table_Size return Natural;
   --  How many pages the table can track now, used or free (#1562).

   function Growth_Pages (Count : Natural) return Natural;
   --  The free pages, beyond Rose.Limits.Reserve_High_Pages, that
   --  Ensure_Entries (Count) needs to grow the table by the least it
   --  would, or 0 if Count entries are free (#1814).

   function Ensure_Entries (Count : Natural) return Boolean;
   --  True if Insert can track Count more pages. If fewer entries are
   --  free, the table grows first, by a quarter or by what Count needs,
   --  while mem keeps Rose.Limits.Reserve_High_Pages free after it. It
   --  writes nothing to the console: it is on the path of a page fault
   --  (#1544).

private

   type Cursor is new Natural;

   function Has_Element (Position : Cursor) return Boolean
   is (Position /= 0);

end Mem.Page_Table;
