with System.Storage_Elements;

with Rose.Addresses;
with Rose.Capabilities;
with Rose.Checkpoints;
with Rose.Objects;
with Rose.Words;

with Rose.Interfaces.Processes.Memory;

package Mem.Processes is

   function Is_Valid_Process_Id
     (Process : Process_Id)
      return Boolean;

   function Get_Object_Id
     (Process : Rose.Objects.Capability_Identifier)
      return Rose.Objects.Object_Id;
   --  The object id of the process whose caps have the identifier
   --  Process: the Process interface's Get_Object_Id.

   function Process_Object_Id
     (Process : Process_Id)
      return Rose.Objects.Object_Id;
   --  The object id of the process in slot Process.

   function Find_Process
     (Identifier : Rose.Objects.Capability_Identifier)
      return Process_Id;
   --  The process whose caps have Identifier, or 0 if there is none.

   function Process_Identifier
     (Process : Process_Id)
      return Rose.Objects.Capability_Identifier;
   --  The identifier of the caps that mem makes for Process. It comes from
   --  the process's object id, which is never used again and is the same
   --  after a restore, and not from its slot, which the next process can
   --  take. So a cap for an ended process reaches no other process
   --  (#616).

   function Get_Process_Id
     (Process : Rose.Objects.Object_Id)
      return Process_Id;

   --  Replacing a running process (ADR 0032, #866).

   function Is_Launched (Process : Process_Id) return Boolean;
   --  Process is in use, and was launched, not a boot module, which the
   --  update boot replaces with the boot set (ADR 0031, section 3).

   function Parent_Bank
     (Process : Process_Id)
      return Rose.Capabilities.Capability;
   --  The bank that Process's own bank is a sub-bank of, from the store,
   --  or the null cap.

   procedure Swap_Records (Old, New_Version : Process_Id);
   --  The kernel has swapped the two processes' object ids: New_Version
   --  has Old's, and Old has New_Version's launch-time one. Swap what
   --  names a process by its object id, so that each slot's record goes
   --  on matching the process in it: the object id, the cap of the
   --  kernel process, which names it by object id, and mem's caps for
   --  it, whose identifier comes from it (#616). The segments, page
   --  tables and bank stay with the slot.

   procedure Hand_Over_Banks (Old_Oid, New_Oid : Rose.Objects.Object_Id);
   --  The store's Hand_Over (#863), with the two processes' object ids
   --  before the swap.

   function Get_Process_Heap_Bound
     (Process : Process_Id)
      return Rose.Addresses.Virtual_Page_Address;

   function Get_Page_Object_Id
     (Process         : Process_Id;
      Virtual_Page    : Rose.Addresses.Virtual_Page_Address)
      return Rose.Objects.Object_Id;

   function Get_Virtual_Address
     (Process : Process_Id;
      Page    : Rose.Objects.Page_Object_Id)
     return Rose.Addresses.Virtual_Page_Address;

   procedure Get_Process_Segment
     (Process         : Process_Id;
      Virtual_Page    : Rose.Addresses.Virtual_Page_Address;
      Page_Object     : out Rose.Objects.Object_Id;
      Valid           : out Boolean;
      Readable        : out Boolean;
      Writable        : out Boolean;
      Executable      : out Boolean;
      Persistent      : out Boolean);

   procedure Resume_Process
     (Process         : Process_Id);

   procedure Set_Suspended
     (Process   : Process_Id;
      Suspended : Boolean);
   --  Suspend Process, or continue it, through its kernel cap, for its
   --  launcher (Process_Control.Suspend and Continue; ADR 0006, section
   --  3; #1074).

   procedure Kill_Process
     (Process   : Process_Id;
      Bank_Gone : Boolean);
   --  Destroy Process and drop its segments and caps. A private segment's
   --  region is released, unless Bank_Gone: the store has destroyed the
   --  process's bank, and with it the private regions that elf made in
   --  it, so their owner caps name nothing and are only deleted (#2002).

   procedure Fault_Process
     (Process : Process_Id;
      Message : String);

   function New_Process
     (Process_Cap : Rose.Capabilities.Capability;
      Bank_Cap    : Rose.Capabilities.Capability;
      Transient   : Boolean)
      return Rose.Capabilities.Capability;
   --  Bank_Cap is the bank that the process is launched against: its own
   --  bank is a new sub-bank of it (ADR 0015, #750).  Mem deletes
   --  Bank_Cap.  A Transient process is never saved (#524): no checkpoint
   --  includes it, its writable pages are never written to the log, and
   --  its bank is a transient one, which the store destroys at a
   --  restore.

   procedure Set_Process_Banks (Banks_Cap : Rose.Capabilities.Capability);
   --  The storage server's Process_Banks, which init gives mem at every
   --  boot (#750).

   procedure Set_Ended (Ended_Cap : Rose.Capabilities.Capability);
   --  Give the store the cap to send to when it queues processes to end.

   function Get_Bank_Cap
     (Process : Process_Id)
      return Rose.Capabilities.Capability;
   --  The cap for Process's own bank, or the null cap.  Mem keeps one,
   --  and asks the store for it again after a restore.

   procedure End_Bank (Process : Rose.Objects.Object_Id);
   --  Process has ended: tell the store to destroy its own bank, which
   --  ends the processes whose banks are below it.

   function Find_By_Oid
     (Oid : Rose.Objects.Object_Id)
      return Process_Id;
   --  The process whose object id is Oid, or 0.

   function Take_Ended return Rose.Objects.Object_Id;
   --  The next process to end because its bank was destroyed, from the
   --  store's Process_Banks, or 0.

   procedure Set_Released (Released_Cap : Rose.Capabilities.Capability);
   --  Give the store the signal cap to raise when it releases a region.

   procedure Take_Released
     (Base  : out Rose.Objects.Object_Id;
      Bound : out Rose.Objects.Object_Id);
   --  The pages of the next region that the store has released, from
   --  its Process_Banks, or zeros.

   procedure Drop_Region_Segments
     (Base  : Rose.Objects.Object_Id;
      Bound : Rose.Objects.Object_Id);
   --  The store has released the region of pages Base .. Bound - 1:
   --  remove every segment of every process that maps it, and free its
   --  pages without writing them back, since the region is gone
   --  (#1297). A process that touches the segment again faults.

   function Register_Process
     (Process_Cap : Rose.Capabilities.Capability;
      Boot_Module : Boolean)
      return Process_Id;
   --  Give the kernel process Process_Cap a slot. Boot modules have slots
   --  of their own, below every launched process's, because the install
   --  media boots more of them than hd0 does: a slot a launched process
   --  had at a checkpoint must still be free when an update boot
   --  restores it (#873). 0 if there is no free slot.

   function Get_Heap_Cap
     (Process : Process_Id)
      return Rose.Capabilities.Capability;

   function Get_Control_Cap
     (Process : Process_Id)
      return Rose.Capabilities.Capability;
   --  The Process_Control cap for Process, which its launcher holds
   --  (#99). It is made when it is first asked for, and kept.

   function Get_Signal_Cap
     (Process : Process_Id;
      Signal  : Rose.Words.Word_32)
      return Rose.Capabilities.Capability;
   --  A signal cap for Process's named signal Signal, Interrupt,
   --  Terminate or Stop, for its launcher (Process_Control.Signal_Cap,
   --  #1075, #1622).
   --  The kernel makes it through the process's kernel cap the first time
   --  it is asked for, and it is kept, as the Process_Control cap is.
   --  Null for any other signal, or if the kernel refuses.

   procedure Set_Published_Interface_Cap
     (Process : Process_Id;
      Cap     : Rose.Capabilities.Capability);

   function Published_Interface_Cap
     (Process : Process_Id)
      return Rose.Capabilities.Capability;

   procedure Initialize_Page
     (Process       : Process_Id;
      Physical_Page : Rose.Addresses.Physical_Page_Address;
      Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
      From_Log      : out Boolean);
   --  Fill Physical_Page with what Virtual_Page of Process holds: the
   --  latest copy that the log has, from the process's index (ADR 0028,
   --  section 7), or else the page of its segment's region, or zeroes.
   --  From_Log is True if it came from the log.

   Max_Read_Ahead : constant := 16;
   --  The most pages that Initialize_Pages reads at once: 64 KiB, the
   --  most that one Storage.Region_Access.Get gives (#1835).

   Read_Ahead_Pages : constant := 4;
   --  How many pages a fault reads, its own included, when the pages
   --  after it are in the same read-only segment and not in memory.

   Read_Ahead_Free_Pages : constant := 1024;
   --  A fault reads ahead only while more pages than this are free, and
   --  only into free pages and free cache entries. Read-ahead trades
   --  free memory for fewer reads: with little free memory, the pages
   --  it read would push out pages that are used again (#1835).

   type Physical_Page_Array is
     array (Positive range <>) of Rose.Addresses.Physical_Page_Address;

   function Read_Ahead_Limit
     (Process      : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Natural;
   --  How many pages from Virtual_Page of Process, itself included, one
   --  request can read: pages of the same persistent read-only segment,
   --  at most Read_Ahead_Pages. Zero if Virtual_Page is in no such
   --  segment (#1835).

   procedure Initialize_Pages
     (Process        : Process_Id;
      Physical_Pages : Physical_Page_Array;
      Virtual_Page   : Rose.Addresses.Virtual_Page_Address;
      Read           : out Natural);
   --  Fill Physical_Pages with the pages of Process from Virtual_Page on,
   --  in its persistent read-only segment, with one Get of that many
   --  pages from the segment's region (#1835). There are at most
   --  Read_Ahead_Limit of them. Read is how many were filled: all of
   --  them, or, if the store refused the request, only the first, read
   --  with a Get of one page.

   procedure Add_Segment
     (Process       : Process_Id;
      Virtual_Base  : Rose.Addresses.Virtual_Page_Address;
      Virtual_Bound : Rose.Addresses.Virtual_Page_Address;
      Region        : Rose.Capabilities.Capability;
      Region_Offset : Rose.Words.Word;
      Readable      : Boolean;
      Writable      : Boolean;
      Executable    : Boolean;
      Resizable     : Boolean;
      Success       : out Boolean;
      Private_Region : Boolean := False;
      Shared        : Boolean := False);
   --  Region is the interface cap of a Region_Access, or of a Region if
   --  Private_Region is True: then the region belongs to the process, and
   --  is released when the process is gone (#403). Shared is True if the
   --  segment maps the region's pages themselves, shared with every
   --  process that maps them shared (ADR 0025). Success is False, and
   --  the segment is left out, if it overlaps another segment of the
   --  process, or the range a resizable one can grow into (#970), if the
   --  process has too many segments, or if the region has no range. Mem
   --  then doesn't keep Region, which stays the caller's.

   procedure Remove_Segment
     (Process      : Process_Id;
      Virtual_Base : Rose.Addresses.Virtual_Page_Address);
   --  Unmap the segment that starts at Virtual_Base, and free its pages.
   --  The last mapping of a shared page writes it back to its region, if
   --  it has been changed.

   procedure Release_Shared_Segments (Process : Process_Id);
   --  Process is gone: drop its mappings of shared pages, and write back
   --  those that it was the last to map. Its other pages are freed by
   --  Mem.Page_Table.Delete_All.

   function Shared_Page
     (Process      : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Rose.Objects.Object_Id;
   --  The store page that Virtual_Page of Process maps, if it is in a
   --  shared segment, or zero.

   function Region_Page
     (Process      : Process_Id;
      Virtual_Page : Rose.Addresses.Virtual_Page_Address)
      return Rose.Objects.Object_Id;
   --  The store page that Virtual_Page of Process is read from, or zero if
   --  its segment has no region.

   type Fault_Kind is
     (Region_Fault, Log_Fault, Zero_Fault, Cached_Fault, Write_Fault,
      Invalid_Fault);
   --  A page read from its segment's region, a page read from the
   --  checkpoint log (ADR 0028), a page filled with zeroes, a page of a
   --  read-only segment that was already in memory (#200), a write to a
   --  mapped page, which makes it writable and dirty, and an access that
   --  is not allowed.

   procedure Count_Fault
     (Process : Process_Id;
      Kind    : Fault_Kind;
      Ticks   : Natural);
   --  Count a fault of Process that took Ticks to handle. The counts are
   --  reported as trace events when the process is gone (#195).

   procedure Initialize;
   --  Give the table its first chunk of entries, which the boot modules
   --  take, before any process is added (#1466).

   function Last_Process return Process_Id;
   --  The highest process id that the table has room for. Every process
   --  is from 1 to it, and the table grows as processes are added, so
   --  it isn't sized from the limit on processes (#1466).

   procedure Hold_Fault
     (Process  : Process_Id;
      Object   : Rose.Objects.Object_Id;
      Virtual  : Rose.Words.Word;
      Physical : Rose.Words.Word;
      Action   : Rose.Interfaces.Processes.Memory.Page_Access_Type);
   --  Keep the fault of Process, Object to the kernel, to handle again
   --  when mem's part of the next checkpoint is done (Mem.Server). A
   --  process has one fault at a time, so its entry holds it (#1466).

   procedure Take_Held_Fault
     (Process  : Process_Id;
      Found    : out Boolean;
      Object   : out Rose.Objects.Object_Id;
      Virtual  : out Rose.Words.Word;
      Physical : out Rose.Words.Word;
      Action   : out Rose.Interfaces.Processes.Memory.Page_Access_Type);
   --  If Process has a held fault, Found is True, and the fault is no
   --  longer held.

   function Store_Read_Count return Natural;
   --  The number of pages read from a region since boot, for the status
   --  bar (#210). Cache hits, zero fills and write faults are not counted.

   procedure Add_Nonpersistent_Segment
     (Process       : Process_Id;
      Virtual_Base  : Rose.Addresses.Virtual_Page_Address;
      Virtual_Bound : Rose.Addresses.Virtual_Page_Address;
      Readable      : Boolean;
      Writable      : Boolean;
      Executable    : Boolean;
      Resizable     : Boolean;
      Success       : out Boolean);
   --  Success is False, and the segment is left out, if it overlaps
   --  another segment of the process (#970), or the process has too many.

   procedure Resize_Segment
     (Process           : Process_Id;
      New_Virtual_Bound : Rose.Addresses.Virtual_Page_Address);

   Max_Grow_Pages : constant := 16;
   --  The most pages that Grow_Heap_Now maps at once.

   procedure Grow_Heap_Now
     (Process : Process_Id;
      Pages   : Natural;
      Success : out Boolean);
   --  Grow the heap of Process, a boot module, whose heap isn't
   --  persistent, by Pages pages, and map them now, so that the process
   --  never faults on them: the store, which mem calls, mustn't wait on
   --  mem (#1534). Success is False, and the heap is as it was, if Pages
   --  is not in 1 .. Max_Grow_Pages, the heap would pass its limit,
   --  there aren't Pages physical pages for it, the table of mapped pages
   --  hasn't room to track them as well as its reserve (#1161), or the
   --  kernel refuses a page because it has too little heap for a page
   --  table (#1540).

   procedure Iterate_Saved_Processes
     (Process : not null access procedure (Pid : Process_Id));
   --  Call Process for each process that goes into a checkpoint: every
   --  process with a persistent segment, whether it is active or
   --  faulted.

   procedure Save_Process
     (Process : Process_Id;
      Item    : in out Rose.Checkpoints.Mem_Process_Record);
   --  Fill in Item, which is all zeroes, for Process.

   --  Restoring a checkpoint (the Memory_Restore interface).

   procedure Restore_Process
     (Id              : Rose.Objects.Capability_Identifier;
      Process         : Rose.Capabilities.Capability;
      Mem_Pid         : Natural;
      Index_Directory : Rose.Words.Word);

   procedure Restore_Segment
     (Id            : Rose.Objects.Capability_Identifier;
      Mem_Pid       : Natural;
      Base          : Rose.Words.Word;
      Bound         : Rose.Words.Word;
      Limit         : Rose.Words.Word;
      Flags         : Rose.Words.Word;
      Region        : Rose.Capabilities.Capability;
      Region_Offset : Rose.Words.Word);

   procedure Restore_Zero_Segment
     (Id      : Rose.Objects.Capability_Identifier;
      Mem_Pid : Natural;
      Base    : Rose.Words.Word;
      Bound   : Rose.Words.Word;
      Limit   : Rose.Words.Word;
      Flags   : Rose.Words.Word);

   procedure Restore_Page
     (Id           : Rose.Objects.Capability_Identifier;
      Mem_Pid      : Natural;
      Virtual_Page : Rose.Words.Word;
      Page         : System.Storage_Elements.Storage_Array);

   procedure Load_Page
     (Id           : Rose.Objects.Capability_Identifier;
      Mem_Pid      : Natural;
      Virtual_Page : Rose.Words.Word);
   --  Memory_Restore.Load_Page: read the page in now, clean, as a fault
   --  on it would.

   procedure Restore_Shared_Page
     (Id         : Rose.Objects.Capability_Identifier;
      Store_Page : Rose.Objects.Object_Id;
      Page       : System.Storage_Elements.Storage_Array);

   function Resident_Pages
     (Id      : Rose.Objects.Capability_Identifier;
      Process : Rose.Objects.Object_Id)
      return Rose.Words.Word_64;
   --  Memory_Observer.Resident_Pages: the pages mapped for the process
   --  whose object id is Process, or 0 if there is none (ADR 0054).

   procedure Get_Physical_Memory
     (Id    : Rose.Objects.Capability_Identifier;
      Total : out Rose.Words.Word_64;
      Free  : out Rose.Words.Word_64;
      Dirty : out Rose.Words.Word_64);
   --  Memory_Observer.Get_Physical_Memory.

end Mem.Processes;
