with System.Storage_Elements;

with Rose.Addresses;
with Rose.Invocation;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

package Rose.Checkpoints is

   use type System.Storage_Elements.Storage_Offset;
   use type Rose.Words.Word_32;

   --  A checkpoint log entry holds, in this order:
   --
   --  * any number of batches of the memory server's pages, which it
   --    paged out between checkpoints, while the entry was open (ADR
   --    0028, section 4);
   --  * the kernel's tables;
   --  * the storage server's tables;
   --  * the memory server's pages that the checkpoint saves;
   --  * the index pages that name them (ADR 0028);
   --  * the memory server's tables;
   --  * if the memory server's table header has Mem_Has_Shared_Pages, the
   --    pages of shared segments (ADR 0025).
   --
   --  The log's segment summaries tag each page with what it is (ADR
   --  0064, section 2), and a reader finds each server's tables by their
   --  tags (Log_Reader.Find_Tables). Each table's header page counts its
   --  pages.

   --  The kernel's part: a header page, the pages of derivation records,
   --  the pages of the boot servers' endpoints (ADR 0080), then for each
   --  persistent process a process record page followed by its
   --  capability pages.  The
   --  kernel writes a snapshot of these into the checkpoint server's
   --  buffer when the checkpoint starts, and the checkpoint server
   --  appends the pages to the log.  The header page also lists the
   --  interrupts that persistent processes handle: each is the vector,
   --  the process, and the endpoint cap in that process that the kernel
   --  sends the interrupt to.

   Kernel_Table_Magic   : constant := 16#4B54_4142_4C45_5331#;
   Kernel_Table_Version        : constant := 20;
   Oldest_Kernel_Table_Version : constant := 16;
   Member_Kernel_Table_Version : constant := 19;
   --  The first version with member sets (ADR 0075). The processes of an
   --  older checkpoint were built before members, and their clients bind
   --  only by position, which no server or kernel answers since #2206.
   --  Version 2 added the interrupts, version 3 the next object id,
   --  version 4 each process's FPU and SSE state, version 5 the packing
   --  of a capability's header, version 6 the derivation records
   --  (ADR 0001), version 7 a table of 64 endpoints in each process,
   --  version 8 each process's signal bits (ADR 0006), version 9 the
   --  interfaces of the boot set that wrote it (ADR 0031, #375),
   --  version 10 the 28-word invocation record, with four capabilities
   --  (#234), version 11 the 20-word one, with eight data words
   --  (#985), version 12 the error code in the control word (#990), and
   --  version 13 the control word's reserved bits next to the flags
   --  (#994), version 14 0.4.1's interfaces, with no change to the
   --  layout: 0.4.0 wrote version 13, and 0.4.1 refuses its checkpoints
   --  (ADR 0031, section 8; #1138), version 15 a table of 128
   --  endpoints in each process (#1199), and version 16 32 saved shared
   --  slots in each process (#1910), and version 17 each process's
   --  creation tick in place of its age, with the tick of the
   --  checkpoint in the header, so that a process record changes only
   --  when the process does (#1951), and version 18 each process's open
   --  calls, in a page after its capability pages, and the call that
   --  each shared slot was lent for (#1068), and version 19 each
   --  process's member sets, in a page after those (ADR 0075, #2021),
   --  and version 20 the boot servers' endpoints, in pages after the
   --  derivation records (ADR 0080, #2141).

   --  Restore reads versions Oldest_Kernel_Table_Version to
   --  Kernel_Table_Version: those of the bridge release, 0.5.N, and
   --  of this series (ADR 0031, section 7). It converts a version 16
   --  process record as it loads it (Restore.Checkpoints). A record of
   --  version 16 or 17 has zero for its open-call pages and for the
   --  call of each shared slot, so it needs nothing more. A record
   --  before version 19 has zero for its member page, and restore builds
   --  the page from the tree's table of interfaces as it loads the record
   --  (Rose.Interfaces.Member_Table; #2023).

   Architecture_I686   : constant := 3;
   Architecture_X86_64 : constant := 62;
   --  The architectures a checkpoint can be written for, numbered as ELF
   --  numbers machines (EM_386 and EM_X86_64 in Rose.Formats.Elf).

   This_Architecture : constant :=
     (if Standard'Address_Size = 32
      then Architecture_I686
      else Architecture_X86_64);
   --  The architecture this code is built for. A checkpoint holds the
   --  kernel's tables in its layout, and is restored only on the same
   --  one (ADR 0069, decision 6; #1768).

   pragma Compile_Time_Error
     (Standard'Address_Size /= 32 and then Standard'Address_Size /= 64,
      "This_Architecture knows only i686 and x86_64 (ADR 0069)");

   Max_Saved_Processes : constant := 2 ** 16 - 1;
   --  The most processes a checkpoint can have: the memory server
   --  numbers its processes with 16 bits (Mem.Process_Id), and every
   --  process in the kernel's tables is one of its. A restore sizes its
   --  tables from this, and not from Rose.Limits.Max_Processes, so that
   --  a checkpoint doesn't depend on the limit (#1467).

   Max_Saved_Interrupts : constant := 32;

   type Saved_Interrupt is
      record
         Vector : Rose.Words.Word_32 := 0;
         Cap    : Rose.Words.Word_32 := 0;
         Oid    : Rose.Words.Word_64 := 0;
      end record
     with Pack, Size => 128;

   type Saved_Interrupt_Array is
     array (1 .. Max_Saved_Interrupts) of Saved_Interrupt
     with Pack, Size => Max_Saved_Interrupts * 128;

   Kernel_Header_Bytes : constant :=
                           40 + Max_Saved_Interrupts * 16 + 16 + 4
                           + 4 + 8 + 4 + 4;

   type Kernel_Table_Header is
      record
         Magic           : Rose.Words.Word_64 := Kernel_Table_Magic;
         Version         : Rose.Words.Word_32 := Kernel_Table_Version;
         Page_Count      : Rose.Words.Word_32 := 0;
         --  All of the kernel's pages, including this one.
         Process_Count   : Rose.Words.Word_32 := 0;
         Interrupt_Count : Rose.Words.Word_32 := 0;
         Next_Object_Id  : Rose.Words.Word_64 := 0;
         --  The object id the kernel gives the next process.  A restore
         --  carries on from here, so that no process has the id of one
         --  that a cap in the checkpoint names.
         Record_Page_Count : Rose.Words.Word_32 := 0;
         Record_Count      : Rose.Words.Word_32 := 0;
         --  The pages of derivation records that follow this one, and
         --  how many records are in them: those numbered 1 to
         --  Record_Count, as Saved_Record.  There are no pages if no
         --  record is in use.
         Interrupts      : Saved_Interrupt_Array;
         Interface_Major : Rose.Words.Word_16 := 0;
         Interface_Minor : Rose.Words.Word_16 := 0;
         Interface_Level : Rose.Words.Word_32 := 0;
         Interface_Hash  : Rose.Words.Word_64 := 0;
         --  The interfaces of the boot set that wrote the checkpoint
         --  (Rose.Interface_Level): its release series, the number of its
         --  endpoint ids, and a hash of them.  A boot set restores the
         --  checkpoint only if it has the same series and at least the
         --  same level, and at the same level, the same hash (ADR 0031,
         --  section 2).
         Architecture    : Rose.Words.Word_32 := This_Architecture;
         --  The architecture the checkpoint was written for. A
         --  checkpoint written before it was added has zero here, and
         --  was written for i686 (Written_For).
         Unused          : Rose.Words.Word_32 := 0;
         Saved_Tick      : Rose.Words.Word_64 := 0;
         --  The kernel's tick when it wrote the tables. Each process
         --  record has the tick it was created at, in the same count, so
         --  its age at the checkpoint is Saved_Tick - Created_Tick.
         --  Version 16 has zero here.
         Boot_Endpoint_Page_Count : Rose.Words.Word_32 := 0;
         Boot_Endpoint_Count      : Rose.Words.Word_32 := 0;
         --  The pages of the boot servers' endpoints that follow the
         --  derivation records, and how many entries they hold, as
         --  Saved_Boot_Endpoint (ADR 0080). Before version 20, zero.
         Reserved        : System.Storage_Elements.Storage_Array
                             (1 .. Rose.Limits.Page_Size
                                  - Kernel_Header_Bytes) :=
                               (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   function Written_For
     (Header : Kernel_Table_Header)
      return Rose.Words.Word_32
   is (if Header.Architecture = 0
       then Architecture_I686
       else Header.Architecture);
   --  The architecture that Header's checkpoint was written for.

   --  A derivation record (ADR 0001).  The counts of the slots and the
   --  children that name it are not saved: a restore counts them again
   --  from the capabilities and the records that it restores.

   Record_Used    : constant := 1;
   Record_Revoked : constant := 2;

   type Saved_Record is
      record
         Parent : Rose.Words.Word_16 := 0;
         Flags  : Rose.Words.Word_16 := 0;
      end record
     with Pack, Size => 32;

   type Saved_Record_Array is
     array (Positive range <>) of Saved_Record
     with Pack;

   Records_Per_Page : constant := Rose.Limits.Page_Size / 4;
   Max_Record_Pages : constant := 4;

   --  An endpoint of a boot server (ADR 0080): the server's object id,
   --  which never changes (#372), the endpoint's index in the server's
   --  table, and its id. A boot server isn't saved, and registers its
   --  endpoints again at each boot, so a restore maps each restored cap
   --  to one, which holds the index, to the endpoint with the same id.

   type Saved_Boot_Endpoint is
      record
         Oid      : Rose.Words.Word_32 := 0;
         Index    : Rose.Words.Word_32 := 0;
         Endpoint : Rose.Words.Word_64 := 0;
      end record
     with Pack, Size => 128;

   type Saved_Boot_Endpoint_Array is
     array (Positive range <>) of Saved_Boot_Endpoint
     with Pack;

   Boot_Endpoints_Per_Page : constant := Rose.Limits.Page_Size / 16;
   Max_Boot_Endpoint_Pages : constant := 4;
   --  1,024 endpoints. The boot servers had 210 when this was written.

   function Boot_Endpoint_Pages (Count : Rose.Words.Word_32)
                                 return Rose.Words.Word_32
   is ((Count + Boot_Endpoints_Per_Page - 1) / Boot_Endpoints_Per_Page);
   --  The pages that Count boot endpoints take.

   Process_Record_Magic : constant := 16#5052_4F43_4553_5331#;

   Max_Saved_Waiting   : constant := 16;
   Max_Saved_Ranges    : constant := 8;
   Max_Saved_Endpoints : constant := Rose.Objects.Max_Process_Endpoints;
   --  The kernel's table, saved whole (#1198)
   Max_Saved_Shared    : constant := 32;
   --  As many as the kernel's shared slots (Max_Shared_Pages), so that
   --  every buffer lent at a checkpoint is mapped again after a restore,
   --  64 KiB ones too (#1910). It was 8 until version 16.

   Saved_Register_Bytes   : constant :=
                              (if Standard'Address_Size = 32
                               then 64 else 160);
   --  A process's registers as the kernel saves them on entry
   --  (Rose.Kernel.Arch.Stack_Frame): 60 bytes on i686, and 160 on
   --  x86_64 (#187).
   Saved_Invocation_Bytes : constant := Rose.Invocation.Record_Bytes;
   --  A checkpoint belongs to one architecture (ADR 0069 decision 6), and
   --  saves invocation records in its layout: 80 bytes on i686.
   Saved_FPU_Bytes        : constant := 512;

   --  Page range flags.
   Range_Valid         : constant := 16#01#;
   Range_Readable      : constant := 16#02#;
   Range_Writable      : constant := 16#04#;
   Range_Executable    : constant := 16#08#;
   Range_Disable_Cache : constant := 16#10#;
   Range_Write_Through : constant := 16#20#;
   Range_Fixed_Address : constant := 16#40#;

   pragma Compile_Time_Error
     (Rose.Addresses.Physical_Page_Address'Modulus > 2 ** 32
      or else Rose.Addresses.Virtual_Page_Address'Modulus > 2 ** 32,
      "page numbers no longer fit the 32-bit page fields of the "
      & "checkpoint tables");
   --  The kernel's snapshot (Saved_Page_Range, Saved_Shared_Page) and
   --  mem (Saved_Segment) store page numbers as Word_32. They fit while
   --  memory stays within 4 GB (ADR 0069, decision 2); a larger page
   --  type needs new formats here.

   type Saved_Page_Range is
      record
         Base  : Rose.Words.Word_32 := 0;
         Bound : Rose.Words.Word_32 := 0;
         Flags : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 96;

   type Saved_Endpoint is
      record
         Endpoint    : Rose.Words.Word_64 := 0;
         Receive_Cap : Rose.Words.Word_32 := 0;
         Send_Cap    : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 128;

   --  A page of another process's buffer, which the kernel mapped into
   --  this process's shared slot at Page when it delivered a call from
   --  Caller (#519). An entry with Caller 0 is free; the records of older
   --  checkpoints have only free entries. Call is the number of the
   --  caller's call that lent it, which tells its open calls apart
   --  (#1068); a record before version 18 has zero there, for any call.

   type Saved_Shared_Page is
      record
         Page   : Rose.Words.Word_32 := 0;
         Call   : Rose.Words.Word_32 := 0;
         Caller : Rose.Words.Word_64 := 0;
      end record
     with Pack, Size => 128;

   type Saved_Shared_Array is
     array (1 .. Max_Saved_Shared) of Saved_Shared_Page
     with Pack, Size => Max_Saved_Shared * 128;

   type Saved_Waiting_Array is
     array (1 .. Max_Saved_Waiting) of Rose.Words.Word_64
     with Pack, Size => Max_Saved_Waiting * 64;

   type Saved_Range_Array is
     array (1 .. Max_Saved_Ranges) of Saved_Page_Range
     with Pack, Size => Max_Saved_Ranges * 96;

   type Saved_Endpoint_Array is
     array (1 .. Max_Saved_Endpoints) of Saved_Endpoint
     with Pack, Size => Max_Saved_Endpoints * 128;

   Process_Record_Header_Bytes : constant := 96;
   --  Magic, Oid and Name, and the sixteen words from State to
   --  Waiting_Count

   Process_Record_Bytes : constant :=
                            Process_Record_Header_Bytes
                            + Max_Saved_Waiting * 8
                            + Saved_Register_Bytes
                            + 2 * Saved_Invocation_Bytes
                            + Max_Saved_Ranges * 12
                            + Max_Saved_Endpoints * 16
                            + 4 + Saved_FPU_Bytes
                            + Max_Saved_Shared * 16
                            + 4
                            + 5 * 8
                            + 4
                            + 4
                            + 4
                            + 4
                            + 4;
   --  The bytes of a process record page that are in use, field by field
   --  (#1198), so that the record's Size clause fails the build if its
   --  tables no longer fit a page. With 128 endpoints and 32 shared
   --  slots it is 3,684 on i686, and 3,860 on x86_64.

   --  State is the kernel's Process_State'Pos, and bit N of Flags is set
   --  if the process has the flag whose Process_Flag'Pos is N.
   --  Registers and the two invocation records are copied as the kernel
   --  lays them out on this architecture.  Waiting holds the object ids
   --  of the processes waiting to send to this one, in order.

   type Process_Record is
      record
         Magic            : Rose.Words.Word_64 := Process_Record_Magic;
         Oid              : Rose.Words.Word_64 := 0;
         Name             : String (1 .. 16) := (others => ' ');
         State            : Rose.Words.Word_32 := 0;
         Flags            : Rose.Words.Word_32 := 0;
         Priority         : Rose.Words.Word_32 := 0;
         Default_Cap      : Rose.Words.Word_32 := 0;
         Receive_Cap      : Rose.Words.Word_32 := 0;
         Send_Cap         : Rose.Words.Word_32 := 0;
         Last_Cap         : Rose.Words.Word_32 := 0;
         Cap_Count        : Rose.Words.Word_32 := 0;
         Cap_Page_Count   : Rose.Words.Word_32 := 0;
         Command_Endpoint : Rose.Words.Word_32 := 0;
         Waiting_Endpoint : Rose.Words.Word_32 := 0;
         Waiting_Cap_Id   : Rose.Words.Word_32 := 0;
         Queued_Endpoint  : Rose.Words.Word_32 := 0;
         Queued_Cap_Id    : Rose.Words.Word_32 := 0;
         Checkpoint_Fault : Rose.Words.Word_32 := 0;
         Waiting_Count    : Rose.Words.Word_32 := 0;
         Waiting          : Saved_Waiting_Array := (others => 0);
         Registers        : System.Storage_Elements.Storage_Array
                              (1 .. Saved_Register_Bytes) :=
                                (others => 0);
         Current_Params   : System.Storage_Elements.Storage_Array
                              (1 .. Saved_Invocation_Bytes) :=
                                (others => 0);
         Queued_Params    : System.Storage_Elements.Storage_Array
                              (1 .. Saved_Invocation_Bytes) :=
                                (others => 0);
         Page_Ranges      : Saved_Range_Array;
         Endpoints        : Saved_Endpoint_Array;
         FPU_Valid        : Rose.Words.Word_32 := 0;
         --  1 if FPU_State is the process's FPU and SSE state, in the
         --  FXSAVE layout, and 0 if it has none and starts clean.
         FPU_State        : System.Storage_Elements.Storage_Array
                              (1 .. Saved_FPU_Bytes) :=
                                (others => 0);
         Shared           : Saved_Shared_Array;
         Signals          : Rose.Words.Word_32 := 0;
         --  The signal bits that are set and not yet delivered (ADR
         --  0006).
         CPU_Ticks        : Rose.Words.Word_64 := 0;
         Invocations      : Rose.Words.Word_64 := 0;
         Received         : Rose.Words.Word_64 := 0;
         Created_Tick     : Rose.Words.Word_64 := 0;
         Faults           : Rose.Words.Word_64 := 0;
         --  The process's counters (ADR 0054, section 4). Created_Tick is
         --  the tick it was created at, which doesn't change from one
         --  checkpoint to the next (#1951); its age at the checkpoint is
         --  the header's Saved_Tick - Created_Tick. Version 16 has the age
         --  here instead. Restore_Process takes the age as zero minus this
         --  field, which Restore.Checkpoints sets for either version, so
         --  that the age carries on after a restore. A record saved before
         --  the counters were added has zeros here, and the counts start
         --  again.
         Handled_Signals  : Rose.Words.Word_32 := 0;
         --  Bit N is set if the process handles the named signal N
         --  (Rose.Signals, #1075). A record saved before it was added has
         --  zero here: the process handles none.
         Call_Number      : Rose.Words.Word_32 := 0;
         --  The number of the process's latest call that made a reply
         --  cap, which the cap carries (#1076). A record saved before it
         --  was added has zero here, as have the reply caps saved with it.
         Ignored_Signals  : Rose.Words.Word_32 := 0;
         --  Bit N is set if the process ignores the named signal N
         --  (#1663). A record saved before it was added has zero here: the
         --  process ignores none.
         Open_Call_Page_Count : Rose.Words.Word_32 := 0;
         --  1 if an Open_Call_Page follows the capability pages, and 0 if
         --  the process has no open calls to save (#1068). A record before
         --  version 18 has zero here.
         Member_Page_Count : Rose.Words.Word_32 := 0;
         --  1 if a Member_Page follows the open-call page, or the
         --  capability pages if there is none, and 0 if the process has
         --  declared no members (ADR 0075). A record before version 19
         --  has zero here: restore builds the page for it (#2023).
         Reserved         : System.Storage_Elements.Storage_Array
                              (1 .. Rose.Limits.Page_Size
                                   - Process_Record_Bytes) :=
                                     (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  A capability page holds up to Caps_Per_Page of the process's
   --  active capabilities, as its index and its 16-byte layout.

   Saved_Layout_Bytes : constant := 16;

   type Saved_Cap is
      record
         Index  : Rose.Words.Word_32 := 0;
         Layout : System.Storage_Elements.Storage_Array
                    (1 .. Saved_Layout_Bytes) := (others => 0);
      end record
     with Pack, Size => 160;

   Caps_Per_Page : constant := Rose.Limits.Page_Size / 20;

   type Saved_Cap_Array is
     array (1 .. Caps_Per_Page) of Saved_Cap
     with Pack, Size => Caps_Per_Page * 160;

   Max_Cap_Pages : constant :=
                     (Rose.Limits.Max_Process_Caps + Caps_Per_Page - 1)
                     / Caps_Per_Page;
   --  The capability pages of a process with every capability it can
   --  have: 80 pages of 204 for Rose.Limits.Max_Process_Caps, 16,127.
   --  Restore reads a process's record and its capability pages into
   --  one buffer, which has room for this many (#1924).

   type Cap_Page is
      record
         Caps     : Saved_Cap_Array;
         Reserved : System.Storage_Elements.Storage_Array
                      (1 .. Rose.Limits.Page_Size - Caps_Per_Page * 20) :=
                        (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  A process's open calls (ADR 0043, section 3; #1068) are in a page
   --  after its capability pages, if it has any that a receiver has
   --  taken. A call that it is still sending isn't saved: the process is
   --  blocked in it, and makes it again after a restore. Each call has
   --  its state, Saved_Open until it has a reply and then Saved_Replied;
   --  its number; the order of its reply among the process's held
   --  replies; the caps that it asked for in the reply; its buffer, as
   --  the pages lent writable and the pages pinned; and its reply, in
   --  the layout of an invocation record, if it has one. Paused is 1 for
   --  a pausable call (#2482); it was an unused word, which is 0 in the
   --  calls that earlier checkpoints saved. The page's Reply_Order is the
   --  order that the process's last reply had.

   Open_Call_Page_Magic  : constant := 16#4F50_4543_414C_4C31#;
   Max_Saved_Open_Calls  : constant := Rose.Limits.Max_Open_Calls;
   Saved_Open            : constant := 1;
   Saved_Replied         : constant := 2;
   Saved_Open_Call_Bytes : constant := 40 + Saved_Invocation_Bytes;
   Open_Call_Page_Header_Bytes : constant := 16;

   pragma Compile_Time_Error
     (Open_Call_Page_Header_Bytes
        + Max_Saved_Open_Calls * Saved_Open_Call_Bytes
      > Rose.Limits.Page_Size,
      "a process's open calls no longer fit their page");

   type Saved_Open_Call is
      record
         State        : Rose.Words.Word_32 := 0;
         Number       : Rose.Words.Word_32 := 0;
         Order        : Rose.Words.Word_32 := 0;
         Wants_Caps   : Rose.Words.Word_32 := 0;
         Last_Wanted  : Rose.Words.Word_32 := 0;
         Lent_Page    : Rose.Words.Word_32 := 0;
         Lent_Pages   : Rose.Words.Word_32 := 0;
         Pinned_Page  : Rose.Words.Word_32 := 0;
         Pinned_Pages : Rose.Words.Word_32 := 0;
         Paused       : Rose.Words.Word_32 := 0;
         Reply        : System.Storage_Elements.Storage_Array
                          (1 .. Saved_Invocation_Bytes) :=
                            (others => 0);
      end record
     with Pack, Size => Saved_Open_Call_Bytes * 8;

   type Saved_Open_Call_Array is
     array (1 .. Max_Saved_Open_Calls) of Saved_Open_Call
     with Pack, Size => Max_Saved_Open_Calls * Saved_Open_Call_Bytes * 8;

   type Open_Call_Page is
      record
         Magic       : Rose.Words.Word_64 := Open_Call_Page_Magic;
         Count       : Rose.Words.Word_32 := 0;
         --  The calls saved, in Calls (1 .. Count).
         Reply_Order : Rose.Words.Word_32 := 0;
         Calls       : Saved_Open_Call_Array;
         Reserved    : System.Storage_Elements.Storage_Array
                         (1 .. Rose.Limits.Page_Size
                              - Open_Call_Page_Header_Bytes
                              - Max_Saved_Open_Calls
                                * Saved_Open_Call_Bytes) :=
                           (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  A process's member sets (ADR 0075, section 2) are in a page after
   --  its open-call page, or after its capability pages if it has none,
   --  if it has declared members (version 19). Sets (I) is the set of
   --  the endpoint at index I of the process's endpoint table: element J
   --  is set if endpoint J is a member of that interface. An endpoint
   --  whose own element is set has declared members, and one whose own
   --  element is clear has none, and can't be bound. The kernel keeps a
   --  process's sets in this layout too, on a page of its heap, so a
   --  checkpoint copies the page as it is.

   Member_Page_Magic : constant := 16#4D45_4D42_4552_5331#;

   type Member_Set is
     array (1 .. Max_Saved_Endpoints) of Boolean
     with Pack, Size => Max_Saved_Endpoints;

   type Member_Set_Array is
     array (1 .. Max_Saved_Endpoints) of Member_Set
     with Size => Max_Saved_Endpoints * Max_Saved_Endpoints;

   Member_Page_Header_Bytes : constant := 16;
   Member_Sets_Bytes        : constant :=
                                Max_Saved_Endpoints * Max_Saved_Endpoints / 8;

   type Member_Page is
      record
         Magic    : Rose.Words.Word_64 := Member_Page_Magic;
         Unused   : Rose.Words.Word_64 := 0;
         Sets     : Member_Set_Array := (others => (others => False));
         Reserved : System.Storage_Elements.Storage_Array
                      (1 .. Rose.Limits.Page_Size
                           - Member_Page_Header_Bytes
                           - Member_Sets_Bytes) :=
                        (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  The storage server's part comes next: a header page, a page of
   --  generations, then its regions, Regions_Per_Page to a page.  A
   --  region is saved with its index, which the caps for it carry as
   --  their identifier, its pages Base .. Bound - 1, Root, the index of
   --  the region that the pages were reserved for, which is its own
   --  unless it is a subregion, and
   --  Pages, how many of its pages have space on a backing store, which
   --  only a region that is its own root counts.  A region's pages are
   --  the page ids from the header's Next_Page on, never used again.
   --
   --  The block map isn't in the log (ADR 0038).  It is a tree of pages
   --  on the backing stores, from a page id less Page_Object_Id'First to
   --  the device page that holds the page, written at each checkpoint
   --  before this table.  The header names its root, a device page, and
   --  its height, and which of the two copies of the free map's image the
   --  checkpoint wrote, at the start of each backing store.  The storage
   --  server reads them back itself (Storage_Checkpoint.Restore_Table_
   --  Page).  A page with no entry in the tree reads as zeroes.
   --
   --  The banks come last (ADR 0014, #518): Bank_Page_Count pages, which
   --  hold Bank_Count banks, Banks_Per_Page to a page, each with its
   --  index, which the caps for it carry as their identifier, its parent
   --  (zero for the root bank) and its limits.  A region is saved with
   --  the bank it is charged to.  What a bank has been charged isn't
   --  saved: the storage server works it out again from the regions.
   --
   --  A region or a bank is in a slot, 1 .. Max_Store_Slots, and the
   --  identifier that its caps carry is its slot and the slot's
   --  generation: slot + Store_Generation_Unit * generation (#967,
   --  #1444).  Releasing a region, or destroying a bank, moves its slot
   --  to the next generation, so the caps to it don't reach the next
   --  region or bank in the slot.  A slot that reaches Retired_Generation
   --  is never used again (ADR 0010, section 3).  The pages after the
   --  header have the generation of every slot that the store has, used
   --  or not, so that a restore doesn't make old caps work again; the
   --  regions start after them.  The tables' index of a region or bank is
   --  its slot.
   --
   --  The store's slots grow, Generations_Per_Page at a time in the
   --  table (#1534): its generation pages are K pages of the regions'
   --  slots' generations, then K of the banks', where K is half the pages
   --  that the header's Page_Count leaves after its own page, the regions
   --  and the banks (Store_Generation_Pages).
   --
   --  Version 3 replaced the space of each region and its fresh pages
   --  with the map, version 4 added the banks, version 5 replaced the
   --  map with the tree on the backing stores, version 6 added the
   --  generations, version 8 moved them to a page of their own, of 16
   --  bits each, for 1023 slots (#1444; Version_8_Generation_Page), and
   --  version 9 to as many pages as the slots need (#1534). A store reads
   --  version 8 too.  A version of 0 is a table whose tree couldn't be
   --  written, which can't be restored.

   Store_Table_Magic   : constant := 16#5354_4F52_4554_4231#;
   Store_Table_Version : constant := 9;
   Oldest_Store_Table_Version : constant := 8;

   Max_Store_Slots       : constant := 2 ** 16 - 1;
   Store_Generation_Unit : constant := 2 ** 16;
   Retired_Generation    : constant := 2 ** 15 - 1;
   --  A slot is below Store_Generation_Unit, so that the slot and the
   --  generation share an identifier. Every region's and bank's
   --  identifier is below 2 ** 31: the store's dependents have the
   --  identifiers from there, and a call to Release, which regions and
   --  dependents share, is given to the one that owns its identifier
   --  (#1220).

   Generations_Per_Page : constant := Rose.Limits.Page_Size / 2;

   type Generation_Page is
     array (1 .. Generations_Per_Page) of Rose.Words.Word_16
     with Pack, Size => Rose.Limits.Page_Size * 8;
   --  Page J of the regions' or banks' generations holds those of slots
   --  (J - 1) * Generations_Per_Page + 1 .. J * Generations_Per_Page.

   Version_8_Slots : constant := 1023;

   type Version_8_Generations is
     array (1 .. Version_8_Slots) of Rose.Words.Word_16
     with Pack, Size => Version_8_Slots * 16;

   type Version_8_Generation_Page is
      record
         Region_Generations : Version_8_Generations := (others => 0);
         Bank_Generations   : Version_8_Generations := (others => 0);
         Reserved           : System.Storage_Elements.Storage_Array
                                (1 .. Rose.Limits.Page_Size
                                        - 4 * Version_8_Slots) :=
                                  (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;
   --  Version 8's one page of generations, for slots 1 .. 1023.

   Max_Saved_Ended : constant := (Rose.Limits.Page_Size - 56) / 8;
   --  505: as many as fill the store's header page after its other
   --  fields. Until #1467 there were Max_Processes of them, 96 at the
   --  last, and the rest of the page was reserved and zero, so a table
   --  written then reads the same.

   type Store_Ended_Processes is
     array (1 .. Max_Saved_Ended) of Rose.Words.Word_64
     with Pack, Size => Max_Saved_Ended * 64;
   --  The processes that the store has queued for mem to end, because
   --  their banks were destroyed, and that mem hadn't ended when the
   --  store saved its tables (#1174). A restore ends them before any
   --  process runs.

   type Store_Table_Header is
      record
         Magic            : Rose.Words.Word_64 := Store_Table_Magic;
         Next_Page        : Rose.Words.Word_64 := 0;
         Version          : Rose.Words.Word_32 := Store_Table_Version;
         Page_Count       : Rose.Words.Word_32 := 0;
         --  All of the storage server's pages, including this one.
         Region_Count     : Rose.Words.Word_32 := 0;
         Tree_Height      : Rose.Words.Word_32 := 0;
         Image_Copy       : Rose.Words.Word_32 := 0;
         Bank_Count       : Rose.Words.Word_32 := 0;
         Bank_Page_Count  : Rose.Words.Word_32 := 0;
         Ended_Count      : Rose.Words.Word_32 := 0;
         --  The first Ended_Count of Ended are queued to end (#1174).
         --  It was always zero before, so a table without them reads
         --  as one with none.
         Tree_Root        : Rose.Words.Word_64 := 0;
         Ended            : Store_Ended_Processes := (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   type Saved_Region is
      record
         Index    : Rose.Words.Word_32 := 0;
         Root     : Rose.Words.Word_32 := 0;
         Base     : Rose.Words.Word_64 := 0;
         Bound    : Rose.Words.Word_64 := 0;
         Pages    : Rose.Words.Word_32 := 0;
         Bank     : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 256;

   Regions_Per_Page : constant := Rose.Limits.Page_Size / 32;

   type Saved_Region_Array is
     array (1 .. Regions_Per_Page) of Saved_Region
     with Pack, Size => Regions_Per_Page * 256;

   type Region_Page is
      record
         Regions : Saved_Region_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   type Saved_Bank is
      record
         Index        : Rose.Words.Word_32 := 0;
         Parent       : Rose.Words.Word_32 := 0;
         Page_Limit   : Rose.Words.Word_64 := 0;
         Region_Limit : Rose.Words.Word_32 := 0;
         Owner        : Rose.Words.Word_32 := 0;
         --  The object id of the process whose own bank it is (ADR 0015,
         --  #750), or zero.  Process object ids fit in 32 bits.
         Flags        : Rose.Words.Word_32 := 0;
         --  Bank_Transient (#524).
         Reserved     : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 256;

   Bank_Transient : constant := 1;
   --  The bank of a transient process, which a restore destroys (#524).

   Banks_Per_Page : constant := Rose.Limits.Page_Size / 32;

   type Saved_Bank_Array is
     array (1 .. Banks_Per_Page) of Saved_Bank
     with Pack, Size => Banks_Per_Page * 256;

   type Bank_Page is
      record
         Banks    : Saved_Bank_Array;
         Reserved : System.Storage_Elements.Storage_Array
                      (1 .. Rose.Limits.Page_Size - Banks_Per_Page * 32) :=
                        (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   function Store_Region_Pages
     (Region_Count : Rose.Words.Word_32)
      return Natural
   is ((Natural (Region_Count) + Regions_Per_Page - 1) / Regions_Per_Page);
   --  The pages that a store table's regions take.

   function Store_Generation_Pages
     (Version         : Rose.Words.Word_32;
      Page_Count      : Rose.Words.Word_32;
      Region_Count    : Rose.Words.Word_32;
      Bank_Page_Count : Rose.Words.Word_32)
      return Natural
   is (if Natural (Version) = 8 then 1
       elsif Natural (Page_Count)
         > 1 + Store_Region_Pages (Region_Count)
             + Natural (Bank_Page_Count)
       then Natural (Page_Count) - 1
         - Store_Region_Pages (Region_Count)
         - Natural (Bank_Page_Count)
       else 0);
   --  The pages of generations in a store table whose header says these:
   --  one for version 8, else the pages between the header and the
   --  regions, which is twice the pages of either kind's. The regions
   --  start after the header and these.

   --  The memory server's tables come after its pages and index pages: a
   --  header page, then a record page for each of its active processes,
   --  which are the persistent ones.  A record names the process by its
   --  object id and by the memory server's own process id, which the caps
   --  the memory server gave the process use as their identifier, and
   --  which the header pages below use for pages.
   --
   --  Version 2 put the tables after the pages, and added the header's
   --  Flags and each process's Index_Directory (ADR 0028).

   Mem_Table_Magic   : constant := 16#4D45_4D54_4142_4C31#;
   Mem_Table_Version : constant := 3;

   Mem_Has_Shared_Pages : constant := 16#0001#;
   --  A flag of Mem_Table_Header: the pages of shared segments follow the
   --  tables.

   Mem_Has_Index : constant := 16#0002#;
   --  A flag of Mem_Table_Header: each process's Index_Directory names
   --  every page of it that the log holds (ADR 0028, section 2), so a
   --  restore can read its pages through the index rather than from
   --  every entry (section 9). Checkpoints from before #949 don't have
   --  it.

   type Mem_Table_Header is
      record
         Magic         : Rose.Words.Word_64 := Mem_Table_Magic;
         Version       : Rose.Words.Word_32 := Mem_Table_Version;
         Page_Count    : Rose.Words.Word_32 := 0;
         --  All of the memory server's table pages, including this one.
         Process_Count : Rose.Words.Word_32 := 0;
         Flags         : Rose.Words.Word_32 := 0;
         Segment_Count : Rose.Words.Word_32 := 0;
         Usage_Pages   : Rose.Words.Word_32 := 0;
         Stamped       : Rose.Words.Word_64 := 0;
         Reserved      : System.Storage_Elements.Storage_Array
                           (1 .. Rose.Limits.Page_Size - 40) :=
                             (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;
   --  From version 3, the process records are followed by Usage_Pages
   --  pages of the table of segment usage (Segment_Usage_Page), for
   --  Segment_Count segments from segment 0, so Page_Count is 1 +
   --  Process_Count + Usage_Pages. Stamped is the sequence number of the
   --  latest entry whose segments the table records, which is the entry
   --  before the one that holds these tables.

   Mem_Process_Magic : constant := 16#4D50_524F_4345_5331#;

   Max_Saved_Segments : constant := 32;
   --  A process record holds up to 101 segments in its page (ADR 0025).

   --  Segment flags.
   Segment_Readable       : constant := 16#01#;
   Segment_Writable       : constant := 16#02#;
   Segment_Executable     : constant := 16#04#;
   Segment_Extensible     : constant := 16#08#;
   Segment_Persistent     : constant := 16#10#;
   Segment_Private_Region : constant := 16#20#;
   Segment_Shared         : constant := 16#40#;

   --  Base, Bound and Limit are virtual page addresses.  The segment's
   --  pages come from the region whose pages have object ids from
   --  Region_Base to Region_Bound, starting Region_Offset pages in.  A
   --  segment without a region has zero for all three.

   type Saved_Segment is
      record
         Base          : Rose.Words.Word_32 := 0;
         Bound         : Rose.Words.Word_32 := 0;
         Limit         : Rose.Words.Word_32 := 0;
         Flags         : Rose.Words.Word_32 := 0;
         Region_Base   : Rose.Words.Word_64 := 0;
         Region_Bound  : Rose.Words.Word_64 := 0;
         Region_Offset : Rose.Words.Word_64 := 0;
      end record
     with Pack, Size => 320;

   type Saved_Segment_Array is
     array (1 .. Max_Saved_Segments) of Saved_Segment
     with Pack, Size => Max_Saved_Segments * 320;

   Mem_Process_Record_Bytes : constant := 32 + Max_Saved_Segments * 40;

   --  State is the memory server's process state: 1 for active, 2 for
   --  faulted.  Index_Directory is the log page of the process's index
   --  directory, or 0 if the log has none of its pages (ADR 0028,
   --  section 2).

   type Mem_Process_Record is
      record
         Magic           : Rose.Words.Word_64 := Mem_Process_Magic;
         Oid             : Rose.Words.Word_64 := 0;
         Mem_Pid         : Rose.Words.Word_32 := 0;
         State           : Rose.Words.Word_32 := 0;
         Segment_Count   : Rose.Words.Word_32 := 0;
         Index_Directory : Rose.Words.Word_32 := 0;
         Segments        : Saved_Segment_Array;
         Reserved        : System.Storage_Elements.Storage_Array
                             (1 .. Rose.Limits.Page_Size
                                  - Mem_Process_Record_Bytes) :=
                               (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  The memory server's pages have no header pages: their tags say
   --  which process and page each is (ADR 0064, section 2). A header
   --  page lists the pages of a batch that the memory server pages out
   --  between checkpoints, for Page_Log.Append_Batch, which tags the
   --  pages from it and doesn't write it.
   --
   --  If the memory server's table header has Mem_Has_Shared_Pages, the
   --  pages of shared segments come after its tables (ADR 0025): one or
   --  more shared header pages, the last with Is_Last_Header_Page, then
   --  the pages that they list as saved, in that order.

   Header_Page_Magic : constant := 16#7E6A_F178_79CB_E048#;

   type Header_Page_Flags is new Rose.Words.Word_32;

   Is_Last_Header_Page : constant Header_Page_Flags := 16#0001#;

   type Page_Reference is
      record
         Process : Rose.Words.Word_16 := 0;
         Page    : Rose.Addresses.Virtual_Page_Address := 0;
      end record
     with Pack, Size => 40;

   Max_Page_References : constant := (Rose.Limits.Page_Size - 16) / 5;

   type Page_Reference_Array is
     array (Rose.Words.Word_32 range 1 .. Max_Page_References)
     of Page_Reference;

   type Header_Page is
      record
         Magic : Rose.Words.Word_64 := Header_Page_Magic;
         Flags : Header_Page_Flags := 0;
         Count : Rose.Words.Word_32 := 0;
         Pages : Page_Reference_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  The index from each page of a process to the log page that holds
   --  its latest copy (ADR 0028, section 2). A process's index directory
   --  is an index page whose entries are the log pages of its index
   --  leaves, and an index leaf is an index page whose entries are the
   --  log pages of 1,024 pages of the process's address space, 4 MiB in
   --  all. An entry of 0 means that the log has no such page: log page 0
   --  is the log's header, so it never holds a page of an entry. A log
   --  page is numbered from 0 within the log partition.
   --
   --  Index pages are never changed in place. An index page's tag names
   --  the process by the memory server's id, and the page by the entry
   --  of the process's directory that names it, or Directory_Slot for the
   --  directory itself (Tag_Index_Page).

   Index_Entries_Per_Page : constant := 1024;

   type Index_Entry_Array is
     array (0 .. Index_Entries_Per_Page - 1) of Rose.Words.Word_32
     with Pack, Size => Index_Entries_Per_Page * 32;

   type Index_Page is
      record
         Entries : Index_Entry_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   Directory_Slot : constant := 16#FFFF#;

   --  A shared header page lists store pages, each saved once however many
   --  processes map it. A saved page's contents follow the header pages.
   --  A released page was written back to its region when nothing mapped
   --  it any more, so the region has its newest contents, and a restore
   --  doesn't use an older entry's copy of it.

   Shared_Header_Magic : constant := 16#5348_4152_4544_5031#;

   Shared_Page_Saved    : constant := 1;
   Shared_Page_Released : constant := 2;

   type Shared_Page_Reference is
      record
         Page  : Rose.Words.Word_64 := 0;
         Flags : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 96;

   Max_Shared_References : constant := (Rose.Limits.Page_Size - 16) / 12;

   type Shared_Reference_Array is
     array (Rose.Words.Word_32 range 1 .. Max_Shared_References)
     of Shared_Page_Reference
     with Pack, Size => Max_Shared_References * 96;

   type Shared_Header_Page is
      record
         Magic : Rose.Words.Word_64 := Shared_Header_Magic;
         Flags : Header_Page_Flags := 0;
         Count : Rose.Words.Word_32 := 0;
         Pages : Shared_Reference_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  The log is divided into segments of Rose.Limits.Segment_Pages
   --  pages (ADR 0064). The first page of a segment is its summary, which
   --  tags each of the segment's other pages with what it holds, so that
   --  cleaning can tell from it which of them may still be live. Every
   --  append carries its page's tag.
   --
   --  A segment holds pages of one entry only. Its tags are in the order
   --  of its pages, and a page that wasn't written has Tag_Unused. A tag
   --  is:
   --
   --  * Tag_Process_Page: a page of a process. Owner is the memory
   --    server's id of the process, and Item its virtual page.
   --  * Tag_Index_Page: an index page (ADR 0028, section 2). Owner is the
   --    process, and Item the slot of its directory that names the page,
   --    or Directory_Slot for the directory itself.
   --  * Tag_Shared_Page: a page of a shared segment (ADR 0025). Item is
   --    its store page.
   --  * Tag_Tables: a page of a checkpoint's tables, or a header page that
   --    counts them. Owner is Tables_Of_Kernel for those appended through
   --    the kernel's log interface, which are the kernel's and the
   --    store's, and Tables_Of_Mem for the memory server's. Item is the
   --    sequence number of the entry. A page of an entry's table map
   --    (Table_Map_Page) has Tables_Of_Map. The log server writes the map,
   --    and the copies it makes at commit of table pages in a segment
   --    being freed, after the entry's other pages (ADR 0064, section
   --    10): they are not counted in the entry's pages, and are read
   --    through the map.
   --  * Tag_Listing: a shared header page, which lists the shared pages
   --    after it, and which were released (ADR 0025): a tag can't say
   --    that a page was released, since no page is written for it.
   --  * Tag_Entry_Header: the entry's header, written at commit. Item is
   --    the entry's sequence number.

   type Log_Tag_Kind is new Rose.Words.Word_32;

   Tag_Unused       : constant Log_Tag_Kind := 0;
   Tag_Process_Page : constant Log_Tag_Kind := 1;
   Tag_Index_Page   : constant Log_Tag_Kind := 2;
   Tag_Shared_Page  : constant Log_Tag_Kind := 3;
   Tag_Tables       : constant Log_Tag_Kind := 4;
   Tag_Listing      : constant Log_Tag_Kind := 5;
   Tag_Entry_Header : constant Log_Tag_Kind := 6;

   Tables_Of_Kernel : constant := 0;
   Tables_Of_Mem    : constant := 1;
   Tables_Of_Map    : constant := 2;

   type Log_Tag is
      record
         Kind  : Log_Tag_Kind := Tag_Unused;
         Owner : Rose.Words.Word_32 := 0;
         Item  : Rose.Words.Word_64 := 0;
      end record
     with Pack, Size => 128;

   Summary_Magic : constant := 16#5345_474D_5355_4D31#;

   Summary_Tags : constant := Rose.Limits.Segment_Pages - 1;

   type Log_Tag_Array is
     array (Rose.Words.Word_32 range 1 .. Summary_Tags) of Log_Tag
     with Pack, Size => Summary_Tags * 128;

   type Summary_Page is
      record
         Magic    : Rose.Words.Word_64 := Summary_Magic;
         Sequence : Rose.Words.Word_64 := 0;
         Tags     : Log_Tag_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;
   --  Sequence is the sequence number of the entry that the segment's
   --  pages belong to. Tags (N) is the tag of the segment's page N, the
   --  summary being page 0.

   --  An entry's header (ADR 0064, section 3), which the log server
   --  writes at commit, as the page after the entry's last. An entry is
   --  a chain of segments: element J of Segments is Segment * 256 +
   --  Count, where Count is how many of the segment's pages after its
   --  summary are the entry's. Previous is the log page of the header of
   --  the entry before, or 0. Page_Count is the number of the entry's
   --  pages, not counting the header. Start_Sequence is the oldest entry
   --  that can be restored once this one is committed (#953). The memory
   --  server reads it to learn which segments an entry wrote.
   --
   --  Version 5 writes a checkpoint's tables only where they changed
   --  (ADR 0064, section 10, #1951). Map_Count is how many of the entry's
   --  pages its table map names, and Page_Count counts them too: the
   --  entry's page N is the one the map names for N, if it names one,
   --  and otherwise the next of the pages in its segments, in order.
   --  After those, its segments hold the copies the log server made at
   --  commit, then the map's pages, which are the last. A version 4
   --  entry has no map, and zero in Map_Count, so the log server reads it
   --  as it is, and 0.6 reads the log that 0.5 wrote (ADR 0031, section
   --  7).

   Log_Format_Version        : constant := 16#0005#;
   Oldest_Log_Format_Version : constant := 16#0004#;
   Log_Entry_Magic    : constant := 16#7E75_3634_A356_8547#;

   Max_Entry_Segments : constant := (Rose.Limits.Page_Size - 64) / 4;

   type Segment_Entry_Array is
     array (1 .. Max_Entry_Segments) of Rose.Words.Word_32
     with Pack, Size => Max_Entry_Segments * 32;

   type Log_Entry_Flags is new Rose.Words.Word_32;

   Is_Active_Entry : constant Log_Entry_Flags := 1;

   type Log_Entry_Header is
      record
         Magic          : Rose.Words.Word_64 := Log_Entry_Magic;
         Version        : Rose.Words.Word_32 := Log_Format_Version;
         Flags          : Log_Entry_Flags := 0;
         Generation     : Rose.Words.Word_64 := 0;
         Sequence       : Rose.Words.Word_64 := 0;
         Previous       : Rose.Words.Word_64 := 0;
         Page_Count     : Rose.Words.Word_64 := 0;
         Start_Sequence : Rose.Words.Word_64 := 0;
         Segment_Count  : Rose.Words.Word_32 := 0;
         Map_Count      : Rose.Words.Word_32 := 0;
         Segments       : Segment_Entry_Array := (others => 0);
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;

   --  An entry's table map (ADR 0064, section 10): for each of the
   --  entry's pages that is a table page written by an earlier entry, or
   --  copied at commit, its index in the entry and where it is. Index
   --  holds the entry's page index, from 1, in its low Map_Index_Bits
   --  bits, and the owner of the tables (Tables_Of_Kernel or
   --  Tables_Of_Mem) above them. The entries are in order of index, and
   --  continue from one map page to the next. Sequence is the entry's.

   Table_Map_Magic      : constant := 16#5441_424C_454D_4150#;
   Map_Entries_Per_Page : constant := (Rose.Limits.Page_Size - 24) / 8;
   Max_Map_Pages        : constant := 4;
   Max_Mapped_Pages     : constant := Max_Map_Pages * Map_Entries_Per_Page;
   Map_Index_Bits       : constant := 24;
   Map_Index_Mask       : constant := 2 ** Map_Index_Bits - 1;

   type Table_Map_Entry is
      record
         Index    : Rose.Words.Word_32 := 0;
         Location : Rose.Words.Word_32 := 0;
      end record
     with Pack, Size => 64;

   type Table_Map_Array is
     array (1 .. Map_Entries_Per_Page) of Table_Map_Entry
     with Pack, Size => Map_Entries_Per_Page * 64;

   type Table_Map_Page is
      record
         Magic    : Rose.Words.Word_64 := Table_Map_Magic;
         Sequence : Rose.Words.Word_64 := 0;
         Count    : Rose.Words.Word_32 := 0;
         Reserved : Rose.Words.Word_32 := 0;
         Entries  : Table_Map_Array;
      end record
     with Pack, Size => Rose.Limits.Page_Size * 8;
   --  Count is how many of Entries are used.

   --  The memory server's table of segment usage (ADR 0064, section 5),
   --  saved after its process records: for each segment of the log, how
   --  many of its pages are live copies of process pages and index pages
   --  that mem wrote, and the sequence number of the latest entry that
   --  wrote to it, or 0 if mem counts it as free. A count can be too
   --  high, never too low: the pages of a process that has gone are not
   --  counted down.

   type Written_Sequence is mod 2 ** 24
     with Size => 24;

   type Segment_Usage is
      record
         Live    : Rose.Words.Word_8 := 0;
         Written : Written_Sequence := 0;
      end record
     with Size => 32;

   for Segment_Usage use
      record
         Live    at 0 range 0 .. 7;
         Written at 0 range 8 .. 31;
      end record;

   Usage_Per_Page : constant := Rose.Limits.Page_Size / 4;

   type Segment_Usage_Page is
     array (1 .. Usage_Per_Page) of Segment_Usage
     with Pack, Size => Rose.Limits.Page_Size * 8;

end Rose.Checkpoints;
