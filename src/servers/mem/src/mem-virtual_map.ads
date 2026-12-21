with System;

with Rose.Addresses;
with Rose.Objects;
with Rose.Words;

package Mem.Virtual_Map is

   procedure Allocate_Page
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean);
   --  A physical page for a process or a restore: a free one, or else one
   --  that Reclaim frees. Then, if fewer than Rose.Limits.Reserve_Low_Pages
   --  are free, free pages until Rose.Limits.Reserve_High_Pages are
   --  (#973). Success is False if there is no page.

   procedure Free_Pages (Wanted : Natural);
   --  Free clean pages of processes, and then cached pages that nothing
   --  maps, and then changed pages, as Reclaim does, until Wanted pages
   --  are free, or there are no more (#973). It writes nothing to the
   --  console.

   procedure Keep_Reserve;
   --  If fewer than Rose.Limits.Reserve_Low_Pages are free, Free_Pages
   --  until Rose.Limits.Reserve_High_Pages are (#973). It writes nothing
   --  to the console.

   procedure Reclaim
     (Physical_Page : out Rose.Addresses.Physical_Page_Address;
      Success       : out Boolean);
   --  Free a page that mem can read again when it is needed: a clean
   --  page of a process (#973), a cached page that nothing maps, a page
   --  of the cache of index pages, or else a batch of changed pages,
   --  paged out to the log (#974).

   procedure Make_Room_For_Change (Success : out Boolean);
   --  If Rose.Limits.Max_Dirty_Pages persistent pages are changed, page
   --  out a batch of them, so that one more page can be changed (#998).
   --  Success is False if none could be paged out: the caller waits for
   --  a checkpoint, or changes the page anyway if it can't wait. It
   --  writes nothing to the console.

   function Changes_Stopped return Boolean;
   --  No more changed pages can be paged out until a checkpoint ends:
   --  the table of changes is full, or the log refused a batch (ADR 0028,
   --  section 6; #974). Only clean pages can be freed.

   type Copied_Page is
      record
         Process  : Process_Id := 0;
         Page     : Rose.Addresses.Virtual_Page_Address := 0;
         Log_Page : Rose.Words.Word_32 := 0;
      end record;

   type Copied_Pages is array (Positive range <>) of Copied_Page;

   function Can_Copy return Boolean;
   --  Copy_Forward can append a batch: the log takes batches, and the
   --  table of changes is less than half full, which leaves room for
   --  paging out (#952).

   procedure Copy_Forward
     (Pages   : Copied_Pages;
      Success : out Boolean);
   --  Append a batch of copies of Pages, at most
   --  Rose.Limits.Page_Out_Batch_Pages, each read from its Log_Page, to
   --  the open entry, and add them to the table of changes, so that the
   --  copies in old entries are no longer needed (#952). Success is
   --  False if the batch wasn't appended: then nothing is added, and
   --  no batch is written until a checkpoint ends.

   procedure End_Checkpoint;
   --  mem's part of a checkpoint is done, or the log has committed it,
   --  so changed pages can be paged out again.

   procedure Start_Checkpoint;
   --  mem is about to write its part of a checkpoint: no batch of changed
   --  pages is written until End_Checkpoint. A fault that mem serves
   --  during the checkpoint can only take a free page, a cached one or a
   --  clean one, since paging out appends to the log in the middle of the
   --  checkpoint's batch, and changes the list of dirty pages that the
   --  checkpoint is going through (ADR 0030, section 7, as amended by
   --  #1336).

   procedure Map (Process       : Rose.Objects.Object_Id;
                  Physical_Page : Rose.Addresses.Physical_Page_Address;
                  Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
                  Readable      : Boolean;
                  Writable      : Boolean;
                  Executable    : Boolean;
                  Persistent    : Boolean);

   procedure Map (Process       : Rose.Objects.Object_Id;
                  Physical_Page : Rose.Addresses.Physical_Page_Address;
                  Virtual_Page  : Rose.Addresses.Virtual_Page_Address;
                  Readable      : Boolean;
                  Writable      : Boolean;
                  Executable    : Boolean;
                  Persistent    : Boolean;
                  Success       : out Boolean);
   --  As Map, but Success is False if the kernel refused the page because
   --  it has too little heap for a page table, and then the page is not in
   --  mem's table either: the caller still has the frame, and the process
   --  faults on the page again when it is next touched (#1540). The other
   --  Map is for pages being restored, when the kernel has heap to spare.

   procedure Remove_All
     (Process : Rose.Objects.Capability_Identifier);

   procedure With_Page
     (Page    : Rose.Addresses.Physical_Page_Address;
      Process : not null access
        procedure (Address : System.Address));

end Mem.Virtual_Map;
