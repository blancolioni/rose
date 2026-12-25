with System.Storage_Elements;

with Rose.Invocation;
with Rose.Limits;
with Rose.Objects;
with Rose.Words;

with Rose.Console_IO;
with Rose.System_Calls.Client;

with Rose.Interfaces.Checkpoints.Checkpointer.Server;
with Rose.Interfaces.Checkpoints.Storage_Checkpoint;
with Rose.Interfaces.Processes.Signalled.Server;

with Rose.Interfaces.Caps.Cap.Client;
with Rose.Interfaces.Processes.Heap.Client;
with Rose.Interfaces.Processes.Heap_Growth.Client;
with Rose.Interfaces.Time.Timer.Client;

package body Checkpoint.Server is

   Timer : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Timeout_Cap           : Rose.Interfaces.Caps.Cap.Client.Cap_Client;
   Has_Timeout           : Boolean := False;
   --  The timer's control cap for the latest timeout, if it hasn't
   --  arrived yet.

   Timer_Signal_Bit      : constant := 8;
   Timer_Signal_Cap      : Rose.Capabilities.Capability :=
                             Rose.Capabilities.Null_Capability;
   --  The signal cap that the timer invokes when it is time for a
   --  checkpoint (#1073).
   Enter_Checkpoint_Cap  : Rose.Capabilities.Capability;
   Leave_Checkpoint_Cap  : Rose.Capabilities.Capability;
   Memory_Checkpoint_Cap : Rose.Capabilities.Capability;
   Append_Log_Cap        : Rose.Capabilities.Capability;
   Store_Checkpoint_Cap  : Rose.Capabilities.Capability;
   Hold_Cap              : Rose.Capabilities.Capability;
   Last_Entry_Cap        : Rose.Capabilities.Capability;

   Heap       : Rose.Interfaces.Processes.Heap.Client.Heap_Client;
   Growth     : Rose.Interfaces.Processes.Heap_Growth.Client
                  .Heap_Growth_Client;
   Table_Page : Rose.Words.Word := 0;
   --  The kernel writes the snapshot of its tables into the server's
   --  heap when the checkpoint starts, from its first page, Table_Page.
   --  The heap has Ready_Pages, which the memory server maps as soon as
   --  the heap grows (Heap_Growth.Map_Heap), so that the server never
   --  faults on them (#1161). A fault could wait for a checkpoint: with
   --  no free page, the memory server holds it until one, and this
   --  server is the one that would take it. Until #1511 the tables were
   --  in .bss, which had room for five pages for each process up to
   --  Max_Processes.

   function Table_Address (Page : Positive) return System.Address;
   --  The address of page Page of the kernel's tables.

   function Grow_Tables (Pages : Natural) return Boolean;
   --  Grow the heap to at least Pages pages for the kernel's tables,
   --  mapped, and set Ready_Pages to the pages that it has. False if the
   --  memory server couldn't map them all.

   First_Ready_Pages : constant := 64;
   --  The pages offered at the first checkpoint: about 18 processes'
   --  tables take 40 pages.

   Grow_Slack : constant := 16;
   --  The pages added beyond what the kernel says it needs, besides a
   --  quarter, so that a few more processes don't make it ask again.

   function With_Margin (Pages : Natural) return Natural
   is (Pages + Pages / 4 + Grow_Slack);
   --  The pages to grow to for tables of Pages pages, so that more
   --  processes don't make the kernel ask again soon.

   Max_Enter_Attempts : constant := 100;
   --  How many times Enter_Checkpoint waits for the memory server to be
   --  in none of its operations before the checkpoint is skipped
   --  (#1174).

   Ready_Pages : Natural := 0;
   --  The pages of the heap offered to the kernel, First_Ready_Pages
   --  once the server has started, which grow when the kernel says that
   --  its tables don't fit.

   procedure On_Signal
     (Id   : Rose.Objects.Capability_Identifier;
      Bits : Rose.Words.Word_32);
   --  Signalled.Signal: the timer's bit means that it is time for a
   --  checkpoint.

   function Take_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
      return Natural;
   --  Checkpointer.Take_Checkpoint (#413).

   procedure Request_Checkpoint
     (Id : Rose.Objects.Capability_Identifier);
   --  Checkpointer.Request_Checkpoint, which the memory server sends
   --  without waiting (ADR 0028, section 6).

   function Checkpoint (Wait_For_Commit : Boolean) return Boolean;
   --  Take a checkpoint, and set the timer for the next one. False if the
   --  kernel could not take its snapshot and there is none. If
   --  Wait_For_Commit, also False if the log didn't commit the entry
   --  (#984).

   procedure Set_Timer;
   --  Ask the timer for a timeout in 30 seconds, after every checkpoint
   --  however it was started. The timeout set before is destroyed. If
   --  the timer refuses, a console line says so, and there is no
   --  timeout until a checkpoint is requested (#2108). The timer keeps a
   --  place in its queue for this server's cap, so it should never
   --  refuse. The
   --  timer signals Timer_Signal_Bit, so a timeout that comes while the
   --  server is in a call arrives at its next receive (#1073). One that
   --  came during a checkpoint, before this destroyed it, still
   --  arrives, and starts another checkpoint at once: that is rare, and
   --  does no harm.

   function Last_Entry return Rose.Words.Word_64;
   --  The log's last committed entry, or 0 if there is none.

   function Enter_Checkpoint (Page_Count : out Natural) return Boolean;
   --  Enter checkpoint mode, with the kernel's tables in Kernel_Tables.
   --  False if the kernel could not take the snapshot, in which case
   --  checkpoint mode was not entered.

   procedure Leave_Checkpoint;

   procedure Append_Kernel_Tables (Page_Count : Natural);
   --  Append the first Page_Count pages of Kernel_Tables to the log.

   procedure Execute_Checkpoint;

   procedure Store_Checkpoint;
   --  Have the storage server append its region table to the log.

   procedure Hold_Store;
   --  Hold the calls to the store until the checkpoint ends, but for
   --  Store_Checkpoint and mem's own calls, so that no region is made or
   --  destroyed between the store's part and mem's (#1061). Without
   --  the hold, a launch could reserve a region after the store saved
   --  its table, and add the segment to mem before mem saved its own.

   --------------------------
   -- Append_Kernel_Tables --
   --------------------------

   procedure Append_Kernel_Tables (Page_Count : Natural) is
   begin
      for Page in 1 .. Page_Count loop
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Append_Log_Cap);
            Rose.System_Calls.Send_Buffer
              (Params, Rose.Limits.Page_Size, Table_Address (Page), False);
            Rose.System_Calls.Invoke_Capability (Params);
         end;
      end loop;
   end Append_Kernel_Tables;

   ----------------
   -- Checkpoint --
   ----------------

   function Checkpoint (Wait_For_Commit : Boolean) return Boolean is
      use type Rose.Words.Word_64;
      Page_Count : Natural;
      Committed  : constant Rose.Words.Word_64 :=
                     (if Wait_For_Commit then Last_Entry else 0);
      Result     : Boolean;
   begin

      --  The kernel's tables come first in the log entry, then the
      --  storage server's region table, then the memory server's tables
      --  and pages.  Without the kernel's tables the entry would be
      --  no use for a restore, so if the kernel can't take its snapshot
      --  there is no checkpoint this time, and the memory server keeps
      --  its dirty pages for the next one.

      if Enter_Checkpoint (Page_Count) then
         Append_Kernel_Tables (Page_Count);

         --  Only now: the log, which the kernel's tables have just been
         --  appended to, has finished telling the store of the last
         --  commit, so it does not wait on the hold.

         Hold_Store;
         Store_Checkpoint;
         Execute_Checkpoint;
         Leave_Checkpoint;

         --  Leaving checkpoint mode tells the log to commit, without
         --  waiting for it. The kernel gives the log that notice before
         --  any caller (#1013), so the log answers this call only after
         --  the commit. A commit that fails leaves the last entry where
         --  it was, and the log has said why (#984).

         --  Only a caller of Take_Checkpoint waits for this. Meanwhile
         --  the server is in a call, and the memory server's sends,
         --  which don't wait, are refused. The timer's signal waits
         --  for the next receive (#1073).

         Result := not Wait_For_Commit or else Last_Entry /= Committed;

         --  Now, while the pages that the checkpoint saved are clean and
         --  can be dropped, the tables grow for more processes, so that
         --  they need not grow at the next checkpoint, when memory may be
         --  full of changed pages (#1161). If they can't, the next
         --  checkpoint tries again.

         declare
            Grown : constant Boolean :=
                      Grow_Tables (With_Margin (Page_Count))
              with Unreferenced;
         begin
            null;
         end;
      else
         Rose.Console_IO.Put_Line
           ("checkpoint: kernel tables not saved; skipping checkpoint");
         Result := False;
      end if;

      Set_Timer;
      return Result;
   end Checkpoint;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      function Get_Cap (Index : Positive) return Rose.Capabilities.Capability
      is (Rose.System_Calls.Client.Get_Capability
          (Get_Cap_From_Set, (1 => Rose.Words.Word (Index))));

      Console_Cap : constant Rose.Capabilities.Capability := Get_Cap (1);
      Timer_Cap   : constant Rose.Capabilities.Capability := Get_Cap (2);
      Set_Checkpointer_Cap : constant Rose.Capabilities.Capability :=
                               Get_Cap (13);
   begin

      Enter_Checkpoint_Cap := Get_Cap (3);
      Leave_Checkpoint_Cap := Get_Cap (4);
      Memory_Checkpoint_Cap := Get_Cap (5);
      Append_Log_Cap := Get_Cap (6);
      Store_Checkpoint_Cap := Get_Cap (7);
      Hold_Cap := Get_Cap (8);
      Last_Entry_Cap := Get_Cap (9);

      Rose.Console_IO.Open (Console_Cap);
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Get_Cap (10));
      Timer_Signal_Cap :=
        Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);

      --  The heap starts empty, where the kernel's tables go (#1511).

      Rose.Interfaces.Processes.Heap.Client.Open (Heap, Get_Cap (11));
      Rose.Interfaces.Processes.Heap_Growth.Client.Open
        (Growth, Get_Cap (12));
      Table_Page := Rose.Interfaces.Processes.Heap.Client.Current_Bound (Heap);
      if not Grow_Tables (First_Ready_Pages) then
         Rose.Console_IO.Put_Line
           ("checkpoint: no heap for the kernel's tables");
      end if;

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Rose.Interfaces.Time.Timer.Client.Open_Cap_Set
        (Client    => Timer,
         Set_Timer => Timer_Cap);

      Rose.Interfaces.Processes.Signalled.Server.Create_Server
        (Server_Context => Server_Context,
         Signal         => On_Signal'Access);
      Rose.Interfaces.Checkpoints.Checkpointer.Server.Attach_Interface
        (Server_Context     => Server_Context,
         Take_Checkpoint    => Take_Checkpoint'Access,
         Request_Checkpoint => Request_Checkpoint'Access);

      --  Mem keeps this cap, to ask for a checkpoint: from the start of
      --  the boot, and not only from the first checkpoint, so that its
      --  limit of changed pages holds before then too (#2122).

      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Set_Checkpointer_Cap);
         Rose.System_Calls.Send_Cap
           (Params,
            Rose.Interfaces.Checkpoints.Checkpointer.Server
              .Get_Request_Checkpoint_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end;
      Rose.System_Calls.Delete_Cap (Set_Checkpointer_Cap);

      Set_Timer;

   end Create_Server;

   ----------------------
   -- Enter_Checkpoint --
   ----------------------

   function Enter_Checkpoint (Page_Count : out Natural) return Boolean is

      function Try (Needed : out Natural) return Boolean;
      --  Offer the kernel the Ready_Pages of the heap. True if
      --  it entered checkpoint mode; Needed is then the pages its tables
      --  took, and otherwise the pages they need, which is more than
      --  Ready_Pages if they didn't fit.

      ---------
      -- Try --
      ---------

      function Try (Needed : out Natural) return Boolean is
         use type Rose.Invocation.Invocation_Error;
         Params : aliased Rose.Invocation.Invocation_Record;
         Length : constant System.Storage_Elements.Storage_Count :=
                    System.Storage_Elements.Storage_Count
                      (Ready_Pages * Rose.Limits.Page_Size);
      begin
         --  The kernel waits until the memory server is in none of its
         --  operations, and then says to ask again (#1174). Each wait
         --  ends when it next receives, so a few are enough.

         for Attempt in 1 .. Max_Enter_Attempts loop

            --  The kernel writes into the heap directly, so every page
            --  that it is offered must be mapped and writable first:
            --  Map_Heap mapped them when the heap grew (#1161).

            Rose.System_Calls.Initialize_Send
              (Params, Enter_Checkpoint_Cap);
            Rose.System_Calls.Send_Buffer
              (Params, Length, Table_Address (1), True);
            Params.Control.Flags (Rose.Invocation.Recv_Words) := True;
            Params.Control.Last_Recv_Word := 0;
            Rose.System_Calls.Invoke_Capability (Params);

            exit when not Params.Control.Flags (Rose.Invocation.Error)
              or else Params.Control.Error
                /= Rose.Invocation.Request_Would_Block;

            if Attempt = Max_Enter_Attempts then
               Rose.Console_IO.Put_Line
                 ("checkpoint: the memory server stayed busy");
               Needed := 0;
               return False;
            end if;
         end loop;

         Needed := Natural (Params.Data (0));
         return not Params.Control.Flags (Rose.Invocation.Error);
      end Try;

   begin
      if Ready_Pages = 0 and then not Grow_Tables (First_Ready_Pages) then
         Page_Count := 0;
         return False;
      end if;

      if Try (Page_Count) then
         return True;
      end if;

      --  The kernel says how many pages its tables need, and the heap
      --  can grow for them once, before checkpoint mode. The memory
      --  server maps the new pages, or says that it can't, and then
      --  there is no checkpoint this time (#913, #1511, #1161).

      if Page_Count <= Ready_Pages then
         Page_Count := 0;
         return False;
      end if;

      if not Grow_Tables (With_Margin (Page_Count)) then
         Rose.Console_IO.Put ("checkpoint: the heap can't grow to ");
         Rose.Console_IO.Put (With_Margin (Page_Count));
         Rose.Console_IO.Put_Line (" pages for the kernel's tables");
         Page_Count := 0;
         return False;
      end if;

      Rose.Console_IO.Put ("checkpoint: kernel tables now have ");
      Rose.Console_IO.Put (Integer (Ready_Pages));
      Rose.Console_IO.Put_Line (" pages");

      if Try (Page_Count) then
         return True;
      end if;

      Page_Count := 0;
      return False;
   end Enter_Checkpoint;

   ------------------------
   -- Execute_Checkpoint --
   ------------------------

   procedure Execute_Checkpoint is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      --  The memory server appends to the log through its own Page_Log,
      --  and keeps this cap, to ask for a checkpoint when its table of
      --  changes fills (ADR 0028, section 6).
      Rose.System_Calls.Initialize_Send (Params, Memory_Checkpoint_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Interfaces.Checkpoints.Checkpointer.Server
           .Get_Request_Checkpoint_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Execute_Checkpoint;

   -----------------
   -- Grow_Tables --
   -----------------

   function Grow_Tables (Pages : Natural) return Boolean is
      use Rose.Interfaces.Processes.Heap_Growth.Client;
      use type Rose.Words.Word;
      New_Bound : constant Rose.Words.Word :=
                    Table_Page + Rose.Words.Word (Pages);
      Bound     : Rose.Words.Word;
   begin
      if Pages <= Ready_Pages then
         return True;
      end if;

      --  The memory server maps pages until it reaches New_Bound, or
      --  one can't be mapped, and says where it stopped. The pages that
      --  it mapped are kept, for the next try.

      Bound := Map_Heap (Growth, New_Bound);
      if Has_Error or else Bound <= Table_Page then
         return False;
      end if;

      Ready_Pages := Natural'Max (Ready_Pages, Natural (Bound - Table_Page));
      return Bound >= New_Bound;
   end Grow_Tables;

   ----------------
   -- Hold_Store --
   ----------------

   procedure Hold_Store is
      Params : aliased Rose.Invocation.Invocation_Record;
      Except : constant Rose.Objects.Endpoint_Id :=
                 Rose.Interfaces.Checkpoints.Storage_Checkpoint
                   .Checkpoint_Endpoint;
   begin
      --  The store is named by its Checkpoint endpoint, which is the
      --  endpoint that gets through, and mem by the cap of its own
      --  checkpoint endpoint. If the hold is refused, the checkpoint
      --  goes on without it, as before.

      Rose.System_Calls.Initialize_Send (Params, Hold_Cap);
      Rose.System_Calls.Send_Cap (Params, Store_Checkpoint_Cap);
      Rose.System_Calls.Send_Cap (Params, Memory_Checkpoint_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word_64 (Except));
      Rose.System_Calls.Invoke_Capability (Params);
   end Hold_Store;

   ----------------
   -- Last_Entry --
   ----------------

   function Last_Entry return Rose.Words.Word_64 is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Last_Entry_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         return 0;
      end if;
      return Rose.System_Calls.Get_Word_64 (Params, 0);
   end Last_Entry;

   ----------------------
   -- Leave_Checkpoint --
   ----------------------

   procedure Leave_Checkpoint is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Leave_Checkpoint_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Leave_Checkpoint;

   ---------------
   -- On_Signal --
   ---------------

   procedure On_Signal
     (Id   : Rose.Objects.Capability_Identifier;
      Bits : Rose.Words.Word_32)
   is
      pragma Unreferenced (Id);
      use type Rose.Words.Word_32;
      Taken : Boolean with Unreferenced;
   begin
      if (Bits and 2 ** Timer_Signal_Bit) = 0 or else not Has_Timeout then
         return;
      end if;

      Rose.Interfaces.Caps.Cap.Client.Close (Timeout_Cap);
      Has_Timeout := False;

      Taken := Checkpoint (Wait_For_Commit => False);
   end On_Signal;

   ------------------------
   -- Request_Checkpoint --
   ------------------------

   procedure Request_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
   is
      pragma Unreferenced (Id);
      Taken : Boolean with Unreferenced;
   begin
      --  There's no reply: the memory server didn't wait for one.
      Taken := Checkpoint (Wait_For_Commit => False);
   end Request_Checkpoint;

   ---------------
   -- Set_Timer --
   ---------------

   procedure Set_Timer is
   begin
      if Has_Timeout then
         Rose.Interfaces.Caps.Cap.Client.Destroy (Timeout_Cap);
         Rose.Interfaces.Caps.Cap.Client.Close (Timeout_Cap);
      end if;

      Has_Timeout := False;

      Timeout_Cap :=
        Rose.Interfaces.Time.Timer.Client.Set_Timer
          (Item         => Timer,
           Milliseconds => 30_000,
           Cap          => Timer_Signal_Cap);

      --  A boot client doesn't raise when its call fails, and the cap
      --  it returns is then not a timer's.

      if Rose.Interfaces.Time.Timer.Client.Has_Error then
         Rose.Console_IO.Put_Line
           ("checkpoint: the timer refused the next checkpoint's timeout;"
            & " no more checkpoints until one is requested");
      else
         Has_Timeout := True;
      end if;
   end Set_Timer;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Console_IO.Put_Line ("checkpoint: starting server");
      Rose.Server.Start_Server (Server_Context);
   end Start_Server;

   ----------------------
   -- Store_Checkpoint --
   ----------------------

   procedure Store_Checkpoint is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Store_Checkpoint_Cap);
      Rose.System_Calls.Send_Cap (Params, Append_Log_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Store_Checkpoint;

   -------------------
   -- Table_Address --
   -------------------

   function Table_Address (Page : Positive) return System.Address is
      use System.Storage_Elements;
   begin
      return To_Address
        (Integer_Address (Table_Page) * Rose.Limits.Page_Size
         + Integer_Address (Page - 1) * Rose.Limits.Page_Size);
   end Table_Address;

   ---------------------
   -- Take_Checkpoint --
   ---------------------

   function Take_Checkpoint
     (Id : Rose.Objects.Capability_Identifier)
      return Natural
   is
      pragma Unreferenced (Id);
   begin
      return (if Checkpoint (Wait_For_Commit => True) then 1 else 0);
   end Take_Checkpoint;

end Checkpoint.Server;
