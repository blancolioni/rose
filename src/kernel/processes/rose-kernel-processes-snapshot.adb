with Rose.Arch.Interrupt_Table;
with Rose.Boot.Console;
with Rose.Checkpoints;
with Rose.Interface_Level;
with Rose.Interfaces.Processes.Restorable;
with Rose.Interfaces.Processes.Signalled;
with Rose.Limits;
with Rose.Signals;

with Rose.Kernel.Accounts;
with Rose.Kernel.Cap_Tables;
with Rose.Kernel.Derivations;
with Rose.Kernel.Heap;
with Rose.Kernel.Interrupts;
with Rose.Kernel.Page_Table;
with Rose.Kernel.Processes.Debug;
with Rose.Kernel.Processes.Queue;

package body Rose.Kernel.Processes.Snapshot is

   pragma Compile_Time_Error
     (Rose.Kernel.Arch.Stack_Frame'Size / 8
        > Rose.Checkpoints.Saved_Register_Bytes,
      "a process record has no room for the registers");

   pragma Compile_Time_Error
     (Max_Shared_Pages > Rose.Checkpoints.Max_Saved_Shared,
      "a checkpoint can't save every shared slot (#1910)");

   pragma Compile_Time_Error
     (Rose.Kernel.Limits.Max_Open_Calls
        /= Rose.Checkpoints.Max_Saved_Open_Calls
      or else Rose.Invocation.Invocation_Record'Size / 8
        /= Rose.Checkpoints.Saved_Invocation_Bytes,
      "a checkpoint can't save every open call (#1068)");

   use System.Storage_Elements;
   use Rose.Words;

   Page_Bytes : constant := Rose.Limits.Page_Size;

   Records_Held : Boolean := False;
   --  The derivation records have been restored, and each has a slot that
   --  Release_Restore_Holds has not dropped.

   Boot_Endpoint_Pages : array (1 .. Rose.Checkpoints.Max_Boot_Endpoint_Pages)
     of Rose.Addresses.Physical_Page_Address;
   Boot_Endpoint_Page_Count : Natural := 0;
   Boot_Endpoint_Count      : Natural := 0;
   Boot_Endpoints_Kept      : Boolean := False;
   --  The boot servers' endpoints that Restore_Boot_Endpoints keeps in
   --  heap pages, until the first restored process resumes (ADR 0080).

   Boot_Caps_Restored : Natural := 0;
   Boot_Caps_Moved    : Natural := 0;
   Boot_Caps_Deleted  : Natural := 0;
   --  The restored caps to boot servers, those that went to another
   --  index, and those not restored, since the server no longer has
   --  their endpoint.

   function Saved_Boot_Endpoint
     (Oid   : Rose.Objects.Object_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Objects.Endpoint_Id;
   --  The endpoint id that the boot server Oid had at Index when the
   --  checkpoint was taken, or the null id if it had none.

   procedure Map_Boot_Endpoint
     (Pid    : Process_Id;
      Layout : in out Rose.Capabilities.Layout.Capability_Layout;
      Keep   : out Boolean);
   --  If Layout is an endpoint cap of the restored process Pid to a boot
   --  server, and the boot servers' endpoints were kept, give it the
   --  index at which the server has its endpoint now. Keep is False if
   --  the server isn't running or no longer has the endpoint: the cap is
   --  then not restored, so that a call through it fails instead of
   --  reaching another endpoint.

   procedure Release_Boot_Endpoints;
   --  Every process has been restored: log the counts, and free the
   --  pages of the boot servers' endpoints. It does nothing if none were
   --  kept.

   function Is_Boot_Server (P : Kernel_Process_Entry) return Boolean
   is (P.State not in Available | Killed and then P.Flags (Boot_Module));
   --  A boot module that is running, whose endpoints a checkpoint saves
   --  (ADR 0080).

   function Is_Saved (P : Kernel_Process_Entry) return Boolean
   is (P.State not in Available | Starting | Killed
       and then P.Flags (Persistent));
   --  A Starting process is still being built by the server that launches
   --  it, which is not saved, and has no entry point yet (#543). A Killed
   --  one is waiting for mem to end it (#703). Neither can be restored.

   function Active_Cap_Count (P : Kernel_Process_Entry) return Natural;

   --  The callers that were waiting for a restored process to receive
   --  when the checkpoint was taken, from the waiting lists saved with
   --  the processes. Their calls were never delivered (#519).

   Max_Undelivered : constant := 64;

   Undelivered          : array (1 .. Max_Undelivered)
     of Rose.Objects.Object_Id;
   Undelivered_Count    : Natural := 0;
   Undelivered_Overflow : Boolean := False;

   function Is_Undelivered (Oid : Rose.Objects.Object_Id) return Boolean;

   --  The shared slots that the restored processes had, as servers: the
   --  slot's page, and the caller whose buffer was mapped there. A caller
   --  that goes on waiting has its buffer mapped there again.

   Max_Restored_Shares : constant := 64;

   type Restored_Share is
      record
         Server : Rose.Objects.Object_Id;
         Page   : Rose.Addresses.Virtual_Page_Address;
         Caller : Rose.Objects.Object_Id;
         Call   : Rose.Objects.Call_Number;
      end record;

   Restored_Shares     : array (1 .. Max_Restored_Shares) of Restored_Share;
   Restored_Share_Count : Natural := 0;

   procedure Restore_Shared_Buffer
     (Caller   : Process_Id;
      Server   : Process_Id;
      Call     : Rose.Objects.Call_Number;
      First    : Rose.Addresses.Virtual_Page_Address;
      Count    : Natural;
      Writable : Boolean;
      Success  : out Boolean);
   --  Map the Count pages of Caller's buffer from First, which Caller
   --  lent for its call Call, into the slots of Server that it had at the
   --  checkpoint. Success is False, and nothing is mapped, if they aren't
   --  known, or a page of the buffer isn't mapped in Caller. A slot of a
   --  checkpoint before version 18 has call number zero, and is taken to
   --  be for any call.

   function Is_Saved_Open_Call (Call : Open_Call_Record) return Boolean
   is (Call.State in Open | Replied);
   --  An open call that the process is still sending isn't saved: the
   --  process is blocked in it, and makes it again after a restore.

   function Has_Saved_Open_Calls (P : Kernel_Process_Entry) return Boolean
   is (for some Call of P.Open_Calls => Is_Saved_Open_Call (Call));

   function Open_Call_Page_Count (P : Kernel_Process_Entry) return Natural
   is (if Has_Saved_Open_Calls (P) then 1 else 0);

   function Member_Page_Count (P : Kernel_Process_Entry) return Natural
   is (if P.Member_Page /= 0 then 1 else 0);
   --  1 if P has declared members, whose page a checkpoint saves after its
   --  open-call page (ADR 0075).

   procedure Save_Open_Calls
     (P    : Kernel_Process_Entry;
      Page : System.Address);
   --  Write the open calls of P into the open-call page at Page.

   procedure Resume_Open_Calls (Pid : Process_Id);
   --  Decide what happens to each open call of the restored process Pid
   --  that a receiver had taken and not answered (#1068). It goes on if
   --  a restored process holds its reply cap, and the buffer that it
   --  lent, if any, can be mapped there again. Otherwise it ends with
   --  Restarted, held as its reply: its receiver was a boot module or
   --  the kernel, or wasn't restored, so no reply can come. It isn't
   --  made again, since the process went on after making it.

   function Called_Server (Pid : Process_Id) return Process_Id;
   --  The process that Pid's current invocation was sent to, or
   --  Null_Process_Id if it wasn't sent to a process's endpoint.

   function Holds_Reply_Cap
     (Pid    : Process_Id;
      Caller : Rose.Objects.Object_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean;
   --  True if Pid has a reply cap for Caller's call Number. A reply cap
   --  for an earlier call doesn't count: its reply would be dropped
   --  (#1076).

   procedure Delete_Reply_Caps
     (Pid    : Process_Id;
      Caller : Rose.Objects.Object_Id;
      Number : Rose.Objects.Call_Number);
   --  Delete the reply cap that Pid has for Caller's call Number. One for
   --  an earlier call is kept: its reply is dropped, and the server may
   --  still answer through it.

   procedure Delete_Orphan_Reply_Caps (Pid : Process_Id);
   --  Delete the reply caps that Pid has for callers that weren't
   --  restored, such as transient processes (#524), and keep the first
   --  of them for Pid's restore notice. A call that Pid deferred for such
   --  a caller would otherwise be answered into a buffer slot that
   --  nothing maps any more (#1114). Every process must have been
   --  restored, so that a caller that is missing now is gone.

   procedure Resume_Blocked_Call
     (Pid     : Process_Id;
      Waiting : out Boolean);
   --  Decide what happens to the call that the restored process Pid was
   --  blocked in: Waiting is True if it goes on waiting for the reply,
   --  and False if it makes the call again.

   function Cap_Page_Count (Cap_Count : Natural) return Natural
   is ((Cap_Count + Rose.Checkpoints.Caps_Per_Page - 1)
       / Rose.Checkpoints.Caps_Per_Page);

   procedure Save_Caps
     (P     : Kernel_Process_Entry;
      Pages : System.Address);
   --  Write the active caps of P into the cap pages that start at Pages.

   procedure Save_Process
     (P       : Kernel_Process_Entry;
      Item    : in out Rose.Checkpoints.Process_Record;
      Success : out Boolean);

   ----------------------
   -- Active_Cap_Count --
   ----------------------

   function Active_Cap_Count (P : Kernel_Process_Entry) return Natural is
      Count : Natural := 0;
   begin
      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Active_Cap_Count;

   -------------------
   -- Called_Server --
   -------------------

   function Called_Server (Pid : Process_Id) return Process_Id is
      use Rose.Capabilities.Layout;
      P   : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Cap : constant Rose.Capabilities.Capability := P.Current_Params.Cap;
   begin
      if not Cap_Tables.Is_Active (P.Caps, Cap) then
         return Null_Process_Id;
      end if;

      declare
         Layout : constant Capability_Layout := Cap_Layout (Pid, Cap);
      begin
         if Layout.Header.Cap_Type = Endpoint_Cap
           and then Rose.Objects.Is_Process_Object_Id (Object_Of (Layout))
         then
            return To_Process_Id (Object_Of (Layout));
         else
            return Null_Process_Id;
         end if;
      end;
   end Called_Server;

   ------------------------------
   -- Delete_Orphan_Reply_Caps --
   ------------------------------

   procedure Delete_Orphan_Reply_Caps (Pid : Process_Id) is
      use Rose.Capabilities.Layout;
      P       : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Deleted : Natural := 0;
   begin
      P.Orphan_Reply_Count := 0;

      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            declare
               Layout : constant Capability_Layout := Cap_Layout (Pid, Cap);
            begin
               if Layout.Header.Cap_Type = Reply_Cap
                 and then To_Process_Id (Object_Of (Layout)) = Null_Process_Id
               then
                  Delete_Cap (Pid, Cap);
                  Deleted := Deleted + 1;
                  if P.Orphan_Reply_Count < Max_Orphan_Replies then
                     P.Orphan_Reply_Count := P.Orphan_Reply_Count + 1;
                     P.Orphan_Replies (P.Orphan_Reply_Count) := Cap;
                  end if;
               end if;
            end;
         end if;
      end loop;

      if Deleted > 0 then
         Debug.Put (Pid);
         Rose.Boot.Console.Put (": restore: deleted ");
         Rose.Boot.Console.Put (Rose.Words.Word_32 (Deleted));
         Rose.Boot.Console.Put_Line
           (" reply caps for callers that weren't restored");
      end if;

      --  A deferred call past the ones the Restored signal names stays,
      --  and would be answered into an unmapped slot: say so.

      if Deleted > P.Orphan_Reply_Count then
         Debug.Put (Pid);
         Rose.Boot.Console.Put_Line
           (": restore: too many to name with the Restored signal");
      end if;
   end Delete_Orphan_Reply_Caps;

   -----------------------
   -- Delete_Reply_Caps --
   -----------------------

   procedure Delete_Reply_Caps
     (Pid    : Process_Id;
      Caller : Rose.Objects.Object_Id;
      Number : Rose.Objects.Call_Number)
   is
      use Rose.Capabilities.Layout;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Call_Number;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            declare
               Layout : constant Capability_Layout := Cap_Layout (Pid, Cap);
            begin
               if Layout.Header.Cap_Type = Reply_Cap
                 and then Object_Of (Layout) = Caller
                 and then Call_Of (Layout) = Number
               then
                  Delete_Cap (Pid, Cap);
               end if;
            end;
         end if;
      end loop;
   end Delete_Reply_Caps;

   ---------------------
   -- Holds_Reply_Cap --
   ---------------------

   function Holds_Reply_Cap
     (Pid    : Process_Id;
      Caller : Rose.Objects.Object_Id;
      Number : Rose.Objects.Call_Number)
      return Boolean
   is
      use Rose.Capabilities.Layout;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Call_Number;
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            declare
               Layout : constant Capability_Layout := Cap_Layout (Pid, Cap);
            begin
               if Layout.Header.Cap_Type = Reply_Cap
                 and then Object_Of (Layout) = Caller
                 and then Call_Of (Layout) = Number
               then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Holds_Reply_Cap;

   --------------------
   -- Is_Undelivered --
   --------------------

   function Is_Undelivered (Oid : Rose.Objects.Object_Id) return Boolean is
      use type Rose.Objects.Object_Id;
   begin
      for I in 1 .. Undelivered_Count loop
         if Undelivered (I) = Oid then
            return True;
         end if;
      end loop;
      return False;
   end Is_Undelivered;

   -----------------------
   -- Map_Boot_Endpoint --
   -----------------------

   procedure Map_Boot_Endpoint
     (Pid    : Process_Id;
      Layout : in out Rose.Capabilities.Layout.Capability_Layout;
      Keep   : out Boolean)
   is
      use Rose.Capabilities.Layout;
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      Oid : constant Rose.Objects.Object_Id := Object_Of (Layout);
   begin
      Keep := True;

      if not Boot_Endpoints_Kept
        or else Layout.Header.Cap_Type /= Endpoint_Cap
        or else Oid not in Rose.Objects.Boot_Process_Object_Id
      then
         return;
      end if;

      Boot_Caps_Restored := Boot_Caps_Restored + 1;

      declare
         Endpoint : constant Rose.Objects.Endpoint_Id :=
                      Saved_Boot_Endpoint (Oid, Layout.Header.Endpoint);
         Server   : constant Process_Id := To_Process_Id (Oid);
         Index    : constant Rose.Objects.Endpoint_Index :=
                      (if Endpoint = Rose.Objects.Null_Endpoint_Id
                       or else Server = Null_Process_Id
                       then 0
                       else Find_Endpoint (Server, Endpoint));
      begin
         if Index = 0 then
            Keep := False;
            Boot_Caps_Deleted := Boot_Caps_Deleted + 1;
            Debug.Put (Pid);
            Rose.Boot.Console.Put (": restore: deleted a cap to boot server ");
            Rose.Boot.Console.Put (Natural (Oid));
            if Endpoint = Rose.Objects.Null_Endpoint_Id then
               Rose.Boot.Console.Put (", which had no endpoint at index ");
               Rose.Boot.Console.Put (Natural (Layout.Header.Endpoint));
            else
               Rose.Boot.Console.Put (", which no longer has endpoint ");
               Rose.Boot.Console.Put (Rose.Words.Word_64 (Endpoint));
            end if;
            Rose.Boot.Console.New_Line;
         elsif Index /= Layout.Header.Endpoint then
            Layout.Header.Endpoint := Index;
            Boot_Caps_Moved := Boot_Caps_Moved + 1;
         end if;
      end;
   end Map_Boot_Endpoint;

   ----------------------------
   -- Release_Boot_Endpoints --
   ----------------------------

   procedure Release_Boot_Endpoints is
   begin
      if not Boot_Endpoints_Kept then
         return;
      end if;

      Boot_Endpoints_Kept := False;

      for I in 1 .. Boot_Endpoint_Page_Count loop
         Rose.Kernel.Heap.Free_Page (Boot_Endpoint_Pages (I));
      end loop;
      Boot_Endpoint_Page_Count := 0;
      Boot_Endpoint_Count := 0;

      Rose.Boot.Console.Put ("kernel: restored caps to boot servers: ");
      Rose.Boot.Console.Put (Boot_Caps_Restored);
      Rose.Boot.Console.Put ("; moved ");
      Rose.Boot.Console.Put (Boot_Caps_Moved);
      Rose.Boot.Console.Put ("; deleted ");
      Rose.Boot.Console.Put (Boot_Caps_Deleted);
      Rose.Boot.Console.New_Line;
   end Release_Boot_Endpoints;

   ---------------------------
   -- Release_Restore_Holds --
   ---------------------------

   procedure Release_Restore_Holds is
      use Rose.Kernel.Derivations;
      Restored : Natural := 0;
      Used     : Natural := 0;
   begin
      if not Records_Held then
         return;
      end if;

      Records_Held := False;

      for Id in 1 .. Max_Records loop
         if Is_Used (Derivation_Records, Record_Id (Id)) then
            Restored := Restored + 1;
         end if;
      end loop;

      for Id in 1 .. Max_Records loop
         if Is_Used (Derivation_Records, Record_Id (Id))
           and then Slots (Derivation_Records, Record_Id (Id)) > 0
         then
            Remove_Slot (Derivation_Records, Record_Id (Id));
         end if;
      end loop;

      for Id in 1 .. Max_Records loop
         if Is_Used (Derivation_Records, Record_Id (Id)) then
            Used := Used + 1;
         end if;
      end loop;

      Rose.Boot.Console.Put ("kernel: derivation records restored: ");
      Rose.Boot.Console.Put (Restored);
      Rose.Boot.Console.Put ("; named by restored capabilities: ");
      Rose.Boot.Console.Put (Used);
      Rose.Boot.Console.New_Line;
   end Release_Restore_Holds;

   ----------------------------
   -- Restore_Boot_Endpoints --
   ----------------------------

   procedure Restore_Boot_Endpoints
     (Pages          : System.Storage_Elements.Storage_Array;
      Endpoint_Count : Natural;
      Success        : out Boolean)
   is
      Page_Count : constant Natural :=
                     (Endpoint_Count
                      + Rose.Checkpoints.Boot_Endpoints_Per_Page - 1)
                     / Rose.Checkpoints.Boot_Endpoints_Per_Page;
   begin
      Success := False;

      if Boot_Endpoints_Kept
        or else Endpoint_Count = 0
        or else Page_Count > Rose.Checkpoints.Max_Boot_Endpoint_Pages
        or else Pages'Length < Storage_Count (Page_Count) * Page_Bytes
      then
         return;
      end if;

      for I in 1 .. Page_Count loop
         Boot_Endpoint_Pages (I) := Rose.Kernel.Heap.Allocate_Page;
         declare
            Kept : Storage_Array (1 .. Page_Bytes)
              with Import,
              Address =>
                Rose.Kernel.Heap.Page_Address (Boot_Endpoint_Pages (I));
         begin
            Kept :=
              Pages (Pages'First + Storage_Offset (I - 1) * Page_Bytes
                     .. Pages'First + Storage_Offset (I) * Page_Bytes - 1);
         end;
      end loop;

      Boot_Endpoint_Page_Count := Page_Count;
      Boot_Endpoint_Count := Endpoint_Count;
      Boot_Caps_Restored := 0;
      Boot_Caps_Moved := 0;
      Boot_Caps_Deleted := 0;
      Boot_Endpoints_Kept := True;
      Success := True;
   end Restore_Boot_Endpoints;

   -------------------------
   -- Restore_Derivations --
   -------------------------

   procedure Restore_Derivations
     (Pages        : System.Storage_Elements.Storage_Array;
      Record_Count : Natural;
      Success      : out Boolean)
   is
      use Rose.Kernel.Derivations;
      Saved : Rose.Checkpoints.Saved_Record_Array (1 .. Record_Count)
        with Import, Address => Pages'Address;

      function Is_Saved_Record (Id : Natural) return Boolean
      is (Id in Saved'Range
          and then (Saved (Id).Flags and Rose.Checkpoints.Record_Used) /= 0);

      function Level (Id : Natural) return Natural;
      --  How many records there are from Id up to the root, counting both,
      --  or 0 if Id, or a record above it, is not a saved record, or if
      --  there are more than Max_Depth, which a cycle would have.

      -----------
      -- Level --
      -----------

      function Level (Id : Natural) return Natural is
         Current : Natural := Id;
         Steps   : Natural := 0;
      begin
         while Current /= 0 loop
            if not Is_Saved_Record (Current) or else Steps = Max_Depth then
               return 0;
            end if;

            Steps := Steps + 1;
            Current := Natural (Saved (Current).Parent);
         end loop;

         return Steps;
      end Level;

   begin
      Success := False;

      if Record_Count > Max_Records
        or else Records_Held
        or else Pages'Length
          < Storage_Count
              ((Record_Count + Rose.Checkpoints.Records_Per_Page - 1)
               / Rose.Checkpoints.Records_Per_Page) * Page_Bytes
      then
         return;
      end if;

      for Id in 1 .. Max_Records loop
         if Is_Used (Derivation_Records, Record_Id (Id)) then
            return;
         end if;
      end loop;

      for Id in Saved'Range loop
         if Is_Saved_Record (Id) and then Level (Id) = 0 then
            return;
         end if;
      end loop;

      --  A record goes in after the one that it was derived from.

      for Wanted in 1 .. Max_Depth loop
         for Id in Saved'Range loop
            if Is_Saved_Record (Id) and then Level (Id) = Wanted then
               Restore_Record
                 (Derivation_Records,
                  Record_Id (Id),
                  Record_Id (Saved (Id).Parent),
                  (Saved (Id).Flags and Rose.Checkpoints.Record_Revoked)
                  /= 0);
               Records_Held := True;
            end if;
         end loop;
      end loop;

      Success := True;
   end Restore_Derivations;

   -----------------------
   -- Restore_Interrupt --
   -----------------------

   procedure Restore_Interrupt
     (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
      Object    : Rose.Objects.Object_Id;
      Cap       : Rose.Capabilities.Capability;
      Success   : out Boolean)
   is
      Pid : constant Process_Id := To_Process_Id (Object);
   begin
      Success := Interrupt in 32 .. 47
        and then Has_Entry (Pid)
        and then Entry_Of (Pid).State /= Available
        and then Entry_Of (Pid).Flags (Persistent)
        and then Rose.Kernel.Interrupts.Can_Add_Handler (Interrupt);

      if Success then
         Rose.Kernel.Interrupts.Set_Handler (Interrupt, Object, Cap);
         Rose.Arch.Interrupt_Table.Enable_Interrupt (Interrupt);
      end if;
   end Restore_Interrupt;

   ---------------------
   -- Restore_Process --
   ---------------------

   procedure Restore_Process
     (Pages          : System.Storage_Elements.Storage_Array;
      Next_Object_Id : Rose.Objects.Object_Id;
      Pid            : out Process_Id;
      Success        : out Boolean;
      Would_Wait     : out Boolean)
   is
      Item : Rose.Checkpoints.Process_Record
        with Import, Address => Pages'Address;
   begin
      Pid := Null_Process_Id;
      Success := False;
      Would_Wait := False;

      if Pages'Length < Page_Bytes
        or else Item.Magic /= Rose.Checkpoints.Process_Record_Magic
        or else Item.Open_Call_Page_Count > 1
        or else Item.Member_Page_Count > 1
        or else Pages'Length
          < Storage_Count
              (1 + Item.Cap_Page_Count + Item.Open_Call_Page_Count
               + Item.Member_Page_Count)
            * Page_Bytes
        or else Item.Cap_Count > Item.Last_Cap
        or else Item.Last_Cap > Cap_Tables.Max_Capability_Index
        or else Item.State > Process_State'Pos (Process_State'Last)
        or else Item.Priority not in
          Process_Priority'Pos (Process_Priority'First)
            .. Process_Priority'Pos (Process_Priority'Last)
      then
         return;
      end if;

      --  Its open calls, if it has any (#1068).

      if Item.Open_Call_Page_Count = 1 then
         declare
            Page : Rose.Checkpoints.Open_Call_Page
              with Import,
              Address => Pages'Address
                + Storage_Offset (1 + Item.Cap_Page_Count) * Page_Bytes;
         begin
            if Page.Magic /= Rose.Checkpoints.Open_Call_Page_Magic
              or else Page.Count > Rose.Checkpoints.Max_Saved_Open_Calls
            then
               return;
            end if;

            for Saved of Page.Calls (1 .. Natural (Page.Count)) loop
               if Saved.State not in Rose.Checkpoints.Saved_Open
                                   | Rose.Checkpoints.Saved_Replied
                 or else Saved.Last_Wanted
                   > Word_32 (Rose.Invocation.Capability_Index'Last)
               then
                  return;
               end if;
            end loop;
         end;
      end if;

      --  Its member sets, if it declared any (ADR 0075).

      if Item.Member_Page_Count = 1 then
         declare
            Page : Rose.Checkpoints.Member_Page
              with Import,
              Address => Pages'Address
                + Storage_Offset
                    (1 + Item.Cap_Page_Count + Item.Open_Call_Page_Count)
                  * Page_Bytes;
         begin
            if Page.Magic /= Rose.Checkpoints.Member_Page_Magic then
               return;
            end if;
         end;
      end if;

      declare
         use type Rose.Objects.Object_Id;
         Oid : constant Rose.Objects.Object_Id :=
                 Rose.Objects.Object_Id (Item.Oid);
      begin
         if Oid < Rose.Objects.First_Process_Object_Id
           or else not Rose.Objects.Is_Process_Object_Id (Oid)
           or else not Rose.Objects.Is_Process_Object_Id (Next_Object_Id)
           or else To_Process_Id (Oid) /= Null_Process_Id
         then
            return;
         end if;

         --  The heap grows only when mem answers, so a process whose
         --  pages don't fit now waits for it, rather than lose the
         --  capabilities that find no page (#1769). It needs its page
         --  directory, its invocation page, and its capability pages.

         declare
            Ready : Boolean;
         begin
            Heap_For_Process
              (Extra_Pages =>
                 Rose.Kernel.Page_Table.Directory_Pages + 1
                 + Natural (Item.Last_Cap)
                   / Cap_Tables.Capabilities_Per_Page + 1,
               Ready       => Ready,
               Would_Wait  => Would_Wait);

            if not Ready then
               if not Would_Wait then
                  Rose.Boot.Console.Put_Line
                    ("kernel: too little heap to restore a process");
               end if;
               return;
            end if;
         end;

         Pid := Find_Available_Entry (1);

         if Pid = Null_Process_Id then
            return;
         end if;

         if Processes.Next_Object_Id < Next_Object_Id then
            Processes.Next_Object_Id := Next_Object_Id;
         end if;

         if Processes.Next_Object_Id <= Oid then
            Processes.Next_Object_Id := Oid + 1;
         end if;
      end;

      declare
         Last : Natural := 0;
      begin
         for I in Item.Name'Range loop
            if Item.Name (I) /= ' ' then
               Last := I;
            end if;
         end loop;
         Create_Process_Table_Entry (Pid, Item.Name (1 .. Last));
         Entry_Of (Pid).Oid := Rose.Objects.Object_Id (Item.Oid);
      end;

      declare
         P         : Kernel_Process_Entry renames Entry_Of (Pid).all;
         Registers : Storage_Array (1 .. P.Stack'Size / 8)
           with Import, Address => P.Stack'Address;
         Current   : Storage_Array (1 .. P.Current_Params'Size / 8)
           with Import, Address => P.Current_Params'Address;
         Queued    : Storage_Array (1 .. P.Queued_Params'Size / 8)
           with Import, Address => P.Queued_Params'Address;
         FPU_Bytes : Storage_Array (1 .. P.FPU_State'Size / 8)
           with Import, Address => P.FPU_State'Address;
         State     : constant Process_State :=
                       Process_State'Val (Item.State);
         Flags     : Process_Flag_Array := (others => False);
      begin
         for Flag in Process_Flag loop
            Flags (Flag) := (Item.Flags and 2 ** Process_Flag'Pos (Flag)) /= 0;
         end loop;

         P.Priority := Process_Priority'Val (Item.Priority);
         P.Default_Cap := Rose.Capabilities.Capability (Item.Default_Cap);
         P.Receive_Cap := Rose.Capabilities.Capability (Item.Receive_Cap);
         P.Send_Cap := Rose.Capabilities.Capability (Item.Send_Cap);
         P.Command_Endpoint :=
           Rose.Objects.Endpoint_Index (Item.Command_Endpoint);
         Registers := Item.Registers (1 .. Registers'Length);

         --  The process's first FPU or SSE instruction loads this state
         --  (Switch_FPU_State), or starts it clean if it had none.

         P.FPU_Valid := Item.FPU_Valid = 1;
         FPU_Bytes := Item.FPU_State;
         P.Signals := Item.Signals;
         P.Call_Number := Rose.Objects.Call_Number (Item.Call_Number);
         P.Orphan_Reply_Count := 0;
         P.CPU_Ticks := Item.CPU_Ticks;
         P.Invocations := Item.Invocations;
         P.Received := Item.Received;
         P.Created_Tick := Current_Tick + Item.Created_Tick;
         --  Restore.Checkpoints has set the field to minus the
         --  process's age.
         P.Faults := Item.Faults;
         P.Handled_Signals := Item.Handled_Signals;
         P.Ignored_Signals := Item.Ignored_Signals;

         for I in Page_Range_Index loop
            declare
               Saved : Rose.Checkpoints.Saved_Page_Range renames
                         Item.Page_Ranges (Positive (I));
               function Has (Flag : Word_32) return Boolean
               is ((Saved.Flags and Flag) /= 0);
            begin
               P.Page_Ranges (I) :=
                 (Base  => Virtual_Page_Address (Saved.Base),
                  Bound => Virtual_Page_Address (Saved.Bound));
               P.Page_Flags (I) :=
                 (Valid         => Has (Rose.Checkpoints.Range_Valid),
                  Readable      => Has (Rose.Checkpoints.Range_Readable),
                  Writable      => Has (Rose.Checkpoints.Range_Writable),
                  Executable    => Has (Rose.Checkpoints.Range_Executable),
                  Disable_Cache =>
                    Has (Rose.Checkpoints.Range_Disable_Cache),
                  Write_Through =>
                    Has (Rose.Checkpoints.Range_Write_Through),
                  Fixed_Address =>
                    Has (Rose.Checkpoints.Range_Fixed_Address));
            end;
         end loop;

         for I in Registered_Endpoint_Index loop
            declare
               Saved : Rose.Checkpoints.Saved_Endpoint renames
                         Item.Endpoints (Positive (I));
            begin
               P.Endpoints (I) :=
                 (Endpoint    => Rose.Objects.Endpoint_Id (Saved.Endpoint),
                  Receive_Cap =>
                    Rose.Capabilities.Capability (Saved.Receive_Cap),
                  Send_Cap    =>
                    Rose.Capabilities.Capability (Saved.Send_Cap));
            end;
         end loop;

         --  Its member sets, on a page of the kernel heap as they were.
         --  Without room for it, the process can't be bound, and its
         --  clients can't open its interfaces (#2206).

         P.Member_Page := 0;

         if Item.Member_Page_Count = 1 then
            if Rose.Kernel.Heap.Available_Heap
              < Rose.Addresses.Physical_Page_Bytes
            then
               Debug.Put (Pid);
               Rose.Boot.Console.Put_Line
                 (": no heap for its member page; it can't be bound");
               Expand_Heap (128 * 1024);
            else
               P.Member_Page := Rose.Kernel.Heap.Allocate_Page;
               declare
                  Saved : Storage_Array (1 .. Page_Bytes)
                    with Import,
                    Address => Pages'Address
                      + Storage_Offset
                          (1 + Item.Cap_Page_Count
                           + Item.Open_Call_Page_Count)
                        * Page_Bytes;
                  Page  : Storage_Array (1 .. Page_Bytes)
                    with Import,
                    Address => Rose.Kernel.Heap.Page_Address (P.Member_Page);
               begin
                  Page := Saved;
               end;
            end if;
         end if;

         --  The caps go back at the indices they had, since the process's
         --  code and data refer to them by index.

         Cap_Tables.Set_Last_Cap
           (P.Caps, Rose.Capabilities.Capability (Item.Last_Cap));

         for I in 1 .. Natural (Item.Cap_Count) loop
            declare
               Page   : Rose.Checkpoints.Cap_Page
                 with Import,
                 Address => Pages'Address
                   + Storage_Offset (1 + (I - 1)
                                     / Rose.Checkpoints.Caps_Per_Page)
                 * Page_Bytes;
               Saved  : Rose.Checkpoints.Saved_Cap renames
                          Page.Caps
                            ((I - 1) mod Rose.Checkpoints.Caps_Per_Page + 1);
               Cap    : constant Rose.Capabilities.Capability :=
                          Rose.Capabilities.Capability (Saved.Index);
               Layout : Rose.Capabilities.Layout.Capability_Layout
                 with Import, Address => Saved.Layout'Address;
               Loaded : Boolean := False;
            begin
               --  A cap can only be in use in a page that is there.

               if Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) then
                  Load_Cap_Page (Pid, Cap_Tables.Page_Index (Cap), Loaded);
               end if;

               if Loaded then
                  declare
                     Restored : Rose.Capabilities.Layout.Capability_Layout
                       := Layout;
                     Keep     : Boolean;
                  begin
                     Map_Boot_Endpoint (Pid, Restored, Keep);
                     if Keep then
                        Cap_Tables.Activate (P.Caps, Cap);
                        Set_Cap (Pid, Cap, Restored);
                     end if;
                  end;
               end if;
            end;
         end loop;

         --  Its open calls, as they were. Whether one that a receiver
         --  had goes on depends on the receiver, which may not be
         --  restored yet, so Resume_Open_Calls decides (#1068).

         P.Open_Calls := (others => <>);
         P.Reply_Order := 0;

         if Item.Open_Call_Page_Count = 1 then
            declare
               Page : Rose.Checkpoints.Open_Call_Page
                 with Import,
                 Address => Pages'Address
                   + Storage_Offset (1 + Item.Cap_Page_Count) * Page_Bytes;
            begin
               P.Reply_Order := Page.Reply_Order;
               for I in 1 .. Natural (Page.Count) loop
                  declare
                     Saved : Rose.Checkpoints.Saved_Open_Call renames
                               Page.Calls (I);
                     Call  : Open_Call_Record renames
                               P.Open_Calls (Open_Call_Index (I));
                     Reply : Storage_Array
                       (1 .. Rose.Checkpoints.Saved_Invocation_Bytes)
                       with Import, Address => Call.Reply'Address;
                  begin
                     Call.State :=
                       (if Saved.State = Rose.Checkpoints.Saved_Replied
                        then Replied else Open);
                     Call.Number := Rose.Objects.Call_Number (Saved.Number);
                     Call.Order := Saved.Order;
                     Call.Wants_Caps := Saved.Wants_Caps /= 0;
                     Call.Last_Wanted :=
                       Rose.Invocation.Capability_Index (Saved.Last_Wanted);
                     Call.Lent_Page :=
                       Rose.Addresses.Virtual_Page_Address (Saved.Lent_Page);
                     Call.Lent_Pages := Natural (Saved.Lent_Pages);
                     Call.Pinned_Page :=
                       Rose.Addresses.Virtual_Page_Address
                         (Saved.Pinned_Page);
                     Call.Pinned_Pages := Natural (Saved.Pinned_Pages);
                     Call.Paused := Saved.Paused /= 0;
                     Reply := Saved.Reply;
                  end;
               end loop;
            end;
         end if;

         --  Whether a blocked process goes on waiting or makes its call
         --  again depends on the server it called, which may not be
         --  restored yet, so Resume_Restored_Process decides (#519).
         --  The saved call is kept until then.

         case State is
            when Blocked =>
               Current := Item.Current_Params (1 .. Current'Length);
               Flags (Restored_Blocked) := True;
               Flags (Invoke_Reply) := False;
               Flags (Interrupt_Resume) := False;
            when Interrupted =>

               --  A process that was interrupted for a page of its call's
               --  buffer makes the call again (#713). One that was
               --  interrupted for a page of its invocation record is given
               --  the reply it was waiting for (#715).

               if Flags (Reply_Fault) then
                  Current := Item.Current_Params (1 .. Current'Length);
               end if;
               Flags (Interrupt_Resume) :=
                 not Flags (Call_Restart) and then not Flags (Reply_Fault);
               Flags (Wait_Reply) := False;
            when Ready | Running =>
               Current := Item.Current_Params (1 .. Current'Length);
            when Faulted =>
               null;
            when Available | Starting | Killed =>
               P.State := Available;
               Pid := Null_Process_Id;
               return;
         end case;

         --  A queued call is kept, since its caller may go on waiting
         --  for the reply. Anything else, such as an interrupt, belongs
         --  to the boot before the restart.

         Queued := Item.Queued_Params (1 .. Queued'Length);
         P.Queued_Endpoint :=
           Rose.Objects.Endpoint_Index (Item.Queued_Endpoint);
         P.Queued_Cap_Id :=
           Rose.Objects.Capability_Identifier (Item.Queued_Cap_Id);
         P.Queued_Kind := Unknown;
         P.Queued_From := Null_Process_Id;
         P.Queued_Account := Rose.Kernel.Accounts.No_Account;
         Flags (Message_Queued) := Flags (Message_Queued)
           and then P.Queued_Params.Control.Flags
             (Rose.Invocation.Create_Reply_Cap);

         --  The buffers of the calls that this process had received.

         for Saved of Item.Shared loop
            if Saved.Caller /= 0
              and then Restored_Share_Count < Max_Restored_Shares
            then
               Restored_Share_Count := Restored_Share_Count + 1;
               Restored_Shares (Restored_Share_Count) :=
                 (Server => Rose.Objects.Object_Id (Item.Oid),
                  Page   =>
                    Rose.Addresses.Virtual_Page_Address (Saved.Page),
                  Caller => Rose.Objects.Object_Id (Saved.Caller),
                  Call   => Rose.Objects.Call_Number (Saved.Call));
            end if;
         end loop;

         --  The callers that were waiting for this process to receive
         --  make their calls again.

         for I in 1 .. Natural'Min (Natural (Item.Waiting_Count),
                                    Rose.Checkpoints.Max_Saved_Waiting)
         loop
            if Undelivered_Count = Max_Undelivered then
               if not Undelivered_Overflow then
                  Rose.Boot.Console.Put_Line
                    ("restore: too many waiting callers;"
                     & " every blocked call is made again");
               end if;
               Undelivered_Overflow := True;
            else
               Undelivered_Count := Undelivered_Count + 1;
               Undelivered (Undelivered_Count) :=
                 Rose.Objects.Object_Id (Item.Waiting (I));
            end if;
         end loop;

         P.Lent_Buffer_Pages := 0;
         P.Pinned_Pages := 0;
         Flags (Checkpoint_Page_Fault) := False;
         Flags (Retired_Reply_Held) := False;
         Flags (Sending_Open_Call) := False;
         --  An open call that it was sending wasn't saved: it is blocked
         --  in the call, and makes it again (Resume_Blocked_Call).
         Flags (Fault_Pending) := False;
         Flags (Exit_Pending) := False;
         Flags (Memory_Registered) := False;
         Flags (Boot_Module) := False;
         Flags (Persistent) := True;
         P.Flags := Flags;
         P.State := (if State = Faulted then Faulted else Starting);
      end;

      Success := True;
   end Restore_Process;

   ---------------------------
   -- Restore_Shared_Buffer --
   ---------------------------

   procedure Restore_Shared_Buffer
     (Caller   : Process_Id;
      Server   : Process_Id;
      Call     : Rose.Objects.Call_Number;
      First    : Rose.Addresses.Virtual_Page_Address;
      Count    : Natural;
      Writable : Boolean;
      Success  : out Boolean)
   is
      use Rose.Addresses;
      use type Rose.Objects.Object_Id;
      use type Rose.Objects.Call_Number;
      P         : Kernel_Process_Entry renames Entry_Of (Caller).all;
      S         : Kernel_Process_Entry renames Entry_Of (Server).all;
      Base      : constant Virtual_Page_Address :=
                    S.Page_Ranges (Invocation_Range_Index).Base;

      procedure Iterate
        (Process : not null access procedure
           (Slot : Shared_Page_Index;
            Page : Virtual_Page_Address;
            Index : Natural));
      --  Call Process for each of Server's saved slots that holds a page
      --  of Caller's buffer, with the buffer's Index'th page, from 0.

      procedure Check
        (Slot  : Shared_Page_Index;
         Page  : Virtual_Page_Address;
         Index : Natural);

      procedure Map
        (Slot  : Shared_Page_Index;
         Page  : Virtual_Page_Address;
         Index : Natural);

      -----------
      -- Check --
      -----------

      procedure Check
        (Slot  : Shared_Page_Index;
         Page  : Virtual_Page_Address;
         Index : Natural)
      is
         pragma Unreferenced (Page);
      begin
         if S.Shared_Pages (Slot).Pid /= Null_Process_Id
           or else Mapped_Physical_Page
             (Caller, First + Virtual_Page_Address (Index)) = 0
         then
            Success := False;
         end if;
      end Check;

      -------------
      -- Iterate --
      -------------

      procedure Iterate
        (Process : not null access procedure
           (Slot : Shared_Page_Index;
            Page : Virtual_Page_Address;
            Index : Natural))
      is
         Index : Natural := 0;
      begin
         for Share of Restored_Shares (1 .. Restored_Share_Count) loop
            if Share.Server = S.Oid
              and then Share.Caller = P.Oid
              and then (Share.Call = 0 or else Share.Call = Call)
            then
               if Share.Page < Base
                 or else Share.Page - Base >= Max_Shared_Pages
               then
                  Success := False;
               else
                  Process
                    (Shared_Page_Index (Share.Page - Base + 1),
                     Share.Page, Index);
               end if;
               Index := Index + 1;
            end if;
         end loop;
         if Index /= Count then
            Success := False;
         end if;
      end Iterate;

      ---------
      -- Map --
      ---------

      procedure Map
        (Slot  : Shared_Page_Index;
         Page  : Virtual_Page_Address;
         Index : Natural)
      is
      begin
         S.Shared_Pages (Slot) :=
           (Page => Page, Pid => Caller, Call => Call, others => <>);
         Map_Page
           (Pid           => Server,
            Virtual_Page  => Page,
            Physical_Page =>
              Mapped_Physical_Page
                (Caller, First + Virtual_Page_Address (Index)),
            Readable      => True,
            Writable      => Writable,
            Executable    => False,
            User          => True);
      end Map;

   begin
      Success := Count > 0;
      if Success then
         Iterate (Check'Access);
      end if;
      if Success then
         Iterate (Map'Access);
      end if;
   end Restore_Shared_Buffer;

   -------------------------
   -- Resume_Blocked_Call --
   -------------------------

   procedure Resume_Blocked_Call
     (Pid     : Process_Id;
      Waiting : out Boolean)
   is
      P      : Kernel_Process_Entry renames Entry_Of (Pid).all;
      Server : constant Process_Id :=
                 (if P.Flags (Wait_Reply)
                  then Called_Server (Pid)
                  else Null_Process_Id);
   begin
      Waiting := False;

      --  A call that is waiting for its reply has a reply cap in the
      --  server. If the server is restored and the call was delivered,
      --  the server answers it. If it wasn't delivered, the call is made
      --  again, and gets a new reply cap.

      if Server /= Null_Process_Id
        and then Entry_Of (Server).State /= Available
        and then Entry_Of (Server).Flags (Persistent)
        and then not Undelivered_Overflow
      then
         if Is_Undelivered (P.Oid) then
            Delete_Reply_Caps (Server, P.Oid, P.Call_Number);
         else
            Waiting := Holds_Reply_Cap (Server, P.Oid, P.Call_Number);
         end if;

         --  The server's request has the address of the caller's buffer
         --  in its shared slots, which the restart unmapped. If it can't
         --  be mapped there again, the call is made again, and the
         --  server's reply to the first one goes nowhere.

         if Waiting
           and then P.Current_Params.Control.Flags
             (Rose.Invocation.Send_Buffer)
         then
            declare
               use Rose.Addresses;
               Params : Rose.Invocation.Invocation_Record renames
                          P.Current_Params;
               First  : constant Virtual_Page_Address :=
                          Virtual_Address_To_Page
                            (To_Virtual_Address (Params.Buffer_Address));
               Count  : constant Natural :=
                          (if Params.Buffer_Length = 0 then 0
                           else Natural
                             (Virtual_Address_To_Page
                                (To_Virtual_Address (Params.Buffer_Address)
                                 + Virtual_Address (Params.Buffer_Length)
                                 - 1)
                              - First) + 1);
               --  The pages from the buffer's first byte to its last, as
               --  Send_Cap shared them (#1649).
            begin
               Restore_Shared_Buffer
                 (Caller   => Pid,
                  Server   => Server,
                  Call     => P.Call_Number,
                  First    => First,
                  Count    => Count,
                  Writable =>
                    Params.Control.Flags (Rose.Invocation.Writable_Buffer),
                  Success  => Waiting);

               --  The server maps the buffer again, so it is pinned again
               --  (#972).

               if Waiting then
                  P.Pinned_Page := First;
                  P.Pinned_Pages := Count;
               end if;
            end;

            if not Waiting then
               Debug.Put (Pid);
               Rose.Boot.Console.Put_Line
                 (": restore: cannot map its buffer again");
               Delete_Reply_Caps (Server, P.Oid, P.Call_Number);
            end if;
         end if;
      end if;

      Debug.Put (Pid);
      if Waiting then
         Rose.Boot.Console.Put (": restore: waits for reply from ");
         Debug.Put (Server);
         Rose.Boot.Console.New_Line;
      else
         Rose.Boot.Console.Put_Line (": restore: makes its call again");

         --  The first call's reply cap can be in a process other than
         --  the server: after a handover, the server's new version takes
         --  the old version's reply caps from a cap set only when it next
         --  serves a call (ADR 0032, #1094), and a checkpoint can come
         --  before that. Answering it would reach nobody, and the server
         --  would answer it before the call that is made again, so it is
         --  deleted wherever it is, as in the server. A process that
         --  was receiving has no reply to wait for.

         if P.Flags (Wait_Reply) then
            for Holder in 1 .. Last_Pid loop
               if Entry_Of (Holder).State /= Available then
                  Delete_Reply_Caps (Holder, P.Oid, P.Call_Number);
               end if;
            end loop;
         end if;

         Restart_Call (P);
      end if;
   end Resume_Blocked_Call;

   -----------------------
   -- Resume_Open_Calls --
   -----------------------

   procedure Resume_Open_Calls (Pid : Process_Id) is
      P : Kernel_Process_Entry renames Entry_Of (Pid).all;
   begin
      for Call of P.Open_Calls loop
         if Call.State = Open then
            declare
               Holder   : Process_Id := Null_Process_Id;
               Going_On : Boolean;
            begin
               for H in 1 .. Last_Pid loop
                  if H /= Pid
                    and then Entry_Of (H).State /= Available
                    and then Holds_Reply_Cap (H, P.Oid, Call.Number)
                  then
                     Holder := H;
                     exit;
                  end if;
               end loop;

               Going_On := Holder /= Null_Process_Id;

               if Going_On and then Call.Pinned_Pages > 0 then
                  Restore_Shared_Buffer
                    (Caller   => Pid,
                     Server   => Holder,
                     Call     => Call.Number,
                     First    => Call.Pinned_Page,
                     Count    => Call.Pinned_Pages,
                     Writable => Call.Lent_Pages > 0,
                     Success  => Going_On);
                  if not Going_On then
                     Delete_Reply_Caps (Holder, P.Oid, Call.Number);
                  end if;
               end if;

               Debug.Put (Pid);
               if Going_On then
                  Rose.Boot.Console.Put (": restore: open call waits on ");
                  Debug.Put (Holder);
                  Rose.Boot.Console.New_Line;
               else
                  Rose.Boot.Console.Put_Line
                    (": restore: open call ends with Restarted");
                  Fail_Open_Call
                    (Pid, Call.Number, Rose.Invocation.Restarted,
                     Notify => False);
               end if;
            end;
         end if;
      end loop;
   end Resume_Open_Calls;

   -----------------------------
   -- Resume_Restored_Process --
   -----------------------------

   procedure Resume_Restored_Process
     (Pid     : Process_Id;
      Success : out Boolean)
   is
   begin
      Release_Restore_Holds;
      Release_Boot_Endpoints;

      Success := Has_Entry (Pid)
        and then Entry_Of (Pid).State = Starting
        and then Entry_Of (Pid).Flags (Persistent);

      if Success then

         --  Set_Current_State works out how the process returns to user
         --  mode from the state it leaves, but Restore_Process has set
         --  that already, from the state the process was in.

         declare
            use type Rose.Objects.Endpoint_Index;
            P       : Kernel_Process_Entry renames Entry_Of (Pid).all;
            Waiting : Boolean := False;
         begin
            Resume_Open_Calls (Pid);

            --  A process waiting for its paused call isn't in a call that
            --  could be made again: it waits on in Wait_Paused, below.

            if P.Flags (Paused_Wait) then
               P.Flags (Restored_Blocked) := False;
            elsif P.Flags (Restored_Blocked) then
               P.Flags (Restored_Blocked) := False;
               Resume_Blocked_Call (Pid, Waiting);
            end if;

            Delete_Orphan_Reply_Caps (Pid);

            --  A process with a Restorable interface is told, the next
            --  time it receives, that it has been restored: the Restored
            --  bit, which comes before any other message (ADR 0006,
            --  section 7; #1077). It says that it handles Restored by
            --  registering Restored's endpoint, as it did for the notice
            --  that the bit replaces, and needs no Handle_Signal cap. A
            --  receive on the signal endpoint alone takes the bit too, so
            --  a process that was waiting for the timer, which is a boot
            --  module and has lost every timer (#1378), stops waiting
            --  (#2440).

            if Find_Endpoint
                (Pid, Rose.Interfaces.Processes.Restorable
                  .Restored_Endpoint) /= 0
              and then Find_Endpoint
                (Pid, Rose.Interfaces.Processes.Signalled.Signal_Endpoint)
                /= 0
            then
               P.Signals := P.Signals or 2 ** Rose.Signals.Restored_Signal;
            end if;

            --  A process waiting for its paused call hears of the restore
            --  at once, or gets the reply if it came, or the Restarted
            --  that Resume_Open_Calls held as its reply. Otherwise it
            --  goes on waiting. It never makes the call again (ADR 0006,
            --  sections 5 and 7; #2482).

            if P.Flags (Paused_Wait) then
               P.State := Blocked;
               if Has_Paused_Call (Pid) then
                  Deliver_Paused (Pid);
               else
                  P.Flags (Paused_Wait) := False;
                  P.Current_Params.Control.Flags :=
                    (Rose.Invocation.Error => True,
                     Rose.Invocation.Reply => True,
                     others                => False);
                  P.Current_Params.Control.Error :=
                    Rose.Invocation.Restarted;
                  Set_Current_State (Pid, Ready);
               end if;
               Rose.Kernel.Processes.Queue.Queue_Process (Pid);
               return;
            end if;

            if Waiting then

               --  The server's reply makes it ready, as before the
               --  restart. The scheduler's queue holds blocked processes
               --  too.

               P.State := Blocked;
               Rose.Kernel.Processes.Queue.Queue_Process (Pid);
               return;
            end if;

            declare
               Invoke_Reply_Set : constant Boolean :=
                                    P.Flags (Invoke_Reply);
               Interrupted_Set  : constant Boolean :=
                                    P.Flags (Interrupt_Resume);
            begin
               Set_Current_State (Pid, Ready);
               P.Flags (Invoke_Reply) := Invoke_Reply_Set;
               P.Flags (Interrupt_Resume) := Interrupted_Set;
            end;
         end;

         Rose.Kernel.Processes.Queue.Queue_Process (Pid);
      end if;
   end Resume_Restored_Process;

   ---------------
   -- Save_Caps --
   ---------------

   procedure Save_Caps
     (P     : Kernel_Process_Entry;
      Pages : System.Address)
   is
      Page_Index : Storage_Offset := 0;
      Cap_Index  : Natural := 0;
   begin
      for Cap in 1 .. Cap_Tables.Last_Cap (P.Caps) loop
         if Cap_Tables.Is_Active (P.Caps, Cap) then
            if Cap_Index = Rose.Checkpoints.Caps_Per_Page then
               Page_Index := Page_Index + 1;
               Cap_Index := 0;
            end if;

            Cap_Index := Cap_Index + 1;

            declare
               Page   : Rose.Checkpoints.Cap_Page
                 with Import, Address => Pages + Page_Index * Page_Bytes;
               Layout : Rose.Capabilities.Layout.Capability_Layout;
               Bytes  : Storage_Array
                          (1 .. Rose.Checkpoints.Saved_Layout_Bytes)
                 with Import, Address => Layout'Address;
            begin
               --  Get_Cap reads through the cap cache, which may hold a
               --  newer layout than the cap pages.
               Get_Cap (P.Pid, Cap, Layout);
               Page.Caps (Cap_Index).Index := Word_32 (Cap);
               Page.Caps (Cap_Index).Layout := Bytes;
            end;
         end if;
      end loop;
   end Save_Caps;

   ---------------------
   -- Save_Open_Calls --
   ---------------------

   procedure Save_Open_Calls
     (P    : Kernel_Process_Entry;
      Page : System.Address)
   is
      Item  : Rose.Checkpoints.Open_Call_Page
        with Import, Address => Page;
      Count : Natural := 0;
   begin
      Item.Magic := Rose.Checkpoints.Open_Call_Page_Magic;
      Item.Reply_Order := P.Reply_Order;

      for Call of P.Open_Calls loop
         if Is_Saved_Open_Call (Call) then
            Count := Count + 1;
            declare
               Reply : Storage_Array
                 (1 .. Rose.Checkpoints.Saved_Invocation_Bytes)
                 with Import, Address => Call.Reply'Address;
               Saved : Rose.Checkpoints.Saved_Open_Call renames
                         Item.Calls (Count);
            begin
               Saved.State :=
                 (if Call.State = Open
                  then Rose.Checkpoints.Saved_Open
                  else Rose.Checkpoints.Saved_Replied);
               Saved.Number := Word_32 (Call.Number);
               Saved.Order := Call.Order;
               Saved.Wants_Caps := Boolean'Pos (Call.Wants_Caps);
               Saved.Last_Wanted := Word_32 (Call.Last_Wanted);
               Saved.Lent_Page := Word_32 (Call.Lent_Page);
               Saved.Lent_Pages := Word_32 (Call.Lent_Pages);
               Saved.Pinned_Page := Word_32 (Call.Pinned_Page);
               Saved.Pinned_Pages := Word_32 (Call.Pinned_Pages);
               Saved.Paused := Boolean'Pos (Call.Paused);
               Saved.Reply := Reply;
            end;
         end if;
      end loop;

      Item.Count := Word_32 (Count);
   end Save_Open_Calls;

   ------------------
   -- Save_Process --
   ------------------

   procedure Save_Process
     (P       : Kernel_Process_Entry;
      Item    : in out Rose.Checkpoints.Process_Record;
      Success : out Boolean)
   is
      Registers : Storage_Array (1 .. P.Stack'Size / 8)
        with Import, Address => P.Stack'Address;
      Current   : Storage_Array (1 .. P.Current_Params'Size / 8)
        with Import, Address => P.Current_Params'Address;
      Queued    : Storage_Array (1 .. P.Queued_Params'Size / 8)
        with Import, Address => P.Queued_Params'Address;
      FPU_Bytes : Storage_Array (1 .. P.FPU_State'Size / 8)
        with Import, Address => P.FPU_State'Address;
      Flags     : Word_32 := 0;
      Caps      : constant Natural := Active_Cap_Count (P);
      Waiting   : Kernel_Process_Access := P.Waiting_First;
   begin
      Success := True;

      for Flag in Process_Flag loop
         if P.Flags (Flag) then
            Flags := Flags or 2 ** Process_Flag'Pos (Flag);
         end if;
      end loop;

      Item.Magic := Rose.Checkpoints.Process_Record_Magic;
      Item.Oid := Word_64 (P.Oid);
      Item.Name := P.Name;
      Item.State := Process_State'Pos (P.State);
      Item.Flags := Flags;
      Item.Priority := Word_32 (P.Priority);
      Item.Default_Cap := Word_32 (P.Default_Cap);
      Item.Receive_Cap := Word_32 (P.Receive_Cap);
      Item.Send_Cap := Word_32 (P.Send_Cap);
      Item.Last_Cap := Word_32 (Cap_Tables.Last_Cap (P.Caps));
      Item.Cap_Count := Word_32 (Caps);
      Item.Cap_Page_Count := Word_32 (Cap_Page_Count (Caps));
      Item.Command_Endpoint := Word_32 (P.Command_Endpoint);
      Item.Waiting_Endpoint := Word_32 (P.Waiting_Endpoint);
      Item.Waiting_Cap_Id := Word_32 (P.Waiting_Cap_Id);
      Item.Queued_Endpoint := Word_32 (P.Queued_Endpoint);
      Item.Queued_Cap_Id := Word_32 (P.Queued_Cap_Id);
      Item.Checkpoint_Fault := Word_32 (P.Checkpoint_Fault);

      while Waiting /= null loop
         if Item.Waiting_Count = Rose.Checkpoints.Max_Saved_Waiting then
            Success := False;
            return;
         end if;
         Item.Waiting_Count := Item.Waiting_Count + 1;
         Item.Waiting (Natural (Item.Waiting_Count)) :=
           Word_64 (Waiting.Oid);
         Waiting := Waiting.Waiting_Next;
      end loop;

      Item.Registers (1 .. Registers'Length) := Registers;
      Item.Current_Params (1 .. Current'Length) := Current;
      Item.Queued_Params (1 .. Queued'Length) := Queued;
      Item.FPU_Valid := (if P.FPU_Valid then 1 else 0);
      Item.FPU_State := FPU_Bytes;
      Item.Signals := P.Signals;
      Item.Call_Number := Rose.Words.Word_32 (P.Call_Number);
      Item.CPU_Ticks := P.CPU_Ticks;
      Item.Invocations := P.Invocations;
      Item.Received := P.Received;
      Item.Created_Tick := P.Created_Tick;
      Item.Faults := P.Faults;
      Item.Handled_Signals := P.Handled_Signals;
      Item.Ignored_Signals := P.Ignored_Signals;
      Item.Open_Call_Page_Count := Word_32 (Open_Call_Page_Count (P));
      Item.Member_Page_Count := Word_32 (Member_Page_Count (P));

      for I in Page_Range_Index loop
         declare
            Range_Flags : constant Page_Flags := P.Page_Flags (I);
            Saved       : Rose.Checkpoints.Saved_Page_Range renames
                            Item.Page_Ranges (Positive (I));
         begin
            Saved.Base := Word_32 (P.Page_Ranges (I).Base);
            Saved.Bound := Word_32 (P.Page_Ranges (I).Bound);
            Saved.Flags :=
              (if Range_Flags.Valid
               then Rose.Checkpoints.Range_Valid else 0)
              or (if Range_Flags.Readable
                  then Rose.Checkpoints.Range_Readable else 0)
              or (if Range_Flags.Writable
                  then Rose.Checkpoints.Range_Writable else 0)
              or (if Range_Flags.Executable
                  then Rose.Checkpoints.Range_Executable else 0)
              or (if Range_Flags.Disable_Cache
                  then Rose.Checkpoints.Range_Disable_Cache else 0)
              or (if Range_Flags.Write_Through
                  then Rose.Checkpoints.Range_Write_Through else 0)
              or (if Range_Flags.Fixed_Address
                  then Rose.Checkpoints.Range_Fixed_Address else 0);
         end;
      end loop;

      --  A slot held for an interrupted call maps no caller's page, and
      --  is free after a restore, as a slot is that nothing was lent
      --  (#1076).

      --  The slots that are lent are saved one after another, each with
      --  its page, which says which slot it is. A restore finds a slot by
      --  its page. There is an entry for every slot (#1910), so every
      --  buffer that is lent is mapped again after a restore.

      declare
         Saved : Natural := 0;
      begin
         for I in Shared_Page_Index loop
            if P.Shared_Pages (I).Pid /= Null_Process_Id
              and then not P.Shared_Pages (I).Held
              and then Saved < Rose.Checkpoints.Max_Saved_Shared
            then
               Saved := Saved + 1;
               Item.Shared (Saved) :=
                 (Page   => Word_32 (P.Shared_Pages (I).Page),
                  Call   => Word_32 (P.Shared_Pages (I).Call),
                  Caller =>
                    Word_64 (Entry_Of (P.Shared_Pages (I).Pid).Oid));
            end if;
         end loop;
      end;

      for I in Registered_Endpoint_Index loop
         declare
            Endpoint : Registered_Endpoint_Record renames P.Endpoints (I);
            Saved    : Rose.Checkpoints.Saved_Endpoint renames
                         Item.Endpoints (Positive (I));
         begin
            Saved.Endpoint := Word_64 (Endpoint.Endpoint);
            Saved.Receive_Cap := Word_32 (Endpoint.Receive_Cap);
            Saved.Send_Cap := Word_32 (Endpoint.Send_Cap);
         end;
      end loop;
   end Save_Process;

   -------------------------
   -- Saved_Boot_Endpoint --
   -------------------------

   function Saved_Boot_Endpoint
     (Oid   : Rose.Objects.Object_Id;
      Index : Rose.Objects.Endpoint_Index)
      return Rose.Objects.Endpoint_Id
   is
      Per_Page : constant := Rose.Checkpoints.Boot_Endpoints_Per_Page;
   begin
      for I in 1 .. Boot_Endpoint_Count loop
         declare
            Page : Rose.Checkpoints.Saved_Boot_Endpoint_Array (1 .. Per_Page)
              with Import,
              Address =>
                Rose.Kernel.Heap.Page_Address
                  (Boot_Endpoint_Pages ((I - 1) / Per_Page + 1));
            Item : Rose.Checkpoints.Saved_Boot_Endpoint renames
                     Page ((I - 1) mod Per_Page + 1);
         begin
            if Item.Oid = Word_32 (Oid)
              and then Item.Index = Word_32 (Index)
            then
               return Rose.Objects.Endpoint_Id (Item.Endpoint);
            end if;
         end;
      end loop;
      return Rose.Objects.Null_Endpoint_Id;
   end Saved_Boot_Endpoint;

   ------------------
   -- Write_Tables --
   ------------------

   procedure Write_Tables
     (Storage    : out System.Storage_Elements.Storage_Array;
      Page_Count : out Natural;
      Success    : out Boolean)
   is
      Available     : constant Natural :=
                        Natural (Storage'Length / Page_Bytes);
      Process_Count : Natural := 0;
      Next_Page     : Natural := 1;
      Record_Count  : Natural := 0;
      Record_Pages  : Natural;
      Boot_Count    : Natural := 0;
      Boot_Pages    : Natural;

      function Page_Address (Index : Positive) return System.Address
      is (Storage (Storage'First
                   + Storage_Offset (Index - 1) * Page_Bytes)'Address);

   begin
      --  The FPU owner's state is in the registers, not its entry.

      Save_Owner_FPU_State;

      --  The records are those up to the last that is used.

      for Id in 1 .. Rose.Kernel.Derivations.Max_Records loop
         if Rose.Kernel.Derivations.Is_Used
           (Derivation_Records, Rose.Kernel.Derivations.Record_Id (Id))
         then
            Record_Count := Id;
         end if;
      end loop;

      Record_Pages :=
        (Record_Count + Rose.Checkpoints.Records_Per_Page - 1)
        / Rose.Checkpoints.Records_Per_Page;

      --  The boot servers' endpoints (ADR 0080).

      for P_Pid in 1 .. Last_Pid loop
         declare
            use type Rose.Objects.Endpoint_Id;
            P : Kernel_Process_Entry renames Entry_Of (P_Pid).all;
         begin
            if Is_Boot_Server (P) then
               for Ep of P.Endpoints loop
                  if Ep.Endpoint /= Rose.Objects.Null_Endpoint_Id then
                     Boot_Count := Boot_Count + 1;
                  end if;
               end loop;
            end if;
         end;
      end loop;

      Boot_Pages :=
        (Boot_Count + Rose.Checkpoints.Boot_Endpoints_Per_Page - 1)
        / Rose.Checkpoints.Boot_Endpoints_Per_Page;

      if Boot_Pages > Rose.Checkpoints.Max_Boot_Endpoint_Pages then
         Success := False;
         Page_Count := 0;
         return;
      end if;

      Page_Count := 1 + Record_Pages + Boot_Pages;
      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if Is_Saved (P) then
               Process_Count := Process_Count + 1;
               Page_Count := Page_Count + 1
                 + Cap_Page_Count (Active_Cap_Count (P))
                 + Open_Call_Page_Count (P)
                 + Member_Page_Count (P);
            end if;
         end;
      end loop;

      if Page_Count > Available then
         Success := False;
         return;
      end if;

      Storage (Storage'First
               .. Storage'First + Storage_Offset (Page_Count) * Page_Bytes
                 - 1) := (others => 0);

      declare
         Header : Rose.Checkpoints.Kernel_Table_Header
           with Import, Address => Page_Address (1);

         procedure Save_Interrupt
           (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
            Object    : Rose.Objects.Object_Id;
            Cap       : Rose.Capabilities.Capability);

         --------------------
         -- Save_Interrupt --
         --------------------

         procedure Save_Interrupt
           (Interrupt : Rose.Arch.Interrupts.Interrupt_Vector;
            Object    : Rose.Objects.Object_Id;
            Cap       : Rose.Capabilities.Capability)
         is
            Pid : constant Process_Id := To_Process_Id (Object);
         begin
            if Has_Entry (Pid)
              and then Is_Saved (Entry_Of (Pid).all)
            then
               if Header.Interrupt_Count
                 = Rose.Checkpoints.Max_Saved_Interrupts
               then
                  Success := False;
               else
                  Header.Interrupt_Count := Header.Interrupt_Count + 1;
                  Header.Interrupts (Natural (Header.Interrupt_Count)) :=
                    (Vector => Word_32 (Interrupt),
                     Cap    => Word_32 (Cap),
                     Oid    => Word_64 (Object));
               end if;
            end if;
         end Save_Interrupt;

      begin
         Success := True;
         Header.Magic := Rose.Checkpoints.Kernel_Table_Magic;
         Header.Version := Rose.Checkpoints.Kernel_Table_Version;
         Header.Page_Count := Word_32 (Page_Count);
         Header.Process_Count := Word_32 (Process_Count);
         Header.Next_Object_Id := Word_64 (Next_Object_Id);
         Header.Record_Page_Count := Word_32 (Record_Pages);
         Header.Record_Count := Word_32 (Record_Count);
         Header.Boot_Endpoint_Page_Count := Word_32 (Boot_Pages);
         Header.Boot_Endpoint_Count := Word_32 (Boot_Count);
         Header.Interface_Major := Rose.Interface_Level.Series_Major;
         Header.Interface_Minor := Rose.Interface_Level.Series_Minor;
         Header.Interface_Level := Rose.Interface_Level.Level;
         Header.Interface_Hash := Rose.Interface_Level.Hash;
         Header.Architecture := Rose.Checkpoints.This_Architecture;
         Header.Saved_Tick := Current_Tick;
         Rose.Kernel.Interrupts.Iterate_Cap_Handlers (Save_Interrupt'Access);
         if not Success then
            Page_Count := 0;
            return;
         end if;
      end;

      if Record_Count > 0 then
         declare
            use Rose.Kernel.Derivations;
            Saved : Rose.Checkpoints.Saved_Record_Array (1 .. Record_Count)
              with Import, Address => Page_Address (2);
         begin
            for Id in Saved'Range loop
               if Is_Used (Derivation_Records, Record_Id (Id)) then
                  Saved (Id) :=
                    (Parent => Word_16 (Parent (Derivation_Records,
                                                Record_Id (Id))),
                     Flags  =>
                       Word_16 (Rose.Checkpoints.Record_Used)
                       + (if Is_Revoked (Derivation_Records,
                                         Record_Id (Id))
                          then Word_16 (Rose.Checkpoints.Record_Revoked)
                          else 0));
               end if;
            end loop;
         end;
      end if;

      if Boot_Count > 0 then
         declare
            use type Rose.Objects.Endpoint_Id;
            Saved : Rose.Checkpoints.Saved_Boot_Endpoint_Array
                      (1 .. Boot_Count)
              with Import, Address => Page_Address (2 + Record_Pages);
            Next  : Natural := 0;
         begin
            for P_Pid in 1 .. Last_Pid loop
               declare
                  P : Kernel_Process_Entry renames Entry_Of (P_Pid).all;
               begin
                  if Is_Boot_Server (P) then
                     for I in Registered_Endpoint_Index loop
                        if P.Endpoints (I).Endpoint
                          /= Rose.Objects.Null_Endpoint_Id
                          and then Next < Boot_Count
                        then
                           Next := Next + 1;
                           Saved (Next) :=
                             (Oid      => Word_32 (P.Oid),
                              Index    => Word_32 (I),
                              Endpoint => Word_64 (P.Endpoints (I).Endpoint));
                        end if;
                     end loop;
                  end if;
               end;
            end loop;
         end;
      end if;

      Next_Page := 1 + Record_Pages + Boot_Pages;

      for P_Pid in 1 .. Last_Pid loop
         declare
            P : Kernel_Process_Entry renames
              Entry_Of (P_Pid).all;
         begin
            if Is_Saved (P) then
               Next_Page := Next_Page + 1;
               declare
                  Item : Rose.Checkpoints.Process_Record
                    with Import, Address => Page_Address (Next_Page);
               begin
                  Save_Process (P, Item, Success);
                  if not Success then
                     Page_Count := 0;
                     return;
                  end if;
                  if Item.Cap_Page_Count > 0 then
                     Save_Caps (P, Page_Address (Next_Page + 1));
                  end if;
                  Next_Page := Next_Page + Natural (Item.Cap_Page_Count);
                  if Item.Open_Call_Page_Count > 0 then
                     Next_Page := Next_Page + 1;
                     Save_Open_Calls (P, Page_Address (Next_Page));
                  end if;
                  if Item.Member_Page_Count > 0 then
                     Next_Page := Next_Page + 1;
                     declare
                        Saved : Storage_Array (1 .. Page_Bytes)
                          with Import,
                          Address => Page_Address (Next_Page);
                        Page  : Storage_Array (1 .. Page_Bytes)
                          with Import,
                          Address =>
                            Rose.Kernel.Heap.Page_Address (P.Member_Page);
                     begin
                        Saved := Page;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;

      Success := True;
   end Write_Tables;

end Rose.Kernel.Processes.Snapshot;
