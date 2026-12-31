with Rose.Cap_Readings;
with Rose.Invocation;
with Rose.Limits;
with Rose.Objects;
with Rose.Process_Readings;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Processes.Memory_Observer.Client;
with Rose.Interfaces.Processes.Observer.Client;
with Rose.Interfaces.Processes.Observer.Server;
with Rose.Interfaces.Processes.Observing.Server;
with Rose.Interfaces.Processes.System_Statistics.Server;
with Rose.Interfaces.Processes.Tracer.Client;
with Rose.Interfaces.Processes.Tracer.Server;
with Rose.Interfaces.Storage.Store_Observer.Client;
with Rose.Interfaces.Checkpoints.Log_Observer.Client;

package body Observe_Server is

   use type Rose.Objects.Object_Id;
   use type Rose.Words.Word;
   use type Rose.Words.Word_8;
   use type Rose.Words.Word_64;

   package Root_Server renames
     Rose.Interfaces.Processes.System_Statistics.Server;
   package Observer_Server renames
     Rose.Interfaces.Processes.Observer.Server;
   package Observing_Server renames
     Rose.Interfaces.Processes.Observing.Server;
   package Tracer_Server renames Rose.Interfaces.Processes.Tracer.Server;
   package Memory renames Rose.Interfaces.Processes.Memory_Observer.Client;
   package Storage renames Rose.Interfaces.Storage.Store_Observer.Client;
   package Logs renames Rose.Interfaces.Checkpoints.Log_Observer.Client;

   Context : aliased Rose.Server.Server_Context;

   Readings_Cap : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Caps_Cap     : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Trace_Cap    : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The kernel's Process_Trace cap (ADR 0083, section 2), which sets
   --  and reads a process's trace flags. A version that took over from
   --  one launched without it has none, and its tracers fail.
   Mem_Client   : Memory.Memory_Observer_Client;
   Store_Client : Storage.Store_Observer_Client;
   Log_Client   : Logs.Log_Observer_Client;
   Have_Log     : Boolean := False;
   --  The log server's Log_Observer (#1930). A version that took over
   --  from one launched without it has none, and counts the store's
   --  transfers alone.

   Readings_Buffer : Rose.Process_Readings.Process_Reading_Array
     with Alignment => Rose.Limits.Page_Size;
   --  The page that the kernel writes a part of its table into.

   Caps_Buffer : Rose.Cap_Readings.Cap_Reading_Array
     with Alignment => Rose.Limits.Page_Size;
   --  The page that the kernel writes a part of a process's caps into.

   No_Reading : constant Rose.Cap_Readings.Cap_Reading :=
                  (Slot        => 0,
                   Cap_Type    => 0,
                   Endpoint    => 0,
                   Flags       => 0,
                   Endpoint_Id => 0,
                   Server      => 0,
                   Identifier  => 0,
                   Reserved    => 0);

   Most_Pages : constant Natural :=
                  Rose.Limits.Max_Processes / Readings_Buffer'Length + 1;
   --  The table never needs more pages than this, which bounds a walk of
   --  it if the kernel keeps saying there is more.

   Idle_Oid : constant Rose.Words.Word_64 := 1;
   --  The kernel's idle process, whose CPU ticks are the idle ticks.

   procedure Read_Page
     (Next  : in out Rose.Words.Word;
      Count : out Natural;
      Ticks : out Rose.Words.Word_64;
      Ok    : out Boolean);
   --  Read the kernel's process table from entry Next into
   --  Readings_Buffer, which then has Count readings. Next becomes the
   --  entry to read from next, or 0 after the last. Ticks is the clock's
   --  count. Ok is False, and Count 0, if the kernel refused.

   procedure Find_Reading
     (Process : Rose.Objects.Object_Id;
      Reading : out Rose.Process_Readings.Process_Reading;
      Found   : out Boolean);
   --  Process's reading, and Found True, if it is in the kernel's table.

   procedure Read_Cap
     (Process : Rose.Objects.Object_Id;
      From    : Rose.Words.Word;
      Reading : out Rose.Cap_Readings.Cap_Reading;
      Found   : out Boolean);
   --  The reading of the first cap that Process holds in slot From or
   --  above, and Found True, if there is one.

   function Checked_Cap
     (Process : Rose.Objects.Object_Id;
      Slot    : Rose.Words.Word)
      return Rose.Cap_Readings.Cap_Reading;
   --  The reading of the cap in Process's Slot. Raise if there is none.

   function Next_In_Table
     (After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id;
   --  The least object id above After in the kernel's table, or 0.

   type Table_Summary is
      record
         Ticks      : Rose.Words.Word_64 := 0;
         Idle_Ticks : Rose.Words.Word_64 := 0;
         Count      : Rose.Words.Word := 0;
         Ready      : Rose.Words.Word := 0;
      end record;

   function Read_Table return Table_Summary;
   --  Read the kernel's process table, a page at a time, and add it up.

   --  The root object, which init gives out for the public
   --  System_Statistics_Service role.

   type Statistics_Object is
     limited new Root_Server.System_Statistics_Interface with null record;

   overriding function System_Statistics_Cap
     (Item : in out Statistics_Object)
      return Rose.Capabilities.Capability
   is (Root_Server.Cap_Of (Context, Item));

   overriding procedure Get_Memory
     (Item        : in out Statistics_Object;
      Total_Pages : out Rose.Words.Word_64;
      Free_Pages  : out Rose.Words.Word_64;
      Dirty_Pages : out Rose.Words.Word_64);

   overriding procedure Get_Processes
     (Item  : in out Statistics_Object;
      Count : out Rose.Words.Word;
      Ready : out Rose.Words.Word;
      Limit : out Rose.Words.Word);

   overriding procedure Get_Storage
     (Item    : in out Statistics_Object;
      Pages   : out Rose.Words.Word_64;
      Regions : out Rose.Words.Word_64);

   overriding procedure Get_Storage_Transfers
     (Item   : in out Statistics_Object;
      Reads  : out Rose.Words.Word_64;
      Writes : out Rose.Words.Word_64);

   overriding procedure Get_Times
     (Item       : in out Statistics_Object;
      Ticks      : out Rose.Words.Word_64;
      Idle_Ticks : out Rose.Words.Word_64);

   The_Statistics : aliased Statistics_Object;

   --  An observer of the processes whose own banks are bank Scope or
   --  below it (ADR 0054, section 1), or of every process in the
   --  kernel's table if Scope is the root bank, which processes with no
   --  bank are below too. Observing.Observe hands out a free one, and
   --  Release frees it again, which ends every cap to it.

   type Observer_Object is
     limited new Observer_Server.Observer_Interface with
      record
         In_Use : Boolean := False;
         Scope  : Rose.Words.Word := 0;
         Root   : Boolean := False;
      end record;

   overriding function Observer_Cap
     (Item : in out Observer_Object)
      return Rose.Capabilities.Capability
   is (Observer_Server.Cap_Of (Context, Item));

   overriding function Resource_Cap
     (Item : in out Observer_Object)
      return Rose.Capabilities.Capability
   is (Observer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Observer.Resource_Interface));

   overriding procedure Release (Item : in out Observer_Object);

   overriding function Next_Process
     (Item  : in out Observer_Object;
      After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id;

   overriding function Process_Name
     (Item    : in out Observer_Object;
      Process : Rose.Objects.Object_Id)
      return String;

   overriding procedure Get_State
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      State    : out Rose.Words.Word;
      Priority : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Faults   : out Rose.Words.Word);

   overriding procedure Get_Times
     (Item      : in out Observer_Object;
      Process   : Rose.Objects.Object_Id;
      Cpu_Ticks : out Rose.Words.Word_64;
      Age_Ticks : out Rose.Words.Word_64);

   overriding procedure Get_Messages
     (Item        : in out Observer_Object;
      Process     : Rose.Objects.Object_Id;
      Invocations : out Rose.Words.Word_64;
      Received    : out Rose.Words.Word_64);

   overriding procedure Get_Pages
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      Resident : out Rose.Words.Word_64;
      Reserved : out Rose.Words.Word_64);

   overriding procedure Get_Banks
     (Item        : in out Observer_Object;
      Process     : Rose.Objects.Object_Id;
      Bank        : out Rose.Words.Word;
      Parent_Bank : out Rose.Words.Word);

   overriding function Next_Cap
     (Item    : in out Observer_Object;
      Process : Rose.Objects.Object_Id;
      After   : Rose.Words.Word)
      return Rose.Words.Word;

   overriding procedure Get_Cap
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      Slot     : Rose.Words.Word;
      Kind     : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Index    : out Rose.Words.Word;
      Endpoint : out Rose.Words.Word_64);

   overriding procedure Get_Cap_Server
     (Item       : in out Observer_Object;
      Process    : Rose.Objects.Object_Id;
      Slot       : Rose.Words.Word;
      Server     : out Rose.Objects.Object_Id;
      Identifier : out Rose.Words.Word);

   function Scoped_Reading
     (In_Use  : Boolean;
      Scope   : Rose.Words.Word;
      Root    : Boolean;
      Process : Rose.Objects.Object_Id)
      return Rose.Process_Readings.Process_Reading;
   --  Process's reading, for an observer or a tracer of Scope, or of
   --  every process if Root. Raise if the observer or tracer isn't
   --  In_Use, or Process isn't in its scope or in the kernel's table: the
   --  same error for both, so that it can't tell a process outside its
   --  scope from one that doesn't exist.

   function Checked_Reading
     (Item    : Observer_Object'Class;
      Process : Rose.Objects.Object_Id)
      return Rose.Process_Readings.Process_Reading
   is (Scoped_Reading (Item.In_Use, Item.Scope, Item.Root, Process));
   --  Process's reading, through Item.

   Max_Resources : constant := 32;
   --  The observers and tracers in use at once, together (ADR 0083,
   --  section 2).

   type Observer_Array is
     array (1 .. Max_Resources) of aliased Observer_Object;

   Observers : Observer_Array;

   --  A tracer of the processes in bank Scope, or of every process if
   --  Root (ADR 0083, section 2): it sets and reads the trace flags of
   --  the processes that an observer of the same scope sees, through the
   --  kernel's Process_Trace cap. Observing.Trace hands out a free one,
   --  and Release frees it again, which ends every cap to it. The flags
   --  that it set stay set.

   type Tracer_Object is
     limited new Tracer_Server.Tracer_Interface with
      record
         In_Use : Boolean := False;
         Scope  : Rose.Words.Word := 0;
         Root   : Boolean := False;
      end record;

   overriding function Tracer_Cap
     (Item : in out Tracer_Object)
      return Rose.Capabilities.Capability
   is (Tracer_Server.Cap_Of (Context, Item));

   overriding function Resource_Cap
     (Item : in out Tracer_Object)
      return Rose.Capabilities.Capability
   is (Tracer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Processes.Tracer.Resource_Interface));

   overriding procedure Release (Item : in out Tracer_Object);

   overriding procedure Set_Trace
     (Item    : in out Tracer_Object;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word);

   overriding function Get_Trace
     (Item    : in out Tracer_Object;
      Process : Rose.Objects.Object_Id)
      return Rose.Words.Word;

   function Kernel_Trace
     (Process   : Rose.Objects.Object_Id;
      Set       : Boolean;
      New_Flags : Rose.Words.Word)
      return Rose.Words.Word;
   --  Process's flags, from the kernel's Process_Trace cap, after setting
   --  them to New_Flags if Set. Raise if the kernel refuses.

   type Tracer_Array is
     array (1 .. Max_Resources) of aliased Tracer_Object;

   Tracers : Tracer_Array;

   function In_Use_Count return Natural;
   --  The observers and tracers in use.

   --  The way in, which anyone may hold: it gives an observer only for a
   --  bank's Observer_Token.

   type Observing_Object is
     limited new Observing_Server.Observing_Interface with null record;

   overriding function Observing_Cap
     (Item : in out Observing_Object)
      return Rose.Capabilities.Capability
   is (Observing_Server.Cap_Of (Context, Item));

   overriding function Observe
     (Item  : in out Observing_Object;
      Token : Rose.Words.Word_64)
      return Rose.Interfaces.Processes.Observer.Observer_Object'Class;

   overriding function Trace
     (Item  : in out Observing_Object;
      Token : Rose.Words.Word_64)
      return Rose.Interfaces.Processes.Tracer.Tracer_Object'Class;

   The_Observing : aliased Observing_Object;

   Format : constant Rose.Words.Word_32 := 2;
   --  The version of this server's part of the state (#1094). Format 2
   --  adds the tracers (#2428); a version that takes over from one that
   --  wrote format 1 has none in use.

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's.

   Statistics_Id : Rose.Objects.Capability_Identifier := 0;
   Observing_Id  : Rose.Objects.Capability_Identifier := 0;
   Observer_Ids  : array (Observer_Array'Range)
     of Rose.Objects.Capability_Identifier := (others => 0);
   --  The identifiers of the observers in use, which holders' caps name.
   Tracer_Ids    : array (Tracer_Array'Range)
     of Rose.Objects.Capability_Identifier := (others => 0);
   --  And of the tracers in use.

   -----------------
   -- Checked_Cap --
   -----------------

   function Checked_Cap
     (Process : Rose.Objects.Object_Id;
      Slot    : Rose.Words.Word)
      return Rose.Cap_Readings.Cap_Reading
   is
      Reading : Rose.Cap_Readings.Cap_Reading;
      Found   : Boolean := False;
   begin
      if Slot /= 0 then
         Read_Cap (Process, Slot, Reading, Found);
      end if;

      if not Found or else Rose.Words.Word (Reading.Slot) /= Slot then
         raise Constraint_Error with "observe: no cap in that slot";
      end if;

      return Reading;
   end Checked_Cap;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service  : Rose.Capabilities.Capability;
      Process_Readings : Rose.Capabilities.Capability;
      Process_Caps     : Rose.Capabilities.Capability;
      Process_Trace    : Rose.Capabilities.Capability;
      Memory_Observer  : Rose.Capabilities.Capability;
      Store_Observer   : Rose.Capabilities.Capability;
      Log_Observer     : Rose.Capabilities.Capability;
      Statistics       : out Rose.Capabilities.Capability;
      Observing        : out Rose.Capabilities.Capability;
      Control          : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      Readings_Cap := Process_Readings;
      Caps_Cap := Process_Caps;
      Trace_Cap := Process_Trace;
      Memory.Open (Mem_Client, Memory_Observer);
      Storage.Open (Store_Client, Store_Observer);
      Have_Log := Log_Observer /= Rose.Capabilities.Null_Capability;
      if Have_Log then
         Logs.Open (Log_Client, Log_Observer);
      end if;

      if Taken_Over then
         Root_Server.Attach (Context, The_Statistics'Access, Statistics_Id);
         Observing_Server.Attach
           (Context, The_Observing'Access, Observing_Id);
         for Index in Observers'Range loop
            if Observers (Index).In_Use then
               Observer_Server.Attach
                 (Context, Observers (Index)'Access, Observer_Ids (Index));
            end if;
         end loop;
         for Index in Tracers'Range loop
            if Tracers (Index).In_Use then
               Tracer_Server.Attach
                 (Context, Tracers (Index)'Access, Tracer_Ids (Index));
            end if;
         end loop;
      else
         Root_Server.Attach (Context, The_Statistics'Access);
         Observing_Server.Attach (Context, The_Observing'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Statistics := The_Statistics.System_Statistics_Cap;
      Observing := The_Observing.Observing_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------------
   -- Find_Reading --
   ------------------

   procedure Find_Reading
     (Process : Rose.Objects.Object_Id;
      Reading : out Rose.Process_Readings.Process_Reading;
      Found   : out Boolean)
   is
      Next  : Rose.Words.Word := 0;
      Pages : Natural := 0;
      Count : Natural;
      Ticks : Rose.Words.Word_64;
      Ok    : Boolean;
   begin
      Found := False;
      Reading := Readings_Buffer (1);

      if Process = 0 then
         return;
      end if;

      loop
         Pages := Pages + 1;
         Read_Page (Next, Count, Ticks, Ok);
         exit when not Ok;

         for I in 1 .. Count loop
            if Readings_Buffer (I).Oid = Rose.Words.Word_64 (Process) then
               Reading := Readings_Buffer (I);
               Found := True;
               return;
            end if;
         end loop;

         exit when Next = 0 or else Pages >= Most_Pages;
      end loop;
   end Find_Reading;

   ---------------
   -- Get_Banks --
   ---------------

   overriding procedure Get_Banks
     (Item        : in out Observer_Object;
      Process     : Rose.Objects.Object_Id;
      Bank        : out Rose.Words.Word;
      Parent_Bank : out Rose.Words.Word)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
      pragma Unreferenced (Reading);
      Pages   : Rose.Words.Word_64;
   begin
      Storage.Get_Process_Bank
        (Store_Client, Process, Bank, Parent_Bank, Pages);
   end Get_Banks;

   -------------
   -- Get_Cap --
   -------------

   overriding procedure Get_Cap
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      Slot     : Rose.Words.Word;
      Kind     : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Index    : out Rose.Words.Word;
      Endpoint : out Rose.Words.Word_64)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
      pragma Unreferenced (Reading);
      Cap     : constant Rose.Cap_Readings.Cap_Reading :=
                  Checked_Cap (Process, Slot);
   begin
      Kind := Rose.Words.Word (Cap.Cap_Type);
      Flags := Rose.Words.Word (Cap.Flags);
      Index := Rose.Words.Word (Cap.Endpoint);
      Endpoint := Cap.Endpoint_Id;
   end Get_Cap;

   --------------------
   -- Get_Cap_Server --
   --------------------

   overriding procedure Get_Cap_Server
     (Item       : in out Observer_Object;
      Process    : Rose.Objects.Object_Id;
      Slot       : Rose.Words.Word;
      Server     : out Rose.Objects.Object_Id;
      Identifier : out Rose.Words.Word)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
      pragma Unreferenced (Reading);
      Cap     : constant Rose.Cap_Readings.Cap_Reading :=
                  Checked_Cap (Process, Slot);
   begin
      Server := Rose.Objects.Object_Id (Cap.Server);
      Identifier := Rose.Words.Word (Cap.Identifier);

      --  At the edge of the scope only interfaces show: not which
      --  process serves the cap, nor its identifier (ADR 0054, section
      --  1).

      if Server /= 0
        and then not Item.Root
        and then not Storage.In_Scope (Store_Client, Server, Item.Scope)
      then
         Server := 0;
         Identifier := 0;
      end if;
   end Get_Cap_Server;

   ----------------
   -- Get_Memory --
   ----------------

   overriding procedure Get_Memory
     (Item        : in out Statistics_Object;
      Total_Pages : out Rose.Words.Word_64;
      Free_Pages  : out Rose.Words.Word_64;
      Dirty_Pages : out Rose.Words.Word_64)
   is
      pragma Unreferenced (Item);
   begin
      Memory.Get_Physical_Memory
        (Mem_Client, Total_Pages, Free_Pages, Dirty_Pages);
   end Get_Memory;

   ------------------
   -- Get_Messages --
   ------------------

   overriding procedure Get_Messages
     (Item        : in out Observer_Object;
      Process     : Rose.Objects.Object_Id;
      Invocations : out Rose.Words.Word_64;
      Received    : out Rose.Words.Word_64)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
   begin
      Invocations := Reading.Invocations;
      Received := Reading.Received;
   end Get_Messages;

   ---------------
   -- Get_Pages --
   ---------------

   overriding procedure Get_Pages
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      Resident : out Rose.Words.Word_64;
      Reserved : out Rose.Words.Word_64)
   is
      Reading     : constant Rose.Process_Readings.Process_Reading :=
                      Checked_Reading (Item, Process);
      pragma Unreferenced (Reading);
      Bank        : Rose.Words.Word;
      Parent_Bank : Rose.Words.Word;
   begin
      Resident := Memory.Resident_Pages (Mem_Client, Process);
      Storage.Get_Process_Bank
        (Store_Client, Process, Bank, Parent_Bank, Reserved);
   end Get_Pages;

   -------------------
   -- Get_Processes --
   -------------------

   overriding procedure Get_Processes
     (Item  : in out Statistics_Object;
      Count : out Rose.Words.Word;
      Ready : out Rose.Words.Word;
      Limit : out Rose.Words.Word)
   is
      pragma Unreferenced (Item);
      Summary : constant Table_Summary := Read_Table;
   begin
      Count := Summary.Count;
      Ready := Summary.Ready;
      Limit := Rose.Limits.Max_Processes;
   end Get_Processes;

   ---------------
   -- Get_State --
   ---------------

   overriding procedure Get_State
     (Item     : in out Observer_Object;
      Process  : Rose.Objects.Object_Id;
      State    : out Rose.Words.Word;
      Priority : out Rose.Words.Word;
      Flags    : out Rose.Words.Word;
      Faults   : out Rose.Words.Word)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
   begin
      State := Rose.Words.Word (Reading.State);
      Priority := Rose.Words.Word (Reading.Priority);
      Flags := Rose.Words.Word (Reading.Flags);
      Faults := Rose.Words.Word (Reading.Faults);
   end Get_State;

   -----------------
   -- Get_Storage --
   -----------------

   overriding procedure Get_Storage
     (Item    : in out Statistics_Object;
      Pages   : out Rose.Words.Word_64;
      Regions : out Rose.Words.Word_64)
   is
      pragma Unreferenced (Item);
      Reads, Writes : Rose.Words.Word_64;
   begin
      Storage.Get_Store_Usage (Store_Client, Pages, Regions, Reads, Writes);
   end Get_Storage;

   ---------------------------
   -- Get_Storage_Transfers --
   ---------------------------

   overriding procedure Get_Storage_Transfers
     (Item   : in out Statistics_Object;
      Reads  : out Rose.Words.Word_64;
      Writes : out Rose.Words.Word_64)
   is
      pragma Unreferenced (Item);
      Pages, Regions        : Rose.Words.Word_64;
      Log_Reads, Log_Writes : Rose.Words.Word_64 := 0;
   begin
      Storage.Get_Store_Usage (Store_Client, Pages, Regions, Reads, Writes);

      --  The log server writes the checkpoints, and reads and writes the
      --  pages that mem pages out, without the store (#1930).

      if Have_Log then
         Logs.Get_Transfers (Log_Client, Log_Reads, Log_Writes);
      end if;

      Reads := Reads + Log_Reads;
      Writes := Writes + Log_Writes;
   end Get_Storage_Transfers;

   ---------------
   -- Get_Times --
   ---------------

   overriding procedure Get_Times
     (Item       : in out Statistics_Object;
      Ticks      : out Rose.Words.Word_64;
      Idle_Ticks : out Rose.Words.Word_64)
   is
      pragma Unreferenced (Item);
      Summary : constant Table_Summary := Read_Table;
   begin
      Ticks := Summary.Ticks;
      Idle_Ticks := Summary.Idle_Ticks;
   end Get_Times;

   ---------------
   -- Get_Times --
   ---------------

   overriding procedure Get_Times
     (Item      : in out Observer_Object;
      Process   : Rose.Objects.Object_Id;
      Cpu_Ticks : out Rose.Words.Word_64;
      Age_Ticks : out Rose.Words.Word_64)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
   begin
      Cpu_Ticks := Reading.CPU_Ticks;
      Age_Ticks := Reading.Age_Ticks;
   end Get_Times;

   ---------------
   -- Get_Trace --
   ---------------

   overriding function Get_Trace
     (Item    : in out Tracer_Object;
      Process : Rose.Objects.Object_Id)
      return Rose.Words.Word
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Scoped_Reading (Item.In_Use, Item.Scope, Item.Root,
                                  Process);
      pragma Unreferenced (Reading);
   begin
      return Kernel_Trace (Process, Set => False, New_Flags => 0);
   end Get_Trace;

   ------------------
   -- In_Use_Count --
   ------------------

   function In_Use_Count return Natural is
      Result : Natural := 0;
   begin
      for Observer of Observers loop
         if Observer.In_Use then
            Result := Result + 1;
         end if;
      end loop;
      for Tracer of Tracers loop
         if Tracer.In_Use then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end In_Use_Count;

   ------------------
   -- Kernel_Trace --
   ------------------

   function Kernel_Trace
     (Process   : Rose.Objects.Object_Id;
      Set       : Boolean;
      New_Flags : Rose.Words.Word)
      return Rose.Words.Word
   is
      use type Rose.Capabilities.Capability;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Trace_Cap = Rose.Capabilities.Null_Capability then
         raise Constraint_Error with "observe: no such process";
      end if;

      --  The callers have found Process in the kernel's table, so its
      --  object id fits a word, as Read_Cap sends it. The kernel's cap
      --  takes the object id and, to set them, the new
      --  flags, and replies with the flags before (#2426).

      Rose.System_Calls.Initialize_Send (Params, Trace_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Process));
      if Set then
         Rose.System_Calls.Send_Word (Params, New_Flags);
      end if;
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
      then
         raise Constraint_Error with "observe: the kernel refused";
      end if;

      return (if Set then New_Flags else Params.Data (0));
   end Kernel_Trace;

   --------------
   -- Next_Cap --
   --------------

   overriding function Next_Cap
     (Item    : in out Observer_Object;
      Process : Rose.Objects.Object_Id;
      After   : Rose.Words.Word)
      return Rose.Words.Word
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
      pragma Unreferenced (Reading);
      Cap     : Rose.Cap_Readings.Cap_Reading;
      Found   : Boolean;
   begin
      if After = Rose.Words.Word'Last then
         return 0;
      end if;

      Read_Cap (Process, After + 1, Cap, Found);
      return (if Found then Rose.Words.Word (Cap.Slot) else 0);
   end Next_Cap;

   -------------------
   -- Next_In_Table --
   -------------------

   function Next_In_Table
     (After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id
   is
      Next  : Rose.Words.Word := 0;
      Pages : Natural := 0;
      Count : Natural;
      Ticks : Rose.Words.Word_64;
      Ok    : Boolean;
      Least : Rose.Words.Word_64 := 0;
   begin
      loop
         Pages := Pages + 1;
         Read_Page (Next, Count, Ticks, Ok);
         exit when not Ok;

         for I in 1 .. Count loop
            declare
               Oid : constant Rose.Words.Word_64 := Readings_Buffer (I).Oid;
            begin
               if Oid > Rose.Words.Word_64 (After)
                 and then (Least = 0 or else Oid < Least)
               then
                  Least := Oid;
               end if;
            end;
         end loop;

         exit when Next = 0 or else Pages >= Most_Pages;
      end loop;

      return Rose.Objects.Object_Id (Least);
   end Next_In_Table;

   ------------------
   -- Next_Process --
   ------------------

   overriding function Next_Process
     (Item  : in out Observer_Object;
      After : Rose.Objects.Object_Id)
      return Rose.Objects.Object_Id
   is
      Max_Owners : constant := 1024;
      --  More than the store has banks, which bounds the walk.
      Candidate  : Rose.Objects.Object_Id := After;
      Reading    : Rose.Process_Readings.Process_Reading;
      Found      : Boolean;
   begin
      if not Item.In_Use then
         raise Constraint_Error with "observe: the observer was released";
      end if;

      if Item.Root then
         return Next_In_Table (After);
      end if;

      --  A bank's owner may have ended, and mem not yet have told the
      --  store, so skip an owner that the kernel's table doesn't have.

      for Owner in 1 .. Max_Owners loop
         Candidate := Storage.Next_Owner (Store_Client, Item.Scope, Candidate);
         exit when Candidate = 0;
         Find_Reading (Candidate, Reading, Found);
         if Found then
            return Candidate;
         end if;
      end loop;

      return 0;
   end Next_Process;

   -------------
   -- Observe --
   -------------

   overriding function Observe
     (Item  : in out Observing_Object;
      Token : Rose.Words.Word_64)
      return Rose.Interfaces.Processes.Observer.Observer_Object'Class
   is
      pragma Unreferenced (Item);
      Bank : Rose.Words.Word;
      Root : Boolean;
   begin
      Storage.Find_Token (Store_Client, Token, Bank, Root);
      if Bank = 0 then
         raise Constraint_Error with "observe: the token names no bank";
      end if;

      if In_Use_Count >= Max_Resources then
         raise Constraint_Error with "observe: no room for another observer";
      end if;

      for Index in Observers'Range loop
         if not Observers (Index).In_Use then
            Observers (Index).In_Use := True;
            Observers (Index).Scope := Bank;
            Observers (Index).Root := Root;
            Observer_Server.Attach (Context, Observers (Index)'Access);
            return Rose.Interfaces.Processes.Observer.Client.From_Cap
              (Observer_Server.Cap_Of (Context, Observers (Index)));
         end if;
      end loop;

      raise Constraint_Error with "observe: no room for another observer";
   end Observe;

   ------------------
   -- Process_Name --
   ------------------

   overriding function Process_Name
     (Item    : in out Observer_Object;
      Process : Rose.Objects.Object_Id)
      return String
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Checked_Reading (Item, Process);
      Name    : constant String := Reading.Name;
      Last    : Natural := Name'Last;
   begin
      while Last >= Name'First
        and then (Name (Last) = ' ' or else Name (Last) = Character'Val (0))
      loop
         Last := Last - 1;
      end loop;

      return Name (Name'First .. Last);
   end Process_Name;

   --------------
   -- Read_Cap --
   --------------

   procedure Read_Cap
     (Process : Rose.Objects.Object_Id;
      From    : Rose.Words.Word;
      Reading : out Rose.Cap_Readings.Cap_Reading;
      Found   : out Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Reading := No_Reading;
      Found := False;

      --  A process's object id fits in a word (Rose.Objects). On x86_64
      --  a word is 64 bits, as an object id is, so the second test is
      --  always False there.

      pragma Warnings (Off, "condition is always False");
      pragma Warnings (Off, "condition can only be True if invalid");
      if Process = 0
        or else Process > Rose.Objects.Object_Id (Rose.Words.Word'Last)
      then
         return;
      end if;
      pragma Warnings (On, "condition is always False");
      pragma Warnings (On, "condition can only be True if invalid");

      Rose.System_Calls.Initialize_Send (Params, Caps_Cap);
      Rose.System_Calls.Send_Word (Params, Rose.Words.Word (Process));
      Rose.System_Calls.Send_Word (Params, From);
      Rose.System_Calls.Send_Buffer
        (Params, Rose.Limits.Page_Size, Caps_Buffer'Address,
         Writable => True);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);

      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Data (0) > 0
      then
         Reading := Caps_Buffer (Caps_Buffer'First);
         Found := True;
      end if;
   end Read_Cap;

   ---------------
   -- Read_Page --
   ---------------

   procedure Read_Page
     (Next  : in out Rose.Words.Word;
      Count : out Natural;
      Ticks : out Rose.Words.Word_64;
      Ok    : out Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Readings_Cap);
      Rose.System_Calls.Send_Word (Params, Next);
      Rose.System_Calls.Send_Buffer
        (Params, Rose.Limits.Page_Size, Readings_Buffer'Address,
         Writable => True);
      Rose.System_Calls.Receive_Words (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);

      Ok := not Params.Control.Flags (Rose.Invocation.Error);
      if not Ok then
         Next := 0;
         Count := 0;
         Ticks := 0;
         return;
      end if;

      Count := Natural'Min (Natural (Params.Data (0)),
                            Readings_Buffer'Length);
      Next := Params.Data (1);
      Ticks := Rose.Words.Word_64 (Params.Data (2))
        + 2 ** 32 * Rose.Words.Word_64 (Params.Data (3));
   end Read_Page;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "observe: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Statistics_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Observing_Id);

      for Index in Observers'Range loop
         Boolean'Read (Stream, Observers (Index).In_Use);
         if Observers (Index).In_Use then
            Rose.Words.Word'Read (Stream, Observers (Index).Scope);
            Boolean'Read (Stream, Observers (Index).Root);
            Rose.Objects.Capability_Identifier'Read
              (Stream, Observer_Ids (Index));
         end if;
      end loop;

      if Version >= 2 then
         for Index in Tracers'Range loop
            Boolean'Read (Stream, Tracers (Index).In_Use);
            if Tracers (Index).In_Use then
               Rose.Words.Word'Read (Stream, Tracers (Index).Scope);
               Boolean'Read (Stream, Tracers (Index).Root);
               Rose.Objects.Capability_Identifier'Read
                 (Stream, Tracer_Ids (Index));
            end if;
         end loop;
      end if;

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Read_Table --
   ----------------

   function Read_Table return Table_Summary is
      Summary : Table_Summary;
      Next    : Rose.Words.Word := 0;
      Pages   : Natural := 0;
      Count   : Natural;
      Ticks   : Rose.Words.Word_64;
      Ok      : Boolean;
   begin
      loop
         Pages := Pages + 1;
         Read_Page (Next, Count, Ticks, Ok);
         exit when not Ok;

         Summary.Ticks := Ticks;

         for I in 1 .. Count loop
            declare
               Reading : Rose.Process_Readings.Process_Reading renames
                           Readings_Buffer (I);
            begin
               Summary.Count := Summary.Count + 1;
               if Reading.State = Rose.Process_Readings.Ready
                 or else Reading.State = Rose.Process_Readings.Running
               then
                  Summary.Ready := Summary.Ready + 1;
               end if;
               if Reading.Oid = Idle_Oid then
                  Summary.Idle_Ticks := Reading.CPU_Ticks;
               end if;
            end;
         end loop;

         exit when Next = 0 or else Pages >= Most_Pages;
      end loop;

      return Summary;
   end Read_Table;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Observer_Object) is
   begin
      if Item.In_Use then
         Observer_Server.Detach (Context, Item'Unchecked_Access);
         Item.In_Use := False;
         Item.Scope := 0;
         Item.Root := False;
      end if;
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Tracer_Object) is
   begin
      if Item.In_Use then
         Tracer_Server.Detach (Context, Item'Unchecked_Access);
         Item.In_Use := False;
         Item.Scope := 0;
         Item.Root := False;
      end if;
   end Release;

   --------------------
   -- Scoped_Reading --
   --------------------

   function Scoped_Reading
     (In_Use  : Boolean;
      Scope   : Rose.Words.Word;
      Root    : Boolean;
      Process : Rose.Objects.Object_Id)
      return Rose.Process_Readings.Process_Reading
   is
      Reading : Rose.Process_Readings.Process_Reading;
      Found   : Boolean := False;
   begin
      if not In_Use then
         raise Constraint_Error with "observe: it was released";
      end if;

      if Root or else Storage.In_Scope (Store_Client, Process, Scope) then
         Find_Reading (Process, Reading, Found);
      end if;

      if not Found then
         raise Constraint_Error with "observe: no such process";
      end if;

      return Reading;
   end Scoped_Reading;

   ---------------
   -- Set_Trace --
   ---------------

   overriding procedure Set_Trace
     (Item    : in out Tracer_Object;
      Process : Rose.Objects.Object_Id;
      Flags   : Rose.Words.Word)
   is
      Reading : constant Rose.Process_Readings.Process_Reading :=
                  Scoped_Reading (Item.In_Use, Item.Scope, Item.Root,
                                  Process);
      pragma Unreferenced (Reading);
      Old     : constant Rose.Words.Word :=
                  Kernel_Trace (Process, Set => True, New_Flags => Flags);
      pragma Unreferenced (Old);
   begin
      null;
   end Set_Trace;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Trace --
   -----------

   overriding function Trace
     (Item  : in out Observing_Object;
      Token : Rose.Words.Word_64)
      return Rose.Interfaces.Processes.Tracer.Tracer_Object'Class
   is
      pragma Unreferenced (Item);
      Bank : Rose.Words.Word;
      Root : Boolean;
   begin
      Storage.Find_Token (Store_Client, Token, Bank, Root);
      if Bank = 0 then
         raise Constraint_Error with "observe: the token names no bank";
      end if;

      if In_Use_Count >= Max_Resources then
         raise Constraint_Error with "observe: no room for another tracer";
      end if;

      for Index in Tracers'Range loop
         if not Tracers (Index).In_Use then
            Tracers (Index).In_Use := True;
            Tracers (Index).Scope := Bank;
            Tracers (Index).Root := Root;
            Tracer_Server.Attach (Context, Tracers (Index)'Access);
            return Rose.Interfaces.Processes.Tracer.Client.From_Cap
              (Tracer_Server.Cap_Of (Context, Tracers (Index)));
         end if;
      end loop;

      raise Constraint_Error with "observe: no room for another tracer";
   end Trace;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream, Root_Server.Identifier_Of (Context, The_Statistics'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Observing_Server.Identifier_Of (Context, The_Observing'Access));

      --  Each slot, and the scope and identifier of each observer in use.

      for Index in Observers'Range loop
         Boolean'Write (Stream, Observers (Index).In_Use);
         if Observers (Index).In_Use then
            Rose.Words.Word'Write (Stream, Observers (Index).Scope);
            Boolean'Write (Stream, Observers (Index).Root);
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Observer_Server.Identifier_Of
                 (Context, Observers (Index)'Access));
         end if;
      end loop;

      --  And the same for each tracer (format 2).

      for Index in Tracers'Range loop
         Boolean'Write (Stream, Tracers (Index).In_Use);
         if Tracers (Index).In_Use then
            Rose.Words.Word'Write (Stream, Tracers (Index).Scope);
            Boolean'Write (Stream, Tracers (Index).Root);
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Tracer_Server.Identifier_Of (Context, Tracers (Index)'Access));
         end if;
      end loop;
   end Write_State;

end Observe_Server;
