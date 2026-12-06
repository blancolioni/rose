with Rose.Invocation;
with Rose.Limits;
with Rose.Process_Readings;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Processes.Memory_Observer.Client;
with Rose.Interfaces.Processes.System_Statistics.Server;
with Rose.Interfaces.Storage.Store_Observer.Client;

package body Observe_Server is

   use type Rose.Words.Word;
   use type Rose.Words.Word_8;
   use type Rose.Words.Word_64;

   package Root_Server renames
     Rose.Interfaces.Processes.System_Statistics.Server;
   package Memory renames Rose.Interfaces.Processes.Memory_Observer.Client;
   package Storage renames Rose.Interfaces.Storage.Store_Observer.Client;

   Context : aliased Rose.Server.Server_Context;

   Readings_Cap : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Mem_Client   : Memory.Memory_Observer_Client;
   Store_Client : Storage.Store_Observer_Client;

   Readings_Buffer : Rose.Process_Readings.Process_Reading_Array
     with Alignment => Rose.Limits.Page_Size;
   --  The page that the kernel writes a part of its table into.

   Idle_Oid : constant Rose.Words.Word_64 := 1;
   --  The kernel's idle process, whose CPU ticks are the idle ticks.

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

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Process_Readings : Rose.Capabilities.Capability;
      Memory_Observer  : Rose.Capabilities.Capability;
      Store_Observer   : Rose.Capabilities.Capability;
      Statistics       : out Rose.Capabilities.Capability)
   is
   begin
      Readings_Cap := Process_Readings;
      Memory.Open (Mem_Client, Memory_Observer);
      Storage.Open (Store_Client, Store_Observer);
      Root_Server.Attach (Context, The_Statistics'Access);
      Statistics := The_Statistics.System_Statistics_Cap;
   end Create_Server;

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
      Pages, Regions : Rose.Words.Word_64;
   begin
      Storage.Get_Store_Usage (Store_Client, Pages, Regions, Reads, Writes);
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

   ----------------
   -- Read_Table --
   ----------------

   function Read_Table return Table_Summary is
      Summary : Table_Summary;
      Next    : Rose.Words.Word := 0;
      Pages   : Natural := 0;
      Most    : constant Natural :=
                  Rose.Limits.Max_Processes / Readings_Buffer'Length + 1;
      --  The table never needs more pages than this, which bounds the
      --  loop if the kernel keeps saying there is more.
   begin
      loop
         Pages := Pages + 1;
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
            Count  : Natural;
         begin
            Rose.System_Calls.Initialize_Send (Params, Readings_Cap);
            Rose.System_Calls.Send_Word (Params, Next);
            Rose.System_Calls.Send_Buffer
              (Params, Rose.Limits.Page_Size, Readings_Buffer'Address,
               Writable => True);
            Rose.System_Calls.Receive_Words (Params, 4);
            Rose.System_Calls.Invoke_Capability (Params);

            exit when Params.Control.Flags (Rose.Invocation.Error);

            Count := Natural'Min (Natural (Params.Data (0)),
                                  Readings_Buffer'Length);
            Next := Params.Data (1);
            Summary.Ticks := Rose.Words.Word_64 (Params.Data (2))
              + 2 ** 32 * Rose.Words.Word_64 (Params.Data (3));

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
         end;

         exit when Next = 0 or else Pages >= Most;
      end loop;

      return Summary;
   end Read_Table;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Observe_Server;
