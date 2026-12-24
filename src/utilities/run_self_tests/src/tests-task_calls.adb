with Ada.Exceptions;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line.Launch_Client;
with Rose.Core.Cat_Client;
with Rose.Core.Pipe_Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Invocation;
with Rose.Server;
with Rose.System_Calls;
with Rose.Threads;

with Tests.Registry;

package body Tests.Task_Calls is

   use type Rose.Capabilities.Capability;

   package Calls renames Rose.Command_Line.Launch_Client;

   package Readers renames Rose.Interfaces.Streams.Releasable_Reader.Client;
   package Writers renames Rose.Interfaces.Streams.Releasable_Writer.Client;

   Woken_Rounds : constant := 3;

   Max_Spins : constant := 1_000_000;
   --  How often the main task yields before it decides that a task will
   --  never make its call.

   Time_Limit : constant Duration := 10.0;

   Spare_Caps : constant := 12;
   --  Caps that each call sends besides echo's own, under names that echo
   --  doesn't declare, which it ignores: as many as petal sends with a
   --  command's streams and roles (step 1 of #2121).

   Max_Callers : constant := 3;
   --  The tasks whose calls are open at once, as petal's runners are for
   --  a pipeline's stages (step 4 of #2121).

   subtype Caller_Index is Positive range 1 .. Max_Callers;

   subtype Calling_Index is Natural range 0 .. Max_Callers;
   --  A task, or 0 for the main task, which nothing waits for.

   Calling : array (Calling_Index) of Boolean := (others => False)
     with Atomic_Components;
   --  The task is about to make its call. It sets this just before the
   --  call, so that nothing switches threads in between.

   protected type Work_Slot is

      procedure Give
        (Endpoint : Rose.Capabilities.Capability;
         Input    : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability);
      --  Give the task Endpoint to call, or the null cap to end it: echo's,
      --  or cat's if Input isn't null, which cat reads.

      entry Take
        (Endpoint : out Rose.Capabilities.Capability;
         Input    : out Rose.Capabilities.Capability);
      --  For the task: wait for an endpoint.

      procedure Finish;
      --  For the task: the call has ended.

      entry Wait_Done;
      --  Wait until the task has finished its call.

   private
      Given    : Boolean := False;
      Done     : Boolean := False;
      Next_Cap : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
      Next_In  : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
   end Work_Slot;

   Work : array (Caller_Index) of Work_Slot;

   --  A task that serves, as petal's server task does (#1969): it waits
   --  in Rose.Server.Receive_Message until a signal tells it to stop.

   Server_Context : aliased Rose.Server.Server_Context;

   Quit_Bit : constant := 12;

   Quit : Boolean := False
     with Atomic;

   procedure On_Quit;
   --  The server task's handler for Quit_Bit.

   task type Server_Task
     with Storage_Size => 64 * 1024;

   type Server_Access is access Server_Task;

   task type Caller (Index : Caller_Index)
     with Storage_Size => 32 * 1024;

   type Caller_Access is access Caller;

   procedure Call_Cat
     (Index    : Calling_Index;
      Endpoint : Rose.Capabilities.Capability;
      Input    : Rose.Capabilities.Capability);
   --  Call cat's command endpoint Endpoint, to read Input until the end
   --  of its stream, with no standard output, as task Index.

   procedure Call_Echo
     (Index    : Calling_Index;
      Endpoint : Rose.Capabilities.Capability);
   --  Call echo's command endpoint Endpoint as task Index, with no words
   --  and no line break, and Spare_Caps caps. Echo has no standard
   --  output, so it may fail: the test needs only the call to end.

   function Launch
     (Name : String;
      Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Launch the command Name against Bank: its command endpoint.

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writers.Releasable_Writer_Client;
      Reader : in out Readers.Releasable_Reader_Client);
   --  Launch a pipe against Bank, and open its two ends.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   --------------
   -- Call_Cat --
   --------------

   procedure Call_Cat
     (Index    : Calling_Index;
      Endpoint : Rose.Capabilities.Capability;
      Input    : Rose.Capabilities.Capability)
   is
   begin
      Calling (Index) := True;
      Rose.Core.Cat_Client.Call
        (Endpoint        => Endpoint,
         Standard_Output => Rose.Capabilities.Null_Capability,
         File            => Input);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Call_Cat;

   ---------------
   -- Call_Echo --
   ---------------

   procedure Call_Echo
     (Index    : Calling_Index;
      Endpoint : Rose.Capabilities.Capability)
   is
      Call : Calls.Launch_Call;
   begin
      Calls.Start (Call, Endpoint);
      Calls.Boolean_Argument (Call, "New_Line", False);
      for Spare in 1 .. Spare_Caps loop
         Calls.Cap_Argument
           (Call, "Spare" & Spare'Image, Tests.Registry.Create_Endpoint);
      end loop;
      Calling (Index) := True;
      Calls.Invoke (Call);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Call_Echo;

   ------------
   -- Caller --
   ------------

   task body Caller is
      Endpoint : Rose.Capabilities.Capability;
      Input    : Rose.Capabilities.Capability;
   begin
      loop
         Work (Index).Take (Endpoint, Input);
         exit when Endpoint = Rose.Capabilities.Null_Capability;
         if Input = Rose.Capabilities.Null_Capability then
            Call_Echo (Index, Endpoint);
         else
            Call_Cat (Index, Endpoint, Input);
         end if;
         Work (Index).Finish;
      end loop;
   end Caller;

   ------------
   -- Launch --
   ------------

   function Launch
     (Name : String;
      Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Tests.Registry.Launcher (Name).all;
   begin
      return Program.Launch_Command (Bank);
   end Launch;

   -------------
   -- On_Quit --
   -------------

   procedure On_Quit is
   begin
      Quit := True;
   end On_Quit;

   ---------------
   -- Open_Pipe --
   ---------------

   procedure Open_Pipe
     (Bank   : Rose.Capabilities.Capability;
      Writer : in out Writers.Releasable_Writer_Client;
      Reader : in out Readers.Releasable_Reader_Client)
   is
      Input  : Rose.Capabilities.Capability;
      Output : Rose.Capabilities.Capability;
   begin
      Rose.Core.Pipe_Client.Call
        (Endpoint        => Launch ("pipe", Bank),
         Create_Endpoint => Tests.Registry.Create_Endpoint,
         Input           => Input,
         Output          => Output);
      Writer.Open (Input);
      Reader.Open (Output);
   end Open_Pipe;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Unused_Callers : array (Caller_Index) of Caller_Access;
      --  The tasks, each of which ends when it is given the null cap.

      Unused_Server : Server_Access;
      Quit_Cap      : Rose.Capabilities.Capability;
      --  The serving task, which ends when Quit_Cap is invoked.

      function Round
        (Index : Caller_Index;
         Name  : String;
         Wait  : Boolean := True)
         return Boolean;
      --  Wait for task Index's call, as round Name: it has to start, and,
      --  if Wait, then end, in time.

      function Wait_Done
        (Index : Caller_Index;
         Name  : String)
         return Boolean;
      --  Wait for task Index's call to end, in time.

      -----------
      -- Round --
      -----------

      function Round
        (Index : Caller_Index;
         Name  : String;
         Wait  : Boolean := True)
         return Boolean
      is
         Spins : Natural := 0;
      begin
         while not Calling (Index) loop
            Spins := Spins + 1;
            if Spins > Max_Spins then
               Ada.Text_IO.Put (": " & Name & ": the task made no call");
               return False;
            end if;
            Rose.Threads.Yield;
         end loop;
         return not Wait or else Wait_Done (Index, Name);
      end Round;

      ---------------
      -- Wait_Done --
      ---------------

      function Wait_Done
        (Index : Caller_Index;
         Name  : String)
         return Boolean
      is
      begin
         select
            Work (Index).Wait_Done;
         or
            delay Time_Limit;
            Ada.Text_IO.Put (": " & Name & ": the call didn't end");
            return False;
         end select;
         return True;
      end Wait_Done;

   begin
      --  A task serves throughout, as in petal.

      Rose.Server.Set_Signal_Handler
        (Server_Context, Quit_Bit, On_Quit'Access);
      Quit_Cap := Rose.System_Calls.Create_Signal_Cap (Quit_Bit);
      if Quit_Cap = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (": no signal cap");
         return False;
      end if;
      Unused_Server := new Server_Task;

      --  The task's work is there before it is: it calls echo as soon as
      --  it has been activated.

      Calling (1) := False;
      Work (1).Give (Launch ("echo", Bank));
      Unused_Callers (1) := new Caller (1);
      if not Round (1, "activated") then
         return False;
      end if;

      --  The task waits for its work, and the main task wakes it.

      for Round_Index in 1 .. Woken_Rounds loop
         Calling (1) := False;
         Work (1).Give (Launch ("echo", Bank));
         if not Round (1, "woken" & Round_Index'Image) then
            return False;
         end if;
      end loop;

      --  The task's call stays open, as cat waits for its input, while
      --  the main task makes a call of its own, as petal calls a
      --  pipeline's last stage while its runners' calls are open
      --  (#1969). Then the pipe's writer is released, and cat ends.

      declare
         Writer : Writers.Releasable_Writer_Client;
         Reader : Readers.Releasable_Reader_Client;
      begin
         Open_Pipe (Bank, Writer, Reader);
         Calling (1) := False;
         Work (1).Give (Launch ("cat", Bank), Reader.Get_Read_Cap);
         if not Round (1, "open", Wait => False) then
            return False;
         end if;
         Call_Echo (0, Launch ("echo", Bank));
         Writer.Close;
         if not Wait_Done (1, "open") then
            return False;
         end if;
         Reader.Forget;
      end;

      --  Several tasks' calls are open at once, as petal's runners' are
      --  for a pipeline's stages (#1969): the first task is woken, and
      --  the others are created with their work waiting, as petal
      --  creates runners when it needs them. Each calls cat on a pipe of
      --  its own, while the main task calls echo; then the writers are
      --  released, and every cat ends.

      declare
         Pipe_Writers : array (Caller_Index) of
           Writers.Releasable_Writer_Client;
         Pipe_Readers : array (Caller_Index) of
           Readers.Releasable_Reader_Client;
      begin
         for Index in Caller_Index loop
            Open_Pipe (Bank, Pipe_Writers (Index), Pipe_Readers (Index));
            Calling (Index) := False;
            Work (Index).Give
              (Launch ("cat", Bank), Pipe_Readers (Index).Get_Read_Cap);
            if Index > 1 then
               Unused_Callers (Index) := new Caller (Index);
            end if;
         end loop;

         for Index in Caller_Index loop
            if not Round (Index, "several" & Index'Image, Wait => False)
            then
               return False;
            end if;
         end loop;

         Call_Echo (0, Launch ("echo", Bank));

         for Index in Caller_Index loop
            Pipe_Writers (Index).Close;
         end loop;

         for Index in Caller_Index loop
            if not Wait_Done (Index, "several" & Index'Image) then
               return False;
            end if;
            Pipe_Readers (Index).Forget;
         end loop;
      end;

      for Index in Caller_Index loop
         Work (Index).Give (Rose.Capabilities.Null_Capability);
      end loop;

      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Send (Params, Quit_Cap);
         Rose.System_Calls.Invoke_Capability (Params);
      end;
      return True;
   exception
      when E : Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put
           (": a call failed: " & Ada.Exceptions.Exception_Message (E));
         return False;
   end Run;

   -----------------
   -- Server_Task --
   -----------------

   task body Server_Task is
   begin
      while not Quit loop
         begin
            Rose.Server.Receive_Message (Server_Context);
         exception
            when others =>
               null;
         end;
      end loop;
   end Server_Task;

   --------------------
   -- Task_Call_Test --
   --------------------

   function Task_Call_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
        Tests.Registry.Own_Bank_Client.all;
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Task call test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Task_Call_Test;

   ---------------
   -- Work_Slot --
   ---------------

   protected body Work_Slot is

      ------------
      -- Finish --
      ------------

      procedure Finish is
      begin
         Done := True;
      end Finish;

      ----------
      -- Give --
      ----------

      procedure Give
        (Endpoint : Rose.Capabilities.Capability;
         Input    : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability)
      is
      begin
         Next_Cap := Endpoint;
         Next_In := Input;
         Given := True;
         Done := False;
      end Give;

      ----------
      -- Take --
      ----------

      entry Take
        (Endpoint : out Rose.Capabilities.Capability;
         Input    : out Rose.Capabilities.Capability)
        when Given
      is
      begin
         Endpoint := Next_Cap;
         Input := Next_In;
         Given := False;
      end Take;

      ---------------
      -- Wait_Done --
      ---------------

      entry Wait_Done when Done is
      begin
         Done := False;
      end Wait_Done;

   end Work_Slot;

end Tests.Task_Calls;
