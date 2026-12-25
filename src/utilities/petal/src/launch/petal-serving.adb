with Rose.Capabilities;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.Threads;

package body Petal.Serving is

   use type Rose.Capabilities.Capability;
   use type Rose.Threads.Thread_Id;

   Server_Stack_Size : constant := 128 * 1024;
   --  Enough for the handlers, which run the prompt's job reports and
   --  completion's directory listings.

   task type Server_Task
     with Storage_Size => Server_Stack_Size;

   type Server_Task_Access is access Server_Task;

   Server        : Server_Task_Access := null;
   Server_Thread : Rose.Threads.Thread_Id := Rose.Threads.Null_Thread;
   --  The thread of the server task, once it runs.

   Wake_Bit : constant := 12;
   --  Petal's own signal, which only petal's main task raises (Wake). A
   --  call to an endpoint of petal's own would wait for petal to take it,
   --  and so for good: a signal never waits.

   Wake_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;

   After_Wake : Wake_Hook := null;

   Max_Stream_Hooks : constant := 2;
   Stream_Hooks     : array (1 .. Max_Stream_Hooks) of Wake_Hook :=
     (others => null);
   --  Petal.Adapters' hook and Petal.Pipes'.

   procedure Call_Stream_Hooks;
   --  In the server task: call each stream hook.

   Release_Pending : Boolean := False
     with Atomic;
   Streams_Pending : Boolean := False
     with Atomic;
   --  Why the server task is woken: Release ran, or Wake_Streams did.
   --  One signal can come for both.

   Max_Woken   : constant := 8;
   Woken       : array (1 .. Max_Woken) of Rose.Objects.Endpoint_Id;
   Woken_Count : Natural := 0;

   Is_Working       : Boolean := True;
   Deferred_Pending : Boolean := False;
   --  A call was deferred since the last Release.

   protected Events is
      procedure Notify;
      entry Wait;
   private
      Pending : Boolean := False;
   end Events;

   procedure Run_Deferred;
   --  In the server task: run the calls deferred on the endpoints given
   --  to Wake_On again, twice, so that a call that a call before it let
   --  go runs too.

   procedure Wake;
   --  From the main task: have the server task Run_Deferred, when it next
   --  receives.

   procedure On_Wake;
   --  The server task's handler for Wake_Bit.

   ---------------------
   -- Add_Stream_Hook --
   ---------------------

   procedure Add_Stream_Hook (Hook : Wake_Hook) is
   begin
      for Item of Stream_Hooks loop
         if Item = null then
            Item := Hook;
            return;
         end if;
      end loop;
      raise Program_Error with "petal: too many stream hooks";
   end Add_Stream_Hook;

   -----------------------
   -- Call_Stream_Hooks --
   -----------------------

   procedure Call_Stream_Hooks is
   begin
      for Hook of Stream_Hooks loop
         if Hook /= null then
            Hook.all;
         end if;
      end loop;
   end Call_Stream_Hooks;

   -----------
   -- Defer --
   -----------

   procedure Defer is
   begin
      Deferred_Pending := True;
      Rose.Server.Block_Current_Request (Context);
   end Defer;

   ----------------------
   -- Defer_If_Working --
   ----------------------

   function Defer_If_Working return Boolean is
   begin
      if Is_Working then
         Defer;
         return True;
      end if;
      return False;
   end Defer_If_Working;

   ------------
   -- Events --
   ------------

   protected body Events is

      ------------
      -- Notify --
      ------------

      procedure Notify is
      begin
         Pending := True;
      end Notify;

      ----------
      -- Wait --
      ----------

      entry Wait when Pending is
      begin
         Pending := False;
      end Wait;

   end Events;

   ----------
   -- Hold --
   ----------

   procedure Hold is
   begin
      Is_Working := True;
   end Hold;

   ------------
   -- Notify --
   ------------

   procedure Notify is
   begin
      Events.Notify;
   end Notify;

   -------------
   -- On_Wake --
   -------------

   procedure On_Wake is
   begin
      if Release_Pending then
         Release_Pending := False;
         Run_Deferred;
      end if;
      if Streams_Pending then
         Streams_Pending := False;
         Call_Stream_Hooks;
      end if;
   end On_Wake;

   -------------
   -- Release --
   -------------

   procedure Release is
   begin
      Is_Working := False;
      if Deferred_Pending then
         Deferred_Pending := False;
         Release_Pending := True;
         Wake;
      end if;
   end Release;

   ------------------
   -- Run_Deferred --
   ------------------

   procedure Run_Deferred is
   begin
      for Pass in 1 .. 2 loop
         for Index in 1 .. Woken_Count loop
            Rose.Server.Unblock_Endpoint (Context, Woken (Index));
         end loop;
      end loop;
      if After_Wake /= null then
         After_Wake.all;
      end if;
   end Run_Deferred;

   --------------------
   -- Set_After_Wake --
   --------------------

   procedure Set_After_Wake (Hook : Wake_Hook) is
   begin
      After_Wake := Hook;
   end Set_After_Wake;

   -----------------
   -- Server_Task --
   -----------------

   task body Server_Task is
   begin
      Server_Thread := Rose.Threads.Current;
      loop
         begin
            Rose.Server.Receive_Message (Context);
         exception
            when others =>
               null;
         end;
      end loop;
   end Server_Task;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      if Server /= null then
         return;
      end if;

      Rose.Server.Set_Signal_Handler (Context, Wake_Bit, On_Wake'Access);
      Wake_Cap := Rose.System_Calls.Create_Signal_Cap (Wake_Bit);

      Server := new Server_Task;
   end Start;

   -------------
   -- Unblock --
   -------------

   procedure Unblock (Endpoint : Rose.Objects.Endpoint_Id) is
   begin
      if Server_Thread /= Rose.Threads.Null_Thread
        and then Rose.Threads.Current = Server_Thread
      then
         Rose.Server.Unblock_Endpoint (Context, Endpoint);
      else
         Deferred_Pending := True;
         if not Is_Working then
            Release;
         end if;
      end if;
   end Unblock;

   ----------
   -- Wait --
   ----------

   procedure Wait is
   begin
      Events.Wait;
   end Wait;

   ----------
   -- Wake --
   ----------

   procedure Wake is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Wake_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;
      Rose.System_Calls.Initialize_Send (Params, Wake_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Wake;

   -------------
   -- Wake_On --
   -------------

   procedure Wake_On (Endpoint : Rose.Objects.Endpoint_Id) is
      use type Rose.Objects.Endpoint_Id;
   begin
      for Index in 1 .. Woken_Count loop
         if Woken (Index) = Endpoint then
            return;
         end if;
      end loop;
      if Woken_Count < Max_Woken then
         Woken_Count := Woken_Count + 1;
         Woken (Woken_Count) := Endpoint;
      end if;
   end Wake_On;

   ------------------
   -- Wake_Streams --
   ------------------

   procedure Wake_Streams is
   begin
      if Server_Thread /= Rose.Threads.Null_Thread
        and then Rose.Threads.Current = Server_Thread
      then
         Call_Stream_Hooks;
      else
         Streams_Pending := True;
         Wake;
      end if;
   end Wake_Streams;

   -------------
   -- Working --
   -------------

   function Working return Boolean is (Is_Working);

end Petal.Serving;
