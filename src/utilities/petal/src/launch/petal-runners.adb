with Rose.System_Calls;

package body Petal.Runners is

   use System.Storage_Elements;

   use type Petal.Adapters.Adapter_Id;
   use type Petal.Pipes.Pipe_Id;
   use type Rose.Objects.Capability_Identifier;
   use type Rose.Words.Word;

   subtype Runner_Index is Runner_Id range 1 .. Max_Runners;

   Runner_Stack_Size : constant := 32 * 1024;
   --  Enough for Run, and for the report handler, which keeps a report.

   Max_Caps  : constant := Rose.Launch_Manifests.Max_Caps;
   Max_Words : constant := Rose.Invocation.Max_Parameter_Words;

   Buffer_Size : constant := 4096;

   type Page_Buffer is
      record
         Bytes : Storage_Array (1 .. Buffer_Size);
      end record
     with Alignment => 4096;

   type Work_Record is
      record
         Endpoint      : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Words         : Word_Array (0 .. Max_Words - 1) := (others => 0);
         Word_Count    : Natural := 0;
         Caps          : Rose.Capabilities.Capability_Array (1 .. Max_Caps) :=
           (others => Rose.Capabilities.Null_Capability);
         Cap_Count     : Natural := 0;
         Buffer_Length : Storage_Count := 0;
         Releases      : Release_Array (1 .. Max_Releases);
         Release_Count : Natural := 0;
         Identifier    : Rose.Objects.Capability_Identifier := 0;
         Reply         : Rose.Invocation.Invocation_Record;
         Closed        : Boolean := False;
      end record;
   --  What a runner is to do, which the main task writes before Assign,
   --  and its result, which the runner writes before Finish.

   Work    : array (Runner_Index) of Work_Record;
   Buffers : array (Runner_Index) of Page_Buffer;
   --  The copy of each runner's launch buffer, which it lends to the
   --  command, writable, so that the command can write its failure
   --  message into it (#431).

   Handler : Report_Handler := null;

   type Slot_State is (Free, Reserved, Assigned, Running, Done);
   --  Free: the runner can be started. Reserved: Start is giving it its
   --  work. Assigned: its task can take the work. Running: its task has
   --  it, and the command hasn't ended. Done: the command has ended, and
   --  Wait can take the result.

   type State_Array is array (Runner_Index) of Slot_State;
   type Flag_Array is array (Runner_Index) of Boolean;

   protected Slots is

      function Available return Boolean;

      procedure Claim (Runner : out Runner_Id);
      --  Reserve a free runner, or set Runner to No_Runner.

      procedure Assign (Runner : Runner_Index);
      --  The runner's work is ready.

      entry Next (Runner_Index);
      --  For a runner's task: wait until its work is assigned.

      procedure Mark_Sent (Runner : Runner_Index);
      --  For a runner's task: it is making its call, or it failed before
      --  it could.

      entry Wait_Sent (Runner_Index);
      --  Wait until the runner is making its call. The process waits as a
      --  whole until the command has the call (ADR 0043, section 3), so
      --  once the main task runs again, the kernel has the caps of the
      --  call, and the caller may delete its own. Nothing switches threads
      --  between Mark_Sent and the call, unless every open-call slot is
      --  taken, which Max_Runners leaves room for. The main task waits in
      --  this entry, and doesn't yield until the runner is sending: a call
      --  with more caps than a message carries sends them in parts, which
      --  are calls too, and their replies come only while no thread is
      --  ready (#2121, #2166).

      procedure Finish (Runner : Runner_Index);
      --  For a runner's task: its work is done. A runner that reported,
      --  or that was abandoned, is free again.

      entry Wait_Done (Runner_Index);
      --  Wait until the runner is done, and make it free.

      procedure Abandon (Runner : Runner_Index);

   private
      State     : State_Array := (others => Free);
      Abandoned : Flag_Array := (others => False);
      Sent      : Flag_Array := (others => False);
   end Slots;

   task type Runner_Task (Index : Runner_Index)
     with Storage_Size => Runner_Stack_Size;
   --  A runner's task waits for work in Slots.Next. A rendezvous with a
   --  task that sleeps in a selective accept doesn't wake it (#1969), so
   --  the task has no entry, nor a terminate alternative: it lives as
   --  long as petal, as Petal.Serving's task does.

   type Runner_Task_Access is access Runner_Task;

   Tasks : array (Runner_Index) of Runner_Task_Access := (others => null);
   --  Each runner's task, made the first time the runner is started.

   procedure Run (Runner : Runner_Index);

   --  Make the call that the runner was given, release its writers, and
   --  report the end if it was given an identifier.

   -------------
   -- Abandon --
   -------------

   procedure Abandon (Runner : Runner_Id) is
   begin
      Slots.Abandon (Runner);
   end Abandon;

   ---------------
   -- Available --
   ---------------

   function Available return Boolean is
   begin
      return Slots.Available;
   end Available;

   ---------
   -- Run --
   ---------

   procedure Run (Runner : Runner_Index) is
      W    : Work_Record renames Work (Runner);
      Call : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Call, W.Endpoint);
      for I in 0 .. W.Word_Count - 1 loop
         Rose.System_Calls.Send_Word (Call, W.Words (I));
      end loop;
      Rose.System_Calls.Send_Caps (Call, W.Caps (1 .. W.Cap_Count));
      if W.Buffer_Length > 0 then
         Rose.System_Calls.Send_Buffer
           (Call, W.Buffer_Length, Buffers (Runner).Bytes'Address, True);
      end if;
      Rose.System_Calls.Receive_Words (Call, 2);
      Slots.Mark_Sent (Runner);
      Rose.System_Calls.Invoke_Capability (Call);
      W.Reply := Call;

      Rose.System_Calls.Delete_Cap (W.Endpoint);
      W.Endpoint := Rose.Capabilities.Null_Capability;

      --  The writers, in order: a release that fails means that the
      --  stream is already gone, so that the last one says whether the
      --  stage after this one had ended (ADR 0055, section 4).

      W.Closed := False;
      for Item of W.Releases (1 .. W.Release_Count) loop
         if Item.Adapter /= Petal.Adapters.No_Adapter then
            Petal.Adapters.Finish (Item.Adapter, W.Closed);
         elsif Item.Pipe /= Petal.Pipes.No_Pipe then
            Petal.Pipes.End_Input (Item.Pipe, W.Closed);
            Rose.System_Calls.Delete_Cap (Item.Write);
            Rose.System_Calls.Delete_Cap (Item.Release);
         else
            declare
               Params : aliased Rose.Invocation.Invocation_Record;
            begin
               Rose.System_Calls.Initialize_Send (Params, Item.Release);
               Rose.System_Calls.Invoke_Capability (Params);
               W.Closed := Params.Control.Flags (Rose.Invocation.Error);
            end;
            Rose.System_Calls.Delete_Cap (Item.Write);
            Rose.System_Calls.Delete_Cap (Item.Release);
         end if;
      end loop;
      W.Release_Count := 0;

      if W.Identifier /= 0 and then Handler /= null then
         declare
            Failed : constant Boolean :=
              Call.Control.Flags (Rose.Invocation.Error);
            Status : constant Rose.Words.Word :=
              (if not Failed
                 and then Call.Control.Flags (Rose.Invocation.Send_Words)
               then Call.Data (0) else 0);
            Length : constant Natural :=
              (if Status /= 0
                 and then Natural (Call.Control.Last_Sent_Word) >= 1
               then Natural'Min
                 (Natural (Call.Data (1)), Natural (W.Buffer_Length))
               else 0);
            Message : String (1 .. Length)
              with Import, Address => Buffers (Runner).Bytes'Address;
         begin
            Handler (W.Identifier, Status, Message, Failed, W.Closed);
         end;
      end if;
   end Run;

   -----------------
   -- Runner_Task --
   -----------------

   task body Runner_Task is
   begin
      loop
         Slots.Next (Index);
         begin
            Run (Index);
         exception
            when others =>
               Slots.Mark_Sent (Index);
         end;
         Slots.Finish (Index);
      end loop;
   end Runner_Task;

   ------------------------
   -- Set_Report_Handler --
   ------------------------

   procedure Set_Report_Handler (Handler : not null Report_Handler) is
   begin
      Petal.Runners.Handler := Handler;
   end Set_Report_Handler;

   -----------
   -- Slots --
   -----------

   protected body Slots is

      -------------
      -- Abandon --
      -------------

      procedure Abandon (Runner : Runner_Index) is
      begin
         if State (Runner) = Done then
            State (Runner) := Free;
         elsif State (Runner) /= Free then
            Abandoned (Runner) := True;
         end if;
      end Abandon;

      ------------
      -- Assign --
      ------------

      procedure Assign (Runner : Runner_Index) is
      begin
         State (Runner) := Assigned;
         Sent (Runner) := False;
      end Assign;

      ---------------
      -- Available --
      ---------------

      function Available return Boolean is
      begin
         return (for some S of State => S = Free);
      end Available;

      -----------
      -- Claim --
      -----------

      procedure Claim (Runner : out Runner_Id) is
      begin
         Runner := No_Runner;
         for Index in State'Range loop
            if State (Index) = Free then
               State (Index) := Reserved;
               Abandoned (Index) := False;
               Runner := Index;
               return;
            end if;
         end loop;
      end Claim;

      ------------
      -- Finish --
      ------------

      procedure Finish (Runner : Runner_Index) is
      begin
         if Abandoned (Runner) or else Work (Runner).Identifier /= 0 then
            Abandoned (Runner) := False;
            State (Runner) := Free;
         else
            State (Runner) := Done;
         end if;
      end Finish;

      ---------------
      -- Mark_Sent --
      ---------------

      procedure Mark_Sent (Runner : Runner_Index) is
      begin
         Sent (Runner) := True;
      end Mark_Sent;

      ----------
      -- Next --
      ----------

      entry Next (for Runner in Runner_Index)
        when State (Runner) = Assigned
      is
      begin
         State (Runner) := Running;
      end Next;

      ---------------
      -- Wait_Done --
      ---------------

      entry Wait_Done (for Runner in Runner_Index)
        when State (Runner) = Done
      is
      begin
         State (Runner) := Free;
      end Wait_Done;

      ---------------
      -- Wait_Sent --
      ---------------

      entry Wait_Sent (for Runner in Runner_Index)
        when Sent (Runner)
      is
      begin
         null;
      end Wait_Sent;

   end Slots;

   -----------
   -- Start --
   -----------

   function Start
     (Endpoint   : Rose.Capabilities.Capability;
      Words      : Word_Array;
      Caps       : Rose.Capabilities.Capability_Array;
      Buffer     : System.Storage_Elements.Storage_Array;
      Releases   : Release_Array;
      Identifier : Rose.Objects.Capability_Identifier := 0)
      return Runner_Id
   is
      Runner : Runner_Id;
   begin
      Slots.Claim (Runner);
      if Runner = No_Runner then
         raise Program_Error with "Petal.Runners: no runner is free";
      end if;

      declare
         W : Work_Record renames Work (Runner);
      begin
         W.Endpoint := Endpoint;
         W.Word_Count := Words'Length;
         W.Words (0 .. Words'Length - 1) := Words;
         W.Cap_Count := Caps'Length;
         W.Caps (1 .. Caps'Length) := Caps;
         W.Buffer_Length := Buffer'Length;
         Buffers (Runner).Bytes (1 .. Buffer'Length) := Buffer;
         W.Release_Count := Releases'Length;
         W.Releases (1 .. Releases'Length) := Releases;
         W.Identifier := Identifier;
         W.Closed := False;
      end;

      Slots.Assign (Runner);
      if Tasks (Runner) = null then
         Tasks (Runner) := new Runner_Task (Runner);
      end if;

      --  The caller's caps stay its own, and it may delete them, once the
      --  command has the call.

      Slots.Wait_Sent (Runner);

      return Runner;
   end Start;

   ----------
   -- Wait --
   ----------

   procedure Wait
     (Runner : Runner_Id;
      Reply  : out Rose.Invocation.Invocation_Record;
      Buffer : out System.Storage_Elements.Storage_Array;
      Closed : out Boolean)
   is
      Length : constant Storage_Count :=
        Storage_Count'Min (Buffer'Length, Buffer_Size);
   begin
      Slots.Wait_Done (Runner);
      Reply := Work (Runner).Reply;
      Closed := Work (Runner).Closed;
      Buffer (Buffer'First .. Buffer'First + Length - 1) :=
        Buffers (Runner).Bytes (1 .. Length);
   end Wait;

end Petal.Runners;
