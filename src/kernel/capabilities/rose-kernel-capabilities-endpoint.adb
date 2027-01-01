with Rose.Trace_Flags;
with Rose.Words;

with Rose.Kernel.Processes;

with Rose.Kernel.Debug;

with Rose.Boot.Console;

with Rose.Kernel.Processes.Debug;

package body Rose.Kernel.Capabilities.Endpoint is

   procedure Send_To_Endpoint
     (Sender     : Rose.Kernel.Processes.Process_Id;
      Receiver   : Rose.Kernel.Processes.Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Index;
      Identifier : Rose.Objects.Capability_Identifier;
      Params     : Rose.Invocation.Invocation_Access);

   procedure Check_Receiver
     (Cap   : Rose.Capabilities.Layout.Capability_Layout;
      Error : out Rose.Invocation.Invocation_Error);
   --  Error is OK if Cap, an endpoint cap, names a registered endpoint of
   --  a process that takes calls, and why not otherwise.

   function Receiver_Is_Waiting
     (Sender   : Rose.Kernel.Processes.Process_Id;
      Receiver : Rose.Kernel.Processes.Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Boolean
   is (not Rose.Kernel.Processes.Is_Held (Receiver, Endpoint, Sender)
       and then Rose.Kernel.Processes.Is_Blocked_On_Endpoint
                  (Pid            => Receiver,
                   Endpoint_Index => Endpoint));
   --  True if Receiver waits to receive Sender's call on Endpoint, which
   --  is then delivered at once. A call to a process whose calls are held
   --  waits, as if the process were busy (ADR 0032).

   ----------
   -- Bind --
   ----------

   procedure Bind
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Kernel.Processes;
      use type Rose.Invocation.Invocation_Error;
      use type Rose.Objects.Endpoint_Index;
      Pid             : constant Rose.Kernel.Processes.Process_Id :=
                          Rose.Kernel.Processes.To_Process_Id
                            (Rose.Capabilities.Layout.Object_Of (Cap));
      Interface_Index : constant Rose.Objects.Endpoint_Index :=
                          Cap.Header.Endpoint;
      Error           : Rose.Invocation.Invocation_Error;
      Count           : constant Natural :=
                          Natural'Min (Sent_Id_Count (Params.all),
                                       Rose.Invocation.Max_Bind_Ids);
      Layouts         : Bound_Caps;
      Found           : Bound_Flags := (others => False);
   begin

      --  The interface cap is checked as a call through it would be, so
      --  that one that was rescinded, or whose grant was, binds nothing:
      --  the caps it would make take the endpoints' current counts, and
      --  would otherwise be valid (ADR 0075, section 1).

      Check_Receiver (Cap, Error);

      if Error = Rose.Invocation.OK
        and then not Is_Valid_Entry
          (Source_Cap => Cap, Destination_Process => Pid)
      then
         Error := Rose.Invocation.Invalid_Capability;
      end if;

      if Error /= Rose.Invocation.OK then
         Return_Error (Params, Error);
         return;
      end if;

      if not Has_Members (Pid, Interface_Index) then
         Return_Error (Params, Rose.Invocation.Invalid_Operation);
         return;
      end if;

      if Count = 0 then
         Return_Error (Params, Rose.Invocation.Request_Error);
         return;
      end if;

      for I in 0 .. Count - 1 loop
         declare
            Index  : constant Rose.Invocation.Capability_Index :=
                       Rose.Invocation.Capability_Index (I);
            Member : constant Rose.Objects.Endpoint_Index :=
                       Member_Index
                         (Pid, Interface_Index, Sent_Id (Params.all, I));
         begin
            if Member /= 0 then
               Layouts (Index) := Cap;
               Layouts (Index).Header.Endpoint := Member;
               Layouts (Index).Header.Single_Use := False;
               Layouts (Index).Header.Rescinded_Count :=
                 Endpoint_Rescinded_Count (Pid, Member);
               Found (Index) := True;
            end if;
         end;
      end loop;

      Reply_Bound (Params, Count, Layouts, Found);
   end Bind;

   --------------------
   -- Check_Receiver --
   --------------------

   procedure Check_Receiver
     (Cap   : Rose.Capabilities.Layout.Capability_Layout;
      Error : out Rose.Invocation.Invocation_Error)
   is
      use Rose.Kernel.Processes;
      Oid : constant Rose.Objects.Object_Id :=
              Rose.Capabilities.Layout.Object_Of (Cap);
      Pid : constant Rose.Kernel.Processes.Process_Id :=
              (if Rose.Objects.Is_Process_Object_Id (Oid)
               then Rose.Kernel.Processes.To_Process_Id (Oid)
               else Rose.Kernel.Processes.Null_Process_Id);
      Endpoint_Index : constant Rose.Objects.Endpoint_Index :=
                         Cap.Header.Endpoint;
   begin
      Error := Rose.Invocation.OK;

      if Pid = Null_Process_Id then
         Rose.Boot.Console.Put ("endpoint-cap: bad object id: ");
         Rose.Boot.Console.Put (Oid);
         Rose.Boot.Console.New_Line;
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      if not Is_Valid_Process_Id (Pid) then
         Rose.Boot.Console.Put ("endpoint-cap: bad pid ");
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.New_Line;
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      if not Is_Active_Process_Id (Pid) then
         Rose.Boot.Console.Put ("endpoint-cap: inactive pid ");
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.New_Line;
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      --  A retired process has handed its object id to its new version,
      --  and the caps that still reach it named the new version's
      --  launch-time object id (ADR 0032).

      if Is_Retired (Pid) then
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      --  A process that has ended is Killed until mem frees it
      --  (Exit_Process), and takes no calls meanwhile: a call would wait
      --  for ever. A named signal ends a process while others hold its
      --  caps (#1075).

      if Current_State (Pid) = Killed then
         Error := Rose.Invocation.Invalid_Capability;
         return;
      end if;

      if not Is_Valid_Endpoint_Index (Pid, Endpoint_Index) then
         Rose.Boot.Console.Put ("endpoint-cap: invalid endpoint ");
         Rose.Boot.Console.Put (Rose.Words.Word_8 (Endpoint_Index));
         Rose.Boot.Console.New_Line;
         Error := Rose.Invocation.Invalid_Endpoint;
         return;
      end if;
   end Check_Receiver;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Kernel.Processes;
      Oid : constant Rose.Objects.Object_Id :=
              Rose.Capabilities.Layout.Object_Of (Cap);
      Pid : constant Rose.Kernel.Processes.Process_Id :=
              (if Rose.Objects.Is_Process_Object_Id (Oid)
               then Rose.Kernel.Processes.To_Process_Id (Oid)
               else Rose.Kernel.Processes.Null_Process_Id);
      Endpoint_Index : constant Rose.Objects.Endpoint_Index :=
                         Cap.Header.Endpoint;
      Pausable       : constant Boolean :=
                         Rose.Invocation."="
                           (Rose.Invocation.Status (Params.all),
                            Rose.Invocation.Pausable);
      --  A pausable call is made as an open call whose slot is marked
      --  paused, and its caller waits for it (ADR 0006, section 5; #2482).
      Open_Call      : constant Boolean :=
                         Params.Control.Flags (Rose.Invocation.Open_Call)
                         or else Pausable;
      Number         : Rose.Objects.Call_Number := 0;
      Error          : Rose.Invocation.Invocation_Error;
      use type Rose.Invocation.Invocation_Error;
   begin
      Check_Receiver (Cap, Error);

      if Error /= Rose.Invocation.OK then
         Return_Error (Params, Error);
         return;
      end if;

      if not Params.Control.Flags (Rose.Invocation.Send) then
         Rose.Boot.Console.Put ("endpoint-cap: send flag not set");
         Rose.Boot.Console.New_Line;
         Rose.Kernel.Debug.Put_Call
           ("bad-call", Cap, Params.all);
         Return_Error (Params, Rose.Invocation.Invalid_Operation);
         return;
      end if;

      if not Rose.Kernel.Processes.Is_Valid_Entry
        (Source_Cap          => Cap,
         Destination_Process => Pid)
      then
         Return_Error (Params, Rose.Invocation.Invalid_Capability);
         return;
      end if;

      --  A call that the receiver would take now, lending a buffer that
      --  it has no shared slots for, fails before anything is made for
      --  it. A call that waits for the receiver is checked when the
      --  receiver takes it (Next_Blocked_Sender), and fails then (#1910).

      if Receiver_Is_Waiting (Current_Process_Id, Pid, Endpoint_Index)
        and then not Can_Lend_Buffer (Current_Process_Id, Pid, Params.all)
      then
         Return_Error (Params, Rose.Invocation.Request_Would_Block);
         return;
      end if;

      --  An open call needs a reply cap to be answered through, and a
      --  slot for its reply (#1068).

      if Open_Call
        and then not Params.Control.Flags (Rose.Invocation.Create_Reply_Cap)
      then
         Return_Error (Params, Rose.Invocation.Invalid_Operation);
         return;
      end if;

      --  A pausable call is one that the caller waits for, and it has
      --  at most one.

      if Pausable
        and then (Params.Control.Flags (Rose.Invocation.Open_Call)
                  or else not Params.Control.Flags (Rose.Invocation.Block)
                  or else Has_Paused_Call (Current_Process_Id))
      then
         Return_Error (Params, Rose.Invocation.Request_Error);
         return;
      end if;

      if Open_Call and then not Has_Free_Open_Call (Current_Process_Id) then
         Return_Error (Params, Rose.Invocation.Request_Would_Block);
         return;
      end if;

      if Params.Control.Flags (Rose.Invocation.Create_Reply_Cap) then
         Params.Reply_Cap := Create_Cap (Pid);

         if Rose.Capabilities.Is_Null (Params.Reply_Cap) then
            Rose.Kernel.Processes.Debug.Put (Pid);
            Rose.Boot.Console.Put (": out of caps while creating reply cap");
            Rose.Boot.Console.New_Line;
            Return_Error (Params, Rose.Invocation.Out_Of_Capabilities);
            return;
         end if;

         declare
            use Rose.Capabilities.Layout;
         begin

            --  The reply cap is for this call only: a reply through it
            --  after the caller has gone on to another call is dropped
            --  (#1076). An open call keeps its number in a slot of its
            --  own, and its caller doesn't wait for the reply (#1068).

            if Open_Call then
               Start_Open_Call (Current_Process_Id, Params.all, Number);
               if Pausable then
                  Mark_Paused (Current_Process_Id);
               end if;
            else
               Start_Call (Current_Process_Id, Number);
            end if;

            Set_Cap (Pid, Params.Reply_Cap,
                     Reply_Capability
                       (To_Object_Id (Current_Process_Id),
                        Identifier_Of (Cap),
                        Number));

            if Params.Control.Flags (Rose.Invocation.Block)
              and then not Open_Call
            then
               Wait_For_Reply (Rose.Kernel.Processes.Current_Process_Id);
            end if;
         end;
      end if;

      if (Rose.Kernel.Processes.Traces
            (Rose.Kernel.Processes.Current_Process_Id,
             Rose.Trace_Flags.Events)
          or else Rose.Kernel.Processes.Traces
            (Pid, Rose.Trace_Flags.Events))
        and then Rose.Kernel.Processes.Is_Command_Endpoint
                   (Pid, Endpoint_Index)
      then
         Rose.Kernel.Processes.Debug.Put
           (Rose.Kernel.Processes.Current_Process_Id);
         Rose.Boot.Console.Put (": trace: launch call sent to ");
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.New_Line;
      end if;

      Send_To_Endpoint
        (Sender     => Rose.Kernel.Processes.Current_Process_Id,
         Receiver   => Pid,
         Endpoint   => Endpoint_Index,
         Identifier => Rose.Capabilities.Layout.Identifier_Of (Cap),
         Params     => Params);

      --  An open call that the receiver took returns its number. One that
      --  failed frees its slot. One that waits for the receiver returns
      --  when the receiver takes it (Open_Call_Sent). A pausable call
      --  that the receiver took waits for its reply (Wait_Paused), unless
      --  it was paused at once.

      if Pausable then
         if Params.Control.Flags (Rose.Invocation.Error) then
            Cancel_Open_Call (Current_Process_Id);
         elsif Current_State (Current_Process_Id) = Ready then
            Get_Current_Invocation (Current_Process_Id, Params.all);
         end if;
      elsif Open_Call then
         if Params.Control.Flags (Rose.Invocation.Error) then
            Cancel_Open_Call (Current_Process_Id);
         elsif Is_Open_Call (Current_Process_Id, Number) then
            Get_Current_Invocation (Current_Process_Id, Params.all);
         elsif not Is_Sending_Open_Call (Current_Process_Id) then
            Return_Error (Params, Rose.Invocation.Out_Of_Capabilities);
         end if;
      end if;

   end Handle;

   ----------------------
   -- Send_To_Endpoint --
   ----------------------

   procedure Send_To_Endpoint
     (Sender     : Rose.Kernel.Processes.Process_Id;
      Receiver   : Rose.Kernel.Processes.Process_Id;
      Endpoint   : Rose.Objects.Endpoint_Index;
      Identifier : Rose.Objects.Capability_Identifier;
      Params     : Rose.Invocation.Invocation_Access)
   is
      Receiver_Blocked : constant Boolean :=
                           Receiver_Is_Waiting (Sender, Receiver, Endpoint);
   begin
      if Receiver_Blocked then
         Rose.Kernel.Processes.Send_To_Endpoint
           (From_Process_Id => Sender,
            To_Process_Id   => Receiver,
            Sender_Cap      => Params.Cap,
            Endpoint        => Endpoint,
            Identifier      => Identifier,
            Params          => Params.all);
      else
         if Params.Control.Flags (Rose.Invocation.Block) then
            Rose.Kernel.Processes.Wait_For_Receiver
              (Waiting_Process_Id   => Sender,
               Receiving_Process_Id => Receiver,
               Endpoint             => Endpoint,
               Identifier           => Identifier,
               Params               => Params.all);
         else
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Request_Would_Block);
         end if;
      end if;
   end Send_To_Endpoint;

end Rose.Kernel.Capabilities.Endpoint;
