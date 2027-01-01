with Rose.Trace_Flags;
with Rose.Boot.Console;

with Rose.Signals;
with Rose.Words;

with Rose.Kernel.Capabilities.Processes;
with Rose.Kernel.Processes;
with Rose.Kernel.Processes.Debug;

package body Rose.Kernel.Capabilities.Meta is

   procedure Create_Endpoint
     (Params : Rose.Invocation.Invocation_Access);

   procedure Create_Signal_Cap
     (Params : Rose.Invocation.Invocation_Access);
   --  Make a signal cap for the caller's own bit in data word 0.

   procedure Declare_Members
     (Params : Rose.Invocation.Invocation_Access);
   --  The Create_Endpoint cap invoked without Recv_Caps: the data words
   --  are endpoint ids, Word_64_Words words each, the first an interface
   --  and the rest its members (Rose.Kernel.Processes.Declare_Members).

   procedure Derive_Capability
     (Params : Rose.Invocation.Invocation_Access);

   procedure Handle_Named_Signal
     (Params : Rose.Invocation.Invocation_Access);
   --  The caller handles the named signal in data word 0 (#1075), takes
   --  a pending Interrupt (#1664), ignores the signal (#1663), or
   --  suspends itself as Stop's default action would (#1622), as data
   --  word 1 says.

   ---------------------
   -- Create_Endpoint --
   ---------------------

   procedure Create_Endpoint
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Capabilities;
      use Rose.Invocation;
      Process_Id     : constant Rose.Kernel.Processes.Process_Id :=
                         Rose.Kernel.Processes.Current_Process_Id;
      Endpoint_Id    : Rose.Objects.Endpoint_Id;
      Local_Endpoint : Rose.Objects.Endpoint_Index  := 0;
      Identifier     : Rose.Objects.Capability_Identifier := 0;
      Receive_Cap    : Rose.Capabilities.Capability := Null_Capability;
      Endpoint_Cap   : Rose.Capabilities.Capability := Null_Capability;
   begin

      --  Without Recv_Caps, which registering an endpoint needs, the call
      --  declares the members of one of the caller's interfaces (ADR
      --  0075, section 2): a program that can register endpoints can
      --  declare them, with the same cap.

      if not Params.Control.Flags (Recv_Caps)
        and then Params.Control.Flags (Send_Words)
      then
         Declare_Members (Params);
         return;
      end if;

      if not Params.Control.Flags (Recv_Caps)
        or else not Params.Control.Flags (Send_Words)
      then
         Rose.Kernel.Processes.Return_Error
           (Params, Request_Error);
         return;
      end if;

      --  The endpoint's id, in Word_64_Words words, and the cap's
      --  identifier after it.

      Endpoint_Id := Rose.Objects.Endpoint_Id (Params.Data (0));

      if not Object_Fits_In_Word and then Params.Control.Last_Sent_Word >= 1
      then
         Endpoint_Id := Endpoint_Id
           + 2 ** 32 * Rose.Objects.Endpoint_Id (Params.Data (1));
      end if;

      if Params.Control.Last_Sent_Word >= Word_64_Words then
         Identifier :=
           Rose.Objects.Capability_Identifier (Params.Data (Word_64_Words));
      end if;

      if Endpoint_Id /= 0 then
         Local_Endpoint :=
           Rose.Kernel.Processes.Require_Endpoint
             (Process_Id, Endpoint_Id);
         if Local_Endpoint = 0 then
            Rose.Kernel.Processes.Debug.Put (Process_Id);
            Rose.Boot.Console.Put_Line (": out of endpoints");
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Out_Of_Endpoints);
            return;
         end if;
      end if;

      if Endpoint_Id = 0 or else Params.Control.Last_Recv_Cap > 0 then
         Receive_Cap := Rose.Kernel.Processes.Create_Cap (Process_Id);

         if Receive_Cap = Null_Capability then
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Out_Of_Capabilities);
            return;
         end if;

         if Rose.Kernel.Processes.Traces
           (Process_Id, Rose.Trace_Flags.Calls)
         then
            Rose.Kernel.Processes.Debug.Put (Process_Id);
            Rose.Boot.Console.Put
              (": new receive cap: ");
            Rose.Boot.Console.Put
              (Rose.Words.Word_8 (Receive_Cap));
            Rose.Boot.Console.New_Line;
         end if;

         Rose.Kernel.Processes.Set_Cap
           (Process_Id, Receive_Cap,
            Rose.Capabilities.Layout.Receive_Capability
              (Rose.Kernel.Processes.To_Object_Id (Process_Id),
               Local_Endpoint));
      end if;

      if Endpoint_Id /= 0 then
         Endpoint_Cap :=
           Rose.Kernel.Processes.Create_Endpoint_Cap
             (Process_Id, Endpoint_Id);

         if Endpoint_Cap = Null_Capability then
            if Receive_Cap /= Null_Capability then
               Rose.Kernel.Processes.Delete_Cap (Process_Id, Receive_Cap);
            end if;
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Out_Of_Capabilities);
            return;
         end if;

         if Log_Endpoint_Cap_Create
           or else Rose.Kernel.Processes.Traces
             (Process_Id, Rose.Trace_Flags.Calls)
         then
            Rose.Kernel.Processes.Debug.Put (Process_Id);
            Rose.Boot.Console.Put
              (": new endpoint cap: ");
            Rose.Boot.Console.Put
              (Rose.Words.Word_8 (Endpoint_Cap));
            Rose.Boot.Console.Put (" ep=");
            Rose.Boot.Console.Put (Rose.Words.Word_8 (Local_Endpoint));
            Rose.Boot.Console.Put ("/");
            Rose.Boot.Console.Put (Endpoint_Id);
            Rose.Boot.Console.Put (" id=");
            Rose.Boot.Console.Put (Natural (Identifier));
            Rose.Boot.Console.New_Line;
         end if;

         Rose.Kernel.Processes.Set_Cap
           (Process_Id, Endpoint_Cap,
            Rose.Capabilities.Layout.Endpoint_Capability
              (Rose.Kernel.Processes.To_Object_Id (Process_Id),
               Local_Endpoint, Identifier));
      end if;

      --  A receive-any cap (Endpoint_Id = 0) belongs to no registered
      --  endpoint, so there is nowhere to record it. Recording it at
      --  endpoint 0 wrote before the endpoint array, over the process's
      --  cap page addresses (#861).

      if Receive_Cap /= Null_Capability and then Local_Endpoint /= 0 then
         Rose.Kernel.Processes.Set_Receive_Cap
           (Process_Id, Local_Endpoint, Receive_Cap);
      end if;

      Params.Control.Last_Sent_Cap := 0;

      if Receive_Cap /= Null_Capability then
         Params.Caps (0) := Receive_Cap;
         if Endpoint_Cap /= Null_Capability then
            Params.Caps (1) := Endpoint_Cap;
            Params.Control.Last_Sent_Cap := 1;
         end if;
      else
         Params.Caps (0) := Endpoint_Cap;
      end if;

      Params.Control.Flags :=
        (Rose.Invocation.Reply     => True,
         Rose.Invocation.Send_Caps => True,
         others                    => False);

      Rose.Kernel.Processes.Set_Current_State
        (Process_Id, Rose.Kernel.Processes.Ready);

   end Create_Endpoint;

   -----------------------
   -- Create_Signal_Cap --
   -----------------------

   procedure Create_Signal_Cap
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Capabilities;
      use Rose.Invocation;
      Process_Id : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
      Signal_Cap : Rose.Capabilities.Capability;
   begin
      if not Params.Control.Flags (Send_Words)
        or else Params.Data (0)
          not in Rose.Words.Word (Rose.Kernel.Processes.Own_Signal'First)
            .. Rose.Words.Word (Rose.Kernel.Processes.Own_Signal'Last)
      then
         Rose.Kernel.Processes.Return_Error (Params, Request_Error);
         return;
      end if;

      Signal_Cap := Rose.Kernel.Processes.Create_Cap (Process_Id);
      if Signal_Cap = Null_Capability then
         Rose.Kernel.Processes.Return_Error (Params, Out_Of_Capabilities);
         return;
      end if;

      Rose.Kernel.Processes.Set_Cap
        (Process_Id, Signal_Cap,
         Rose.Capabilities.Layout.Capability_Layout'
           (Header  =>
              (Cap_Type   => Rose.Capabilities.Layout.Process_Cap,
               Endpoint   =>
                 Rose.Kernel.Capabilities.Processes.Signal_Process_Endpoint,
               others     => <>),
            Payload    =>
              Rose.Capabilities.Layout.Process_Payload
                (Rose.Kernel.Processes.To_Object_Id (Process_Id),
                 Rose.Objects.Capability_Identifier (Params.Data (0)))));

      Params.Control.Last_Sent_Cap := 0;
      Params.Caps (0) := Signal_Cap;
      Params.Control.Flags :=
        (Rose.Invocation.Reply     => True,
         Rose.Invocation.Send_Caps => True,
         others                    => False);

      Rose.Kernel.Processes.Set_Current_State
        (Process_Id, Rose.Kernel.Processes.Ready);
   end Create_Signal_Cap;

   ---------------------
   -- Declare_Members --
   ---------------------

   procedure Declare_Members
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Invocation;
      Process_Id : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
      Count      : constant Natural := Sent_Id_Count (Params.all);
      Ids        : Rose.Kernel.Processes.Endpoint_Id_Array (1 .. Count);
      Error      : Invocation_Error;
   begin
      for I in Ids'Range loop
         Ids (I) := Sent_Id (Params.all, I - 1);
      end loop;

      Rose.Kernel.Processes.Declare_Members (Process_Id, Ids, Error);

      if Error /= OK then
         Rose.Kernel.Processes.Return_Error (Params, Error);
         return;
      end if;

      Params.Control.Flags := (Reply => True, others => False);
      Rose.Kernel.Processes.Set_Current_State
        (Process_Id, Rose.Kernel.Processes.Ready);
   end Declare_Members;

   -----------------------
   -- Derive_Capability --
   -----------------------

   procedure Derive_Capability
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Capabilities;
      use Rose.Invocation;
      Process_Id : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
      New_Cap    : Rose.Capabilities.Capability;
      Error      : Invocation_Error;
   begin
      if not Params.Control.Flags (Send_Caps)
        or else not Params.Control.Flags (Recv_Caps)
      then
         Rose.Kernel.Processes.Return_Error
           (Params, Rose.Invocation.Invalid_Operation);
         return;
      end if;

      Rose.Kernel.Processes.Derive_Cap
        (Process_Id, Params.Caps (0), New_Cap, Error);

      if New_Cap = Null_Capability then
         Rose.Kernel.Processes.Return_Error (Params, Error);
         return;
      end if;

      Params.Control.Last_Sent_Cap := 0;
      Params.Caps (0) := New_Cap;
      Params.Control.Flags :=
        (Rose.Invocation.Reply     => True,
         Rose.Invocation.Send_Caps => True,
         others                    => False);

      Rose.Kernel.Processes.Set_Current_State
        (Process_Id, Rose.Kernel.Processes.Ready);
   end Derive_Capability;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
      Process_Id : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
   begin
      case Cap.Header.Endpoint is
         when Create_Endpoint_Endpoint =>
            Create_Endpoint (Params);

         when Create_Signal_Cap_Endpoint =>
            Create_Signal_Cap (Params);

         when Handle_Signal_Endpoint =>
            Handle_Named_Signal (Params);

         when Derive_Cap =>
            Derive_Capability (Params);
--           when Create_Page_Object_Cap_Endpoint =>
--              declare
--                 use Rose.Capabilities;
--                 use Rose.Invocation;
--                 use Rose.Words;
--                 Flags   : constant Word := Params.Data (2);
--                 New_Cap : constant Capability :=
--                             Rose.Kernel.Processes.Create_Cap;
--                 Page_Object : constant Rose.Objects.Page_Object_Id :=
--                                 Rose.Kernel.Processes.Get_Page_Object_Id
--                                   (Rose.Kernel.Processes.Current_Process_Id,
--                                    Params.Data (1));
--              begin
--                 if New_Cap = Null_Capability then
--                    Rose.Kernel.Processes.Return_Error
--                      (Rose.Invocation.Out_Of_Capabilities);
--                 else
--                    Rose.Kernel.Processes.Set_Cap
--                      (New_Cap,
--                       Rose.Capabilities.Layout.Make_Page_Object_Cap
--                         (Readable         => (Flags and 1) = 1,
--                          Writable         => (Flags and 2) = 2,
--                          To_Shared_Buffer => (Flags and 2) = 2,
--                          Page_Object      => Page_Object),
--                       Default => False);
--
--                    Params.Control.Flags :=
--                      (Reply => True, others => False);
--                    if Params.Control.Recv_Word_Count > 0 then
--                       Params.Control.Sent_Word_Count := 1;
--                       Params.Control.Recv_Word_Count := 0;
--                       Params.Control.Cap_Word_Count  := 1;
--                       Params.Data (1) := Word_32 (New_Cap);
--                    else
--                       Params.Control.Sent_Word_Count := 0;
--                    end if;
--                    Rose.Kernel.Processes.Set_Current_State
--                      (Rose.Kernel.Processes.Ready);
--                 end if;
--              end;

         when Receive_On_Any_Cap =>
            Rose.Kernel.Processes.Receive_Any
              (Rose.Kernel.Processes.Current_Process_Id,
               Params.all);

         when Get_Object_Id_Endpoint =>

            Params.Control.Flags :=
              (Rose.Invocation.Reply     => True,
               others                     => False);
            Rose.Invocation.Send_Object_Id (Params.all, Cap.Payload);
            Rose.Kernel.Processes.Set_Current_State
              (Process_Id, Rose.Kernel.Processes.Ready);

         when Rescind_Cap =>
            if Params.Control.Flags (Rose.Invocation.Send_Caps) then
               for Cap_Index in 0 .. Params.Control.Last_Sent_Cap loop
                  Rose.Kernel.Processes.Rescind_Cap
                    (Rose.Kernel.Processes.Current_Process_Id,
                     Params.Caps (Cap_Index));
               end loop;
               Params.Control.Flags :=
                 (Rose.Invocation.Reply     => True,
                  others                    => False);
            else
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Invalid_Operation);
            end if;

            Rose.Kernel.Processes.Set_Current_State
              (Process_Id, Rose.Kernel.Processes.Ready);

         when Delete_Cap =>
            if Params.Control.Flags (Rose.Invocation.Send_Caps) then
               for Cap_Index in 0 .. Params.Control.Last_Sent_Cap loop
                  Rose.Kernel.Processes.Discard_Cap
                    (Rose.Kernel.Processes.Current_Process_Id,
                     Params.Caps (Cap_Index));
               end loop;
               Params.Control.Flags :=
                 (Rose.Invocation.Reply     => True,
                  others                    => False);
            else
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Invalid_Operation);
            end if;

            Rose.Kernel.Processes.Set_Current_State
              (Process_Id, Rose.Kernel.Processes.Ready);

         when Exit_Process =>
            Rose.Kernel.Processes.Exit_Process (Process_Id);

         when others =>
            Rose.Kernel.Processes.Return_Error
              (Params, Rose.Invocation.Invalid_Endpoint);
      end case;
   end Handle;

   -------------------------
   -- Handle_Named_Signal --
   -------------------------

   procedure Handle_Named_Signal
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Invocation;
      use type Rose.Words.Word;
      use type Rose.Kernel.Processes.Process_Id;
      Process_Id : constant Rose.Kernel.Processes.Process_Id :=
                     Rose.Kernel.Processes.Current_Process_Id;
   begin
      --  Restored is the kernel's alone (#1077): it is handled by
      --  registering an endpoint for it. A handled Interrupt cancels the
      --  process's call (#1076).

      if not Params.Control.Flags (Send_Words)
        or else Params.Data (0)
          not in Rose.Words.Word (Rose.Signals.Interrupt_Signal)
               | Rose.Words.Word (Rose.Signals.Terminate_Signal)
               | Rose.Words.Word (Rose.Signals.Stop_Signal)
      then
         Rose.Kernel.Processes.Return_Error (Params, Request_Error);
         return;
      end if;

      if Params.Control.Last_Sent_Word >= 1
        and then Params.Data (1) = Ignore_Signal_Operation
      then

         --  Terminate can never be ignored (#1663).

         if Params.Data (0)
           = Rose.Words.Word (Rose.Signals.Terminate_Signal)
         then
            Rose.Kernel.Processes.Return_Error (Params, Request_Error);
            return;
         end if;

         Rose.Kernel.Processes.Ignore_Signal
           (Process_Id, Rose.Signals.Named_Signal (Params.Data (0)));
         Params.Control.Flags := (Reply => True, others => False);

      elsif Params.Control.Last_Sent_Word >= 1
        and then Params.Data (1) = Suspend_Signal_Operation
      then

         --  Stop's default action, taken by the process on itself
         --  (#1622). It is ready, so that it goes on from here with the
         --  reply when it is continued, but it isn't chosen until then.

         if Params.Data (0) /= Rose.Words.Word (Rose.Signals.Stop_Signal)
           or else Process_Id = Rose.Kernel.Processes.Idle_Process_Id
         then
            Rose.Kernel.Processes.Return_Error (Params, Request_Error);
            return;
         end if;

         Params.Control.Flags := (Reply => True, others => False);
         Rose.Kernel.Processes.Set_Suspended (Process_Id, True);

      elsif Params.Control.Last_Sent_Word >= 1
        and then Params.Data (1) /= Handle_Signal_Operation
      then

         --  A process that is computing asks whether an Interrupt has
         --  come, and takes it (#1664). Only Interrupt is left pending.

         if Params.Data (1) /= Take_Signal_Operation
           or else Params.Data (0)
             /= Rose.Words.Word (Rose.Signals.Interrupt_Signal)
         then
            Rose.Kernel.Processes.Return_Error (Params, Request_Error);
            return;
         end if;

         declare
            Taken : constant Boolean :=
                      Rose.Kernel.Processes.Take_Interrupt (Process_Id);
         begin
            Params.Control.Flags := (Reply => True, others => False);
            Rose.Invocation.Send_Word (Params.all, (if Taken then 1 else 0));
         end;
      else
         Rose.Kernel.Processes.Handle_Signal
           (Process_Id, Rose.Signals.Named_Signal (Params.Data (0)));
         Params.Control.Flags := (Reply => True, others => False);
      end if;
      Rose.Kernel.Processes.Set_Current_State
        (Process_Id, Rose.Kernel.Processes.Ready);
   end Handle_Named_Signal;

end Rose.Kernel.Capabilities.Meta;
