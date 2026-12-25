with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.Signals;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Common.Named;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;

with Tests.Registry;

package body Tests.Interrupts is

   use type System.Address;
   use type System.Storage_Elements.Storage_Count;
   use type Rose.Capabilities.Capability;
   use Rose.Words;

   package Probes renames Rose.Interfaces.Processes.Interrupt_Probe.Client;

   Late_Fill  : constant := 16#EE#;
   Reply_Fill : constant := 16#AA#;
   --  What this process writes into a cancelled call's buffer, and into
   --  one whose call it answers. The probe fills its buffer with 16#50#.

   Server_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#1076_0000_0000_0B01#;

   Named_Endpoint  : constant Rose.Objects.Endpoint_Id :=
                       16#1076_0000_0000_0B02#;
   --  An interface that this process declares with one member, Common
   --  .Named's Name, so that the probe's generated Named client binds
   --  Name, and its first call comes here (#2206).
   --  The endpoint that the probes call. It is this process's alone, so
   --  any id will do.

   Interrupted : constant Rose.Words.Word_32 :=
                   Rose.Invocation.Invocation_Error'Pos
                     (Rose.Invocation.Interrupted);

   Client_Interrupted : constant Rose.Words.Word_32 := 16#100#;
   --  The probe's Outcome after Call_Named, when its generated client
   --  raised Rose.Interfaces.Objects.Interrupted.

   type Received_Call is
      record
         Reply  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
         Buffer : System.Address := System.Null_Address;
         Length : System.Storage_Elements.Storage_Count := 0;
      end record;
   --  A call that this process has received, and the buffer it lent.

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   procedure Fill
     (Call : Received_Call;
      Byte : System.Storage_Elements.Storage_Element);
   --  Write Byte into each byte of Call's buffer.

   function Receive
     (Receive_Cap : Rose.Capabilities.Capability)
      return Received_Call;
   --  Wait for a call on Receive_Cap's endpoint, and take its buffer.

   function Reply (Call : Received_Call) return Boolean;
   --  Answer Call, with nothing. True if the reply succeeded, as it does
   --  whether or not the caller is still waiting for it.

   procedure Send (Signal_Cap : Rose.Capabilities.Capability);
   --  Invoke Signal_Cap, which sends its signal, and never waits.

   function Send_Ignored
     (Signal_Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  As Send, and True if the kernel's reply says that the process
   --  ignores the signal, which was dropped (#1579).

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": ");
      Ada.Text_IO.Put (Message);
      return False;
   end Fail;

   ----------
   -- Fill --
   ----------

   procedure Fill
     (Call : Received_Call;
      Byte : System.Storage_Elements.Storage_Element)
   is
      Bytes : System.Storage_Elements.Storage_Array (1 .. Call.Length)
        with Import, Address => Call.Buffer;
   begin
      Bytes := (others => Byte);
   end Fill;

   --------------------
   -- Interrupt_Test --
   --------------------

   function Interrupt_Test return Boolean is
      Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Tests.Registry.Launcher ("process_probe").all;

      Create      : constant Rose.Capabilities.Capability :=
                      Rose.System_Calls.Create_Endpoint_Capability;
      Entry_Cap   : Rose.Capabilities.Capability;
      Receive_Cap : Rose.Capabilities.Capability;
      Named_Cap   : Rose.Capabilities.Capability;
      Name_Cap    : Rose.Capabilities.Capability;
      Name_Receive_Cap : Rose.Capabilities.Capability;

      function Launch_Probe
        return Rose.Interfaces.Processes.Process_Control
          .Process_Control_Object'Class
      is (Launcher.Launch (Rose.System_Calls.Own_Bank.Cap));

      function Run return Boolean;
      --  The test itself, between making the endpoint and deleting it.

      ---------
      -- Run --
      ---------

      function Run return Boolean is
      begin

         --  A probe that doesn't handle Interrupt is ended by it, while
         --  this process holds its call.

         declare
            Control : Rose.Interfaces.Processes.Process_Control
              .Process_Control_Object'Class := Launch_Probe;
            Probe   : Probes.Interrupt_Probe_Client;
            Signal  : constant Rose.Capabilities.Capability :=
                        Control.Signal_Cap (Rose.Signals.Interrupt_Signal);
            Call    : Received_Call;
         begin
            Probe.Open (Control.Published_Interface);
            Probe.Call_Server (Entry_Cap, Handle => False);
            Call := Receive (Receive_Cap);

            if Call.Reply = Rose.Capabilities.Null_Capability
              or else Call.Length = 0
            then
               return Fail ("no call with a buffer from the probe");
            end if;

            if Send_Ignored (Signal) then
               return Fail ("the kernel said that the probe ignores"
                            & " Interrupt");
            end if;
            Fill (Call, Late_Fill);

            if not Reply (Call) then
               return Fail ("the reply to an ended probe failed");
            end if;

            begin
               Ada.Text_IO.Put (" " & Probe.Name);
               return Fail ("the probe answers after Interrupt");
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;

            Rose.System_Calls.Delete_Cap (Signal);
         end;

         --  A probe that handles Interrupt has its call cancelled.

         declare
            Control : Rose.Interfaces.Processes.Process_Control
              .Process_Control_Object'Class := Launch_Probe;
            Probe   : Probes.Interrupt_Probe_Client;
            Signal  : constant Rose.Capabilities.Capability :=
                        Control.Signal_Cap (Rose.Signals.Interrupt_Signal);
            First   : Received_Call;
            Second  : Received_Call;
         begin
            Probe.Open (Control.Published_Interface);
            Probe.Call_Server (Entry_Cap, Handle => True);
            First := Receive (Receive_Cap);

            if First.Reply = Rose.Capabilities.Null_Capability
              or else First.Length = 0
            then
               return Fail ("no call with a buffer from the probe");
            end if;

            Send (Signal);

            if Probe.Outcome /= Interrupted then
               return Fail ("the cancelled call returned"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
            end if;

            if Probe.Interrupt_Count /= 1 then
               return Fail ("the probe's handler ran"
                            & Rose.Words.Word_32'Image
                                (Probe.Interrupt_Count)
                            & " times");
            end if;

            --  The cancelled call's slot is held, so the next call's
            --  buffer is mapped somewhere else.

            Probe.Call_Server (Entry_Cap, Handle => True);
            Second := Receive (Receive_Cap);

            if Second.Reply = Rose.Capabilities.Null_Capability then
               return Fail ("no second call from the probe");
            end if;

            if Second.Buffer = First.Buffer then
               return Fail ("the cancelled call's slot was used again");
            end if;

            --  A late write into the cancelled call's buffer, and its
            --  reply, reach neither the probe nor its second call.

            Fill (First, Late_Fill);

            if not Reply (First) then
               return Fail ("the late reply failed");
            end if;

            Fill (Second, Reply_Fill);

            if not Reply (Second) then
               return Fail ("the reply to the second call failed");
            end if;

            if Probe.Outcome /= 0 then
               return Fail ("the second call returned"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
            end if;

            if Probe.Buffer_State /= 1 then
               return Fail ("the second call's buffer is wrong:"
                            & Rose.Words.Word_32'Image (Probe.Buffer_State));
            end if;

            --  Interrupt sent while the probe waits to receive reaches its
            --  handler as a message, and its next call goes through.

            Send (Signal);

            if Probe.Interrupt_Count /= 2 then
               return Fail ("an idle probe's handler ran"
                            & Rose.Words.Word_32'Image
                                (Probe.Interrupt_Count)
                            & " times");
            end if;

            if Probe.Name /= "probe" then
               return Fail ("the probe doesn't answer after Interrupt");
            end if;

            --  A call through a generated client that Interrupt cancels
            --  raises Rose.Interfaces.Objects.Interrupted, not
            --  Invocation_Error. The client binds Name from the
            --  interface that this process declared, and its first call
            --  is Name itself (#2206).

            Probe.Call_Named (Named_Cap);
            First := Receive (Name_Receive_Cap);

            if First.Reply = Rose.Capabilities.Null_Capability then
               return Fail ("no call from the probe's client");
            end if;

            Send (Signal);

            if Probe.Outcome /= Client_Interrupted then
               return Fail ("the probe's client gave"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
            end if;

            if not Reply (First) then
               return Fail ("the late reply to the client failed");
            end if;

            Rose.System_Calls.Delete_Cap (Signal);
            Control.Destroy;
         end;

         --  A probe that handles Interrupt and computes without making
         --  calls takes it with Take_Interrupt, and its calls afterwards
         --  aren't refused. Its handler isn't told again (#1664).

         declare
            Control : Rose.Interfaces.Processes.Process_Control
              .Process_Control_Object'Class := Launch_Probe;
            Probe   : Probes.Interrupt_Probe_Client;
            Signal  : constant Rose.Capabilities.Capability :=
                        Control.Signal_Cap (Rose.Signals.Interrupt_Signal);
            Call    : Received_Call;
         begin
            Probe.Open (Control.Published_Interface);
            Probe.Compute (Entry_Cap);
            Send (Signal);
            Call := Receive (Receive_Cap);

            if Call.Reply = Rose.Capabilities.Null_Capability then
               return Fail ("no call from the computing probe");
            end if;

            Fill (Call, Reply_Fill);

            if not Reply (Call) then
               return Fail ("the reply to the computing probe failed");
            end if;

            if Probe.Outcome /= 0 then
               return Fail ("the call after Take_Interrupt returned"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
            end if;

            if Probe.Took /= 1 then
               return Fail ("Take_Interrupt gave"
                            & Rose.Words.Word_32'Image (Probe.Took)
                            & ", not 1");
            end if;

            if Probe.Interrupt_Count /= 0 then
               return Fail ("the handler ran after Take_Interrupt");
            end if;

            Rose.System_Calls.Delete_Cap (Signal);
            Control.Destroy;
         end;

         --  A probe that ignores Interrupt isn't ended by it, and the call
         --  it is waiting in isn't cancelled. Terminate can't be ignored
         --  (#1663).

         declare
            Control : Rose.Interfaces.Processes.Process_Control
              .Process_Control_Object'Class := Launch_Probe;
            Probe   : Probes.Interrupt_Probe_Client;
            Signal  : constant Rose.Capabilities.Capability :=
                        Control.Signal_Cap (Rose.Signals.Interrupt_Signal);
            Call    : Received_Call;
         begin
            Probe.Open (Control.Published_Interface);

            if Probe.Ignore
                 (Rose.Words.Word_32 (Rose.Signals.Terminate_Signal)) /= 0
            then
               return Fail ("the probe could ignore Terminate");
            end if;

            if Probe.Ignore
                 (Rose.Words.Word_32 (Rose.Signals.Interrupt_Signal)) /= 1
            then
               return Fail ("the probe could not ignore Interrupt");
            end if;

            Probe.Call_Server (Entry_Cap, Handle => False);
            Call := Receive (Receive_Cap);

            if Call.Reply = Rose.Capabilities.Null_Capability
              or else Call.Length = 0
            then
               return Fail ("no call with a buffer from the ignoring probe");
            end if;

            if not Send_Ignored (Signal) then
               return Fail ("the kernel didn't say that the probe ignores"
                            & " Interrupt");
            end if;
            Fill (Call, Reply_Fill);

            if not Reply (Call) then
               return Fail ("the reply to the ignoring probe failed");
            end if;

            if Probe.Outcome /= 0 then
               return Fail ("the ignoring probe's call returned"
                            & Rose.Words.Word_32'Image (Probe.Outcome));
            end if;

            if Probe.Buffer_State /= 1 then
               return Fail ("the ignoring probe's buffer is wrong:"
                            & Rose.Words.Word_32'Image (Probe.Buffer_State));
            end if;

            if Probe.Interrupt_Count /= 0 then
               return Fail ("the ignoring probe was told of Interrupt");
            end if;

            Rose.System_Calls.Delete_Cap (Signal);
            Control.Destroy;
         end;

         return True;
      end Run;

   begin
      Ada.Text_IO.Put ("Interrupt test");

      if Create = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no Create_Endpoint cap)");
         return True;
      end if;

      Entry_Cap :=
        Rose.System_Calls.Server.Create_Endpoint (Create, Server_Endpoint);
      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap (Create, Server_Endpoint);
      Named_Cap :=
        Rose.System_Calls.Server.Create_Endpoint (Create, Named_Endpoint);
      Name_Cap :=
        Rose.System_Calls.Server.Create_Endpoint
          (Create, Rose.Interfaces.Common.Named.Name_Endpoint);
      Name_Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap
          (Create, Rose.Interfaces.Common.Named.Name_Endpoint);

      if Entry_Cap = Rose.Capabilities.Null_Capability
        or else Receive_Cap = Rose.Capabilities.Null_Capability
        or else Named_Cap = Rose.Capabilities.Null_Capability
        or else Name_Cap = Rose.Capabilities.Null_Capability
        or else Name_Receive_Cap = Rose.Capabilities.Null_Capability
      then
         return Fail ("no endpoint");
      end if;

      declare
         use type Rose.Invocation.Invocation_Error;
         Error : Rose.Invocation.Invocation_Error;
      begin
         Rose.System_Calls.Declare_Members
           (Named_Endpoint,
            (1 => Rose.Interfaces.Common.Named.Name_Endpoint),
            Error);
         if Error /= Rose.Invocation.OK then
            return Fail ("the Named interface can't be declared");
         end if;
      end;

      return Result : constant Boolean := Run do
         Rose.System_Calls.Delete_Cap (Entry_Cap);
         Rose.System_Calls.Delete_Cap (Receive_Cap);
         Rose.System_Calls.Delete_Cap (Named_Cap);
         Rose.System_Calls.Delete_Cap (Name_Cap);
         Rose.System_Calls.Delete_Cap (Name_Receive_Cap);
      end return;
   end Interrupt_Test;

   -------------
   -- Receive --
   -------------

   function Receive
     (Receive_Cap : Rose.Capabilities.Capability)
      return Received_Call
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
      Rose.System_Calls.Expect_Buffer (Params);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         return (others => <>);
      end if;

      return (Reply  => Params.Reply_Cap,
              Buffer => Params.Buffer_Address,
              Length => Params.Buffer_Length);
   end Receive;

   -----------
   -- Reply --
   -----------

   function Reply (Call : Received_Call) return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Reply (Params, Call.Reply);
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error);
   end Reply;

   ----------
   -- Send --
   ----------

   procedure Send (Signal_Cap : Rose.Capabilities.Capability) is
   begin
      if Send_Ignored (Signal_Cap) then
         null;
      end if;
   end Send;

   ------------------
   -- Send_Ignored --
   ------------------

   function Send_Ignored
     (Signal_Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Signal_Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Data (0) = 1;
   end Send_Ignored;

end Tests.Interrupts;
