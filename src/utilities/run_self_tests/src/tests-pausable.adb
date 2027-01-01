with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Clock;
with Rose.Invocation;
with Rose.Objects;
with Rose.Shared_Regions;
with Rose.Signals;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;

with Tests.Registry;

package body Tests.Pausable is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;
   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;
   use type System.Storage_Elements.Storage_Offset;

   Page_Size : constant := 4096;

   Server_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#2482_0000_0000_0B01#;
   --  The endpoint that the probe calls. It is this process's alone, so
   --  any id will do.

   Call_Word : constant := 16#2482#;
   --  The data word that the probe's call carries.

   Go_Wait : constant Rose.Words.Word_64 := 5_000_000_000;
   --  How long, in nanoseconds, the probe has to do what it is asked.

   Queue_Wait : constant Rose.Words.Word_64 := 200_000_000;
   --  How long, in nanoseconds, the probe has to make its call, which
   --  waits for this process to receive it.

   --  This process spins on the clock while it waits, and never delays:
   --  a delay receives on every endpoint, and would take the probe's
   --  call.

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": " & Message);
      return False;
   end Fail;

   -------------------
   -- Pausable_Test --
   -------------------

   function Pausable_Test return Boolean is
      Create : constant Rose.Capabilities.Capability :=
                 Rose.System_Calls.Create_Endpoint_Capability;
   begin
      Ada.Text_IO.Put ("Pausable test");

      if Create = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no Create_Endpoint cap)");
         return True;
      elsif Tests.Registry.Bank = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no bank)");
         return True;
      end if;

      declare
         Launcher    : Rose.Interfaces.Processes.Launch.Launch_Object'Class
         renames Tests.Registry.Launcher ("process_probe").all;
         Bank        : Rose.Interfaces.Storage.Bank.Client.Bank_Client
         renames Tests.Registry.Bank_Client.all;
         Entry_Cap   : constant Rose.Capabilities.Capability :=
                         Rose.System_Calls.Server.Create_Endpoint
                           (Create, Server_Endpoint);
         Receive_Cap : constant Rose.Capabilities.Capability :=
                         Rose.System_Calls.Server.Create_Receive_Cap
                           (Create, Server_Endpoint);
         Region      : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                         Bank.Reserve_Storage (Page_Size);
         Address     : constant System.Address :=
                         Rose.Shared_Regions.Map (Region);
         Result      : Rose.Words.Word_32
           with Import, Volatile, Address => Address;
         Handled     : Rose.Words.Word_32
           with Import, Volatile, Address => Address + 4;
         Control     : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
         Probe       : Rose.Interfaces.Processes.Interrupt_Probe.Client
           .Interrupt_Probe_Client;
         Stop        : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;

         type Region_Word is (Result_Word, Handled_Word);

         function Becomes
           (Word  : Region_Word;
            Value : Rose.Words.Word_32)
            return Boolean;
         --  True if Word of the region is Value within Go_Wait.

         function Receive_Call
           (Block     : Boolean;
            Reply_Cap : out Rose.Capabilities.Capability)
            return Boolean;
         --  Receive the probe's call: True if it came, with Call_Word.

         procedure Reply (Reply_Cap : Rose.Capabilities.Capability;
                          Value     : Rose.Words.Word);
         --  Reply to the probe's call with Value.

         function Run return Boolean;
         --  The test itself, between launching the probe and destroying
         --  it.

         procedure Send (Signal_Cap : Rose.Capabilities.Capability);
         --  Invoke Signal_Cap, which sends its signal, and never waits.

         -------------
         -- Becomes --
         -------------

         function Becomes
           (Word  : Region_Word;
            Value : Rose.Words.Word_32)
            return Boolean
         is
            Until_Time : constant Rose.Words.Word_64 :=
                           Rose.Clock.Monotonic + Go_Wait;
         begin
            while (case Word is
                      when Result_Word  => Result,
                      when Handled_Word => Handled) /= Value
            loop
               if Rose.Clock.Monotonic >= Until_Time then
                  return False;
               end if;
            end loop;
            return True;
         end Becomes;

         ------------------
         -- Receive_Call --
         ------------------

         function Receive_Call
           (Block     : Boolean;
            Reply_Cap : out Rose.Capabilities.Capability)
            return Boolean
         is
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
            Rose.System_Calls.Receive_Words (Params, 1);
            Params.Control.Flags (Rose.Invocation.Block) := Block;
            Rose.System_Calls.Invoke_Capability (Params);
            Reply_Cap := Params.Reply_Cap;
            return not Params.Control.Flags (Rose.Invocation.Error)
              and then Params.Reply_Cap /= Rose.Capabilities.Null_Capability
              and then Params.Data (0) = Call_Word;
         end Receive_Call;

         -----------
         -- Reply --
         -----------

         procedure Reply (Reply_Cap : Rose.Capabilities.Capability;
                          Value     : Rose.Words.Word)
         is
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Reply (Params, Reply_Cap);
            Rose.System_Calls.Send_Word (Params, Value);
            Rose.System_Calls.Invoke_Capability (Params);
         end Reply;

         ---------
         -- Run --
         ---------

         function Run return Boolean is
            Reply_Cap : Rose.Capabilities.Capability;
         begin
            begin
               Stop := Control.Signal_Cap (Rose.Signals.Stop_Signal);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  return Fail ("the launcher gave no cap for Stop");
            end;

            Probe.Open (Control.Published_Interface);

            --  Taken, then paused: the handler runs, and the call waits
            --  on for its reply.

            Probe.Pausable_Call (Region.Region_Access_Cap, Entry_Cap);
            if not Receive_Call (True, Reply_Cap) then
               return Fail ("no call from the probe");
            end if;

            Send (Stop);
            if not Becomes (Handled_Word, 1) then
               return Fail ("Stop didn't pause the call");
            end if;
            if Result /= 0 then
               return Fail ("the paused call returned");
            end if;

            Reply (Reply_Cap, 16#2482_0001#);
            if not Becomes (Result_Word, 16#2482_0001#) then
               Ada.Text_IO.Put (Result'Image);
               return Fail ("the paused call didn't get its reply");
            end if;

            --  Queued, then withdrawn: the handler runs, and the call is
            --  made again, once.

            Probe.Pausable_Call (Region.Region_Access_Cap, Entry_Cap);
            declare
               Until_Time : constant Rose.Words.Word_64 :=
                              Rose.Clock.Monotonic + Queue_Wait;
            begin
               while Rose.Clock.Monotonic < Until_Time loop
                  null;
               end loop;
            end;
            Send (Stop);
            if not Becomes (Handled_Word, 1) then
               return Fail ("Stop didn't reach the queued call");
            end if;

            if not Receive_Call (True, Reply_Cap) then
               return Fail ("no call from the probe after Stop");
            end if;
            Reply (Reply_Cap, 16#2482_0002#);
            if not Becomes (Result_Word, 16#2482_0002#) then
               Ada.Text_IO.Put (Result'Image);
               return Fail ("the withdrawn call didn't get its reply");
            end if;

            if Receive_Call (False, Reply_Cap) then
               return Fail ("the withdrawn call was made twice");
            end if;

            return True;
         end Run;

         ----------
         -- Send --
         ----------

         procedure Send (Signal_Cap : Rose.Capabilities.Capability) is
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Signal_Cap);
            Rose.System_Calls.Invoke_Capability (Params);
         end Send;

      begin
         if Entry_Cap = Rose.Capabilities.Null_Capability
           or else Receive_Cap = Rose.Capabilities.Null_Capability
         then
            return Fail ("no endpoint");
         end if;

         return Passed : constant Boolean := Run do
            if Stop /= Rose.Capabilities.Null_Capability then
               Rose.System_Calls.Delete_Cap (Stop);
            end if;
            Control.Destroy;
            Rose.Shared_Regions.Unmap (Address);
            Region.Release;
            Rose.System_Calls.Delete_Cap (Entry_Cap);
            Rose.System_Calls.Delete_Cap (Receive_Cap);
         end return;
      end;
   end Pausable_Test;

end Tests.Pausable;
