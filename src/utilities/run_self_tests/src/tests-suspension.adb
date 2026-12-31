with Ada.Text_IO;
with System;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.Objects;
with Rose.Shared_Regions;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;

with Tests.Registry;

package body Tests.Suspension is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;

   Page_Size : constant := 4096;

   Server_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#1074_0000_0000_0B01#;
   --  The endpoint that the probe calls. It is this process's alone, so
   --  any id will do.

   Still_Wait : constant Duration := 0.2;
   --  How long the count has to stay the same to show that the probe is
   --  stopped. A probe that runs counts millions in that time.

   Go_Wait    : constant Duration := 5.0;
   --  How long a continued probe has to start counting again.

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

   ------------------
   -- Suspend_Test --
   ------------------

   function Suspend_Test return Boolean is
      Create : constant Rose.Capabilities.Capability :=
                 Rose.System_Calls.Create_Endpoint_Capability;
   begin
      Ada.Text_IO.Put ("Suspend test");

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
         Counted     : Rose.Words.Word_32
           with Import, Volatile, Address => Address;
         Control     : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
         Probe       : Rose.Interfaces.Processes.Interrupt_Probe.Client
           .Interrupt_Probe_Client;

         function Counts_Past (Value : Rose.Words.Word_32) return Boolean;
         --  True if the count goes past Value within Go_Wait.

         function Run return Boolean;
         --  The test itself, between launching the probe and destroying
         --  it.

         -----------------
         -- Counts_Past --
         -----------------

         function Counts_Past (Value : Rose.Words.Word_32) return Boolean is
            Waited : Duration := 0.0;
         begin
            while Counted <= Value loop
               if Waited >= Go_Wait then
                  return False;
               end if;
               delay 0.01;
               Waited := Waited + 0.01;
            end loop;
            return True;
         end Counts_Past;

         ---------
         -- Run --
         ---------

         function Run return Boolean is
            Params  : aliased Rose.Invocation.Invocation_Record;
            Stopped : Rose.Words.Word_32;
         begin
            Probe.Open (Control.Published_Interface);
            Probe.Count (Region.Region_Access_Cap, Entry_Cap);

            Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
            Rose.System_Calls.Expect_Buffer (Params);
            Rose.System_Calls.Invoke_Capability (Params);
            if Params.Control.Flags (Rose.Invocation.Error)
              or else Params.Reply_Cap = Rose.Capabilities.Null_Capability
            then
               return Fail ("no call from the probe");
            end if;

            --  The probe waits for this reply, and is suspended first, so
            --  the reply is held for it until it is continued.

            Control.Suspend;
            declare
               Reply : aliased Rose.Invocation.Invocation_Record;
            begin
               Rose.System_Calls.Initialize_Reply (Reply, Params.Reply_Cap);
               Rose.System_Calls.Invoke_Capability (Reply);
               if Reply.Control.Flags (Rose.Invocation.Error) then
                  return Fail ("the reply to a suspended probe failed");
               end if;
            end;

            delay Still_Wait;
            if Counted /= 0 then
               return Fail ("the probe ran while it was suspended");
            end if;

            Control.Continue;
            if not Counts_Past (0) then
               return Fail ("the continued probe didn't take its reply");
            end if;

            --  Suspended while it counts, it stops, and goes on from the
            --  same count.

            Control.Suspend;
            Stopped := Counted;
            delay Still_Wait;
            if Counted /= Stopped then
               return Fail ("the probe still counts after Suspend");
            end if;

            Control.Continue;
            if not Counts_Past (Stopped) then
               return Fail ("the probe doesn't count again after Continue");
            end if;

            return True;
         end Run;

      begin
         if Entry_Cap = Rose.Capabilities.Null_Capability
           or else Receive_Cap = Rose.Capabilities.Null_Capability
         then
            return Fail ("no endpoint");
         end if;

         return Result : constant Boolean := Run do
            Control.Destroy;
            Rose.Shared_Regions.Unmap (Address);
            Region.Release;
            Rose.System_Calls.Delete_Cap (Entry_Cap);
            Rose.System_Calls.Delete_Cap (Receive_Cap);
         end return;
      end;
   end Suspend_Test;

end Tests.Suspension;
