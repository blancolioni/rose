with Ada.Text_IO;
with System;

with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.Shared_Regions;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.System_Calls.Server;
with Rose.Words;

with Rose.Interfaces.Processes.Interrupt_Probe.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Process_Control.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;

package body Suspended_Holder is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;
   use type System.Address;

   Page_Size : constant := 4096;

   Server_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#1074_0000_0000_0B02#;
   --  The endpoint that the probe calls. It is this process's alone, so
   --  any id will do.

   Still_Spins : constant := 20_000_000;
   Go_Spins    : constant := 2_000_000_000;
   --  How many times the count is read to see that it stays still, and
   --  at most to see that it moves. This process has no timer, so it
   --  waits by reading the count, and the probe runs when this process's
   --  time is up.

   Context : Rose.Server.Server_Context;

   type Holder_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Holder_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Holder_Object);

   The_Holder : aliased Holder_Object;

   Control : Rose.Interfaces.Processes.Process_Control.Client
     .Process_Control_Client;
   --  The probe's launcher cap.

   Counted_Address : System.Address := System.Null_Address;
   --  Where this process maps the region that the probe counts in.

   Last_Count : Rose.Words.Word_32 := 0;
   --  The count when the probe was last suspended.

   procedure Check (Name : String; Ok : Boolean);
   --  Write the check Name, and ok or FAIL.

   function Count return Rose.Words.Word_32;
   --  The probe's count.

   function Moves return Boolean;
   --  True if the count goes past Last_Count within Go_Spins reads.

   function Stays_Still return Boolean;
   --  True if the count stays at Last_Count for Still_Spins reads.

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Ada.Text_IO.Put_Line
        ("hold_suspended: " & Name & ": " & (if Ok then "ok" else "FAIL"));
   end Check;

   -----------
   -- Count --
   -----------

   function Count return Rose.Words.Word_32 is
      Value : Rose.Words.Word_32
        with Import, Volatile, Address => Counted_Address;
   begin
      return Value;
   end Count;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server (Launch : Rose.Capabilities.Capability) is
      Create      : constant Rose.Capabilities.Capability :=
                      Rose.System_Calls.Create_Endpoint_Capability;
      Entry_Cap   : Rose.Capabilities.Capability;
      Receive_Cap : Rose.Capabilities.Capability;
      Launcher    : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Bank        : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
      Probe       : Rose.Interfaces.Processes.Interrupt_Probe.Client
        .Interrupt_Probe_Client;
      Params      : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.Interfaces.Processes.Restorable.Server
        .Attach (Context, The_Holder'Access);

      Entry_Cap :=
        Rose.System_Calls.Server.Create_Endpoint (Create, Server_Endpoint);
      Receive_Cap :=
        Rose.System_Calls.Server.Create_Receive_Cap (Create, Server_Endpoint);
      if Entry_Cap = Rose.Capabilities.Null_Capability
        or else Receive_Cap = Rose.Capabilities.Null_Capability
      then
         Check ("an endpoint for the probe", False);
         return;
      end if;

      Rose.Interfaces.Storage.Bank.Client.Open
        (Bank, Rose.System_Calls.Own_Bank.Cap);
      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch);

      declare
         Region   : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                      Bank.Reserve_Storage (Page_Size);
         Launched : Rose.Interfaces.Processes.Process_Control
           .Process_Control_Object'Class :=
             Launcher.Launch (Rose.System_Calls.Own_Bank.Cap);
      begin
         Counted_Address := Rose.Shared_Regions.Map (Region);
         Rose.Interfaces.Processes.Process_Control.Client.Open
           (Control, Launched.Process_Control_Cap);
         Probe.Open (Launched.Published_Interface);
         Probe.Count (Region.Region_Access_Cap, Entry_Cap);
      end;

      --  The probe waits for this reply. It is suspended first, so the
      --  reply is held for it, and the checkpoint saves it so.

      Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
      Rose.System_Calls.Expect_Buffer (Params);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         Check ("a call from the probe", False);
         return;
      end if;

      Control.Suspend;
      declare
         Reply : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Reply (Reply, Params.Reply_Cap);
         Rose.System_Calls.Invoke_Capability (Reply);
      end;

      Check ("the suspended probe stays still", Stays_Still);
   exception
      when others =>
         Check ("the probe was launched and suspended", False);
   end Create_Server;

   -----------
   -- Moves --
   -----------

   function Moves return Boolean is
   begin
      for I in 1 .. Go_Spins loop
         if Count /= Last_Count then
            return True;
         end if;
      end loop;
      return False;
   end Moves;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
   begin
      if Counted_Address = System.Null_Address then
         Check ("restored: no probe to check", False);
         return;
      end if;

      Check ("restored: the probe is still suspended", Stays_Still);
      Control.Continue;
      Check ("restored: the continued probe counts", Moves);

      --  Suspended again, so that it uses no time until the next restore,
      --  which checks it the same way.

      Control.Suspend;
      Last_Count := Count;
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Stays_Still --
   -----------------

   function Stays_Still return Boolean is
   begin
      for I in 1 .. Still_Spins loop
         if Count /= Last_Count then
            return False;
         end if;
      end loop;
      return True;
   end Stays_Still;

end Suspended_Holder;
