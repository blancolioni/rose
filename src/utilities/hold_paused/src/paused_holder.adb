with Ada.Text_IO;
with System.Storage_Elements;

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
with Rose.Interfaces.Processes.Process_Control;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;

package body Paused_Holder is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;
   use type Rose.Words.Word_32;
   use type System.Storage_Elements.Storage_Offset;

   Page_Size : constant := 4096;

   Server_Endpoint : constant Rose.Objects.Endpoint_Id :=
                       16#2482_0000_0000_0B02#;
   --  The endpoint that the probe calls. It is this process's alone, so
   --  any id will do.

   Call_Word  : constant := 16#2482#;
   --  The data word that the probe's call carries.

   Reply_Word : constant := 16#2482_0003#;
   --  The data word of the reply.

   Still_Spins : constant := 20_000_000;
   Go_Spins    : constant := 2_000_000_000;
   --  How many times a word of the region is read to see that it stays
   --  the same, and at most to see that it changes. This process has no
   --  timer, so it waits by reading, and the probe runs when this
   --  process's time is up.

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

   Region_Address : System.Address := System.Null_Address;
   --  Where this process maps the region that the probe writes in.

   Held_Reply : Rose.Capabilities.Capability :=
                  Rose.Capabilities.Null_Capability;
   --  The reply cap of the probe's call, until the first restore.

   type Region_Word is (Result, Handled_Stop, Heard_Restore);
   --  The region's first three words, as the probe's Pausable_Call
   --  writes them: the call's result, and how many times its Stop and
   --  Restored handlers have run.

   procedure Check (Name : String; Ok : Boolean);
   --  Write the check Name, and ok or FAIL.

   function Reaches
     (Word  : Region_Word;
      Value : Rose.Words.Word_32)
      return Boolean;
   --  True if Word is Value within Go_Spins reads.

   function Stays
     (Word  : Region_Word;
      Value : Rose.Words.Word_32)
      return Boolean;
   --  True if Word stays Value for Still_Spins reads.

   function Value_Of (Word : Region_Word) return Rose.Words.Word_32;
   --  Word's value.

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Ada.Text_IO.Put_Line
        ("hold_paused: " & Name & ": " & (if Ok then "ok" else "FAIL"));
   end Check;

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
         Region_Address := Rose.Shared_Regions.Map (Region);
         Probe.Open (Launched.Published_Interface);
         Probe.Pausable_Call (Region.Region_Access_Cap, Entry_Cap);
      end;

      --  The probe's call waits for a reply that comes only after the
      --  first restore, so the checkpoint saves it waiting.

      Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else Params.Reply_Cap = Rose.Capabilities.Null_Capability
        or else Params.Data (0) /= Call_Word
      then
         Check ("a pausable call from the probe", False);
         return;
      end if;

      Held_Reply := Params.Reply_Cap;
      Check ("the probe's pausable call waits",
             Stays (Result, 0) and then Value_Of (Handled_Stop) = 0);
   exception
      when others =>
         Check ("the probe was launched and made its call", False);
   end Create_Server;

   -------------
   -- Reaches --
   -------------

   function Reaches
     (Word  : Region_Word;
      Value : Rose.Words.Word_32)
      return Boolean
   is
   begin
      for I in 1 .. Go_Spins loop
         if Value_Of (Word) = Value then
            return True;
         end if;
      end loop;
      return False;
   end Reaches;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Holder_Object) is
      pragma Unreferenced (Item);
   begin

      --  Only the first restore has a call to check. The later ones
      --  find the probe serving again.

      if Held_Reply = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Check ("restored: the probe heard of the restore while it waited",
             Reaches (Heard_Restore, 1));
      Check ("restored: the paused call hasn't returned",
             Value_Of (Result) = 0);

      declare
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Reply (Params, Held_Reply);
         Rose.System_Calls.Send_Word (Params, Rose.Words.Word'(Reply_Word));
         Rose.System_Calls.Invoke_Capability (Params);
         Held_Reply := Rose.Capabilities.Null_Capability;
      end;

      Check ("restored: the paused call gets its reply",
             Reaches (Result, Reply_Word));
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Stays --
   -----------

   function Stays
     (Word  : Region_Word;
      Value : Rose.Words.Word_32)
      return Boolean
   is
   begin
      for I in 1 .. Still_Spins loop
         if Value_Of (Word) /= Value then
            return False;
         end if;
      end loop;
      return True;
   end Stays;

   --------------
   -- Value_Of --
   --------------

   function Value_Of (Word : Region_Word) return Rose.Words.Word_32 is
      Value : Rose.Words.Word_32
        with Import, Volatile,
             Address => Region_Address
               + System.Storage_Elements.Storage_Offset
                   (Region_Word'Pos (Word) * 4);
   begin
      return Value;
   end Value_Of;

end Paused_Holder;
