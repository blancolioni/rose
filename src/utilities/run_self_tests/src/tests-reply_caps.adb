with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Invocation;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;

with Tests.Registry;

package body Tests.Reply_Caps is

   use type Rose.Capabilities.Capability;

   function Fail (Message : String) return Boolean;
   --  Report Message, and fail the test.

   function Launch
     (Operation : Rose.Capabilities.Capability;
      Bank      : Rose.Capabilities.Capability;
      Receive   : Natural;
      Received  : out Natural)
      return Rose.Capabilities.Capability;
   --  Call Operation, a Launch_Command_With_Interrupt cap, with Bank,
   --  receiving Receive of the two caps that its server replies with.
   --  Received is the number of caps that the reply says it brought. The
   --  result is the first of them, or the null cap if none came.

   function New_Cap
     (Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  A new cap, which the kernel gives the lowest free number: Bank's
   --  Get_Usage, bound by its endpoint id.

   ----------
   -- Fail --
   ----------

   function Fail (Message : String) return Boolean is
   begin
      Ada.Text_IO.Put (": " & Message);
      return False;
   end Fail;

   ------------
   -- Launch --
   ------------

   function Launch
     (Operation : Rose.Capabilities.Capability;
      Bank      : Rose.Capabilities.Capability;
      Receive   : Natural;
      Received  : out Natural)
      return Rose.Capabilities.Capability
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Received := 0;
      Rose.System_Calls.Initialize_Send (Params, Operation);
      Rose.System_Calls.Send_Cap (Params, Bank);
      Rose.System_Calls.Receive_Caps (Params, Receive);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error) then
         return Rose.Capabilities.Null_Capability;
      end if;

      Received := Rose.Invocation.Sent_Cap_Count (Params);
      return (if Received > 0 then Params.Caps (0)
              else Rose.Capabilities.Null_Capability);
   end Launch;

   -------------
   -- New_Cap --
   -------------

   function New_Cap
     (Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is (Rose.System_Calls.Bound_Cap
         (Bank, Rose.Interfaces.Storage.Bank.Get_Usage_Endpoint));

   ---------------------
   -- Reply_Caps_Test --
   ---------------------

   function Reply_Caps_Test return Boolean is
      use Rose.Capabilities;

      Bank      : constant Capability := Rose.System_Calls.Own_Bank.Cap;
      Operation : Capability := Null_Capability;
      Fillers   : Capability_Array (1 .. 64) := (others => Null_Capability);
      Count     : Natural := 0;
      Run       : Natural := 0;
      Received  : Natural;
      Base      : Capability;
      Asked     : Capability;
      Next      : Capability;
      Last      : Capability;

      function Finish (Result : Boolean) return Boolean;
      --  Delete the caps that the test made, and return Result.

      ------------
      -- Finish --
      ------------

      function Finish (Result : Boolean) return Boolean is
      begin
         for Cap of Fillers (1 .. Count) loop
            if Cap /= Null_Capability then
               Rose.System_Calls.Delete_Cap (Cap);
            end if;
         end loop;
         if Operation /= Null_Capability then
            Rose.System_Calls.Delete_Cap (Operation);
         end if;
         return Result;
      end Finish;

   begin
      Ada.Text_IO.Put ("Reply caps test");

      if Bank = Null_Capability then
         return Fail ("no bank of its own");
      end if;

      --  A server's reply with two caps: Launch_Command_With_Interrupt
      --  gives the command's endpoint and its interrupt. The probe is
      --  launched as a command against a sub-bank, which the test
      --  destroys at the end, and that ends the probes (#895).

      Operation :=
        Rose.System_Calls.Bound_Cap
          (Rose.Interfaces.Processes.Launch.Client.Launch_Client
             (Tests.Registry.Launcher ("process_probe").all)
             .Get_Interface_Cap,
           Rose.Interfaces.Processes.Launch
             .Launch_Command_With_Interrupt_Endpoint);
      if Operation = Null_Capability then
         return Fail ("no Launch_Command_With_Interrupt");
      end if;

      declare
         Own_Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                      Rose.Interfaces.Storage.Bank.Client.From_Cap (Bank);
         Sub_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                      Own_Bank.Create_Sub_Bank (0, 0);
      begin

         --  The test frees cap numbers with Delete_Cap, which any process
         --  can do, with or without the Delete_Cap role (#1022). So it
         --  also runs when petal runs it without that role.

         --  Take the lowest free cap numbers until five in a row are
         --  consecutive. Then free those five: every number below the
         --  first of them is taken, and the five are free.

         while Run < 5 loop
            if Count = Fillers'Last then
               Sub_Bank.Destroy;
               return Finish (Fail ("no run of five free cap numbers"));
            end if;

            Count := Count + 1;
            Fillers (Count) := New_Cap (Bank);
            if Fillers (Count) = Null_Capability then
               Sub_Bank.Destroy;
               return Finish (Fail ("the bank's Get_Usage can't be bound"));
            end if;

            Run := (if Count > 1 and then Run > 0
                    and then Fillers (Count) = Fillers (Count - 1) + 1
                    then Run + 1 else 1);
         end loop;

         Base := Fillers (Count - 4);
         for Cap of Fillers (Count - 4 .. Count) loop
            Rose.System_Calls.Delete_Cap (Cap);
            Cap := Null_Capability;
         end loop;

         --  Receiving one of the reply's two caps brings one cap, and
         --  leaves the next number free.

         Asked := Launch (Operation, Sub_Bank.Bank_Cap, 1, Received);
         if Received /= 1 then
            Rose.System_Calls.Delete_Cap (Asked);
            Sub_Bank.Destroy;
            return Finish
              (Fail ("received" & Received'Image & " caps, asked for 1"));
         end if;

         Next := New_Cap (Bank);

         --  Receiving no caps brings none, and leaves the next number
         --  free.

         if Launch (Operation, Sub_Bank.Bank_Cap, 0, Received)
           /= Null_Capability
           or else Received /= 0
         then
            Rose.System_Calls.Delete_Cap (Asked);
            Rose.System_Calls.Delete_Cap (Next);
            Sub_Bank.Destroy;
            return Finish (Fail ("received caps without asking for any"));
         end if;

         Last := New_Cap (Bank);

         Rose.System_Calls.Delete_Cap (Asked);
         Rose.System_Calls.Delete_Cap (Next);
         Rose.System_Calls.Delete_Cap (Last);
         Sub_Bank.Destroy;
      end;

      if Asked /= Base then
         return Finish (Fail ("the cap asked for is not the lowest free"));
      elsif Next /= Base + 1 then
         return Finish (Fail ("caps that were not asked for took numbers"));
      elsif Last /= Base + 2 then
         return Finish (Fail ("caps that were not received took numbers"));
      end if;

      return Finish (True);
   end Reply_Caps_Test;

end Tests.Reply_Caps;
