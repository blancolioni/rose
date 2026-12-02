with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line.Launch_Client;
with Rose.Core.Pipe_Client;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Tests.Registry;

package body Tests.Stage is

   use Ada.Streams;
   use Ada.Strings.Unbounded;

   package Calls renames Rose.Command_Line.Launch_Client;

   function Launch
     (Name : String;
      Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability;
   --  Launch the command Name against Bank: its command endpoint.

   function Run (Bank : Rose.Capabilities.Capability) return Boolean;
   --  The test, with its processes in Bank.

   ------------
   -- Launch --
   ------------

   function Launch
     (Name : String;
      Bank : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
        Tests.Registry.Launcher (Name);
   begin
      return Program.Launch_Command (Bank);
   end Launch;

   ---------
   -- Run --
   ---------

   function Run (Bank : Rose.Capabilities.Capability) return Boolean is
      Passed : Boolean := True;
   begin
      declare
         Input    : Rose.Capabilities.Capability;
         Output   : Rose.Capabilities.Capability;
         Writer   : Rose.Interfaces.Streams.Releasable_Writer.Client
           .Releasable_Writer_Client;
         Reader   : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Echo     : Rose.Capabilities.Capability;
         Runner   : Rose.Capabilities.Capability;
         Got      : Unbounded_String;
      begin
         Rose.Core.Pipe_Client.Call
           (Endpoint        => Launch ("pipe", Bank),
            Create_Endpoint => Tests.Registry.Create_Endpoint,
            Input           => Input,
            Output          => Output);
         Writer.Open (Input);
         Reader.Open (Output);

         Echo := Launch ("echo", Bank);
         Runner := Launch ("stage", Bank);

         --  1. The command, and the pipe's writer to release when it
         --  ends.

         declare
            Call : Calls.Launch_Call;
         begin
            Calls.Start (Call, Runner);
            Calls.Cap_Argument (Call, "Command", Echo);
            Calls.Cap_Argument (Call, "Release", Input);
            Calls.Invoke (Call);
         end;

         --  2. Echo's launch call, as petal would make it: no words, so
         --  echo writes a line break.

         declare
            Call : Calls.Launch_Call;
         begin
            Calls.Start (Call, Runner);
            Calls.Cap_Argument
              (Call, "Streams.Standard_Output", Writer.Get_Write_Cap);
            Calls.Boolean_Argument (Call, "New_Line", True);
            Calls.Invoke (Call);
         end;

         --  Echo's output, up to the end of the stream.

         loop
            declare
               Buffer : Stream_Element_Array (1 .. 64);
               Last   : Stream_Element_Offset;
            begin
               Reader.Read (Buffer, Last);
               exit when Last < Buffer'First;
               for I in Buffer'First .. Last loop
                  Append (Got, Character'Val (Buffer (I)));
               end loop;
            end;
         end loop;

         if To_String (Got) /= (1 => ASCII.LF) then
            Ada.Text_IO.Put
              (": echo wrote" & Length (Got)'Image & " characters");
            Passed := False;
         end if;

         --  3. Echo's result.

         declare
            Call : Calls.Launch_Call;
         begin
            Calls.Start (Call, Runner);
            Calls.Invoke (Call);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Ada.Text_IO.Put (": waiting for echo failed");
               Passed := False;
         end;

         Reader.Close;
      end;

      --  A stage that isn't given a command.

      declare
         Call : Calls.Launch_Call;
      begin
         Calls.Start (Call, Launch ("stage", Bank));
         Calls.Invoke (Call);
         Ada.Text_IO.Put (": a stage with no command succeeded");
         Passed := False;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      return Passed;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Ada.Text_IO.Put (": a call failed");
         return False;
   end Run;

   ----------------
   -- Stage_Test --
   ----------------

   function Stage_Test return Boolean is
      Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
        Rose.Interfaces.Storage.Bank.Client.From_Cap
          (Rose.System_Calls.Own_Bank.Cap);
      Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
        Own.Create_Sub_Bank (0, 0);
      Result    : Boolean;
   begin
      Ada.Text_IO.Put ("Stage test");
      Result := Run (Test_Bank.Bank_Cap);
      Test_Bank.Destroy;
      return Result;
   end Stage_Test;

end Tests.Stage;
