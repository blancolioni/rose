with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with Rose.Capabilities;
with Rose.Command_Line.Launch_Client;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Common.Named.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Storage.Bank.Client;

with Tests.Registry;

package body Tests.Launch_Names is

   package Client renames Rose.Command_Line.Launch_Client;

   use type Rose.Capabilities.Capability;

   -----------------------
   -- Launch_Names_Test --
   -----------------------

   function Launch_Names_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      function Contains (Text, Part : String) return Boolean
      is (Ada.Strings.Fixed.Index (Text, Part) > 0);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Launch names test");

      if Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no cap set server)");
         return True;
      end if;

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
           Rose.Interfaces.Storage.Bank.Client.From_Cap
             (Rose.System_Calls.Own_Bank.Cap);
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Program   : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Tests.Registry.Launcher ("replaceable_test");
         Probe     : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
           Tests.Registry.Launcher ("swap_probe");
      begin

         --  Out of order, in another case, and with a role and a word that
         --  replaceable_test doesn't declare. The unknown cap is a copy of
         --  the clock's, which the command deletes.

         declare
            Call : Client.Launch_Call;
         begin
            Client.Start (Call, Program.Launch_Command (Test_Bank.Bank_Cap));
            Client.String_Argument (Call, "NAME", "named launch");
            Client.Cap_Argument
              (Call, "Rose.Tests.Unknown_Role", Tests.Registry.Clock);
            Client.Natural_Argument (Call, "Unknown_Word", 7);
            Client.Cap_Argument
              (Call, "caps.cap_set_service", Tests.Registry.Cap_Sets);
            Client.Cap_Argument
              (Call, "Caps.Create_Endpoint", Tests.Registry.Create_Endpoint);
            Client.Invoke (Call);

            declare
               Named : Rose.Interfaces.Common.Named.Client.Named_Client :=
                 Rose.Interfaces.Common.Named.Client.From_Cap
                   (Client.Cap_Result (Call, 0));
            begin
               --  replaceable_test's Name gives its name and the number of
               --  calls of Name before this one.

               declare
                  Got : constant String := Named.Name;
               begin
                  Check ("names out of order: got '" & Got & "'",
                         Got = "named launch 0");
               end;
            end;
         exception
            when E : Rose.Interfaces.Objects.Invocation_Error =>
               Check ("unknown names: "
                      & Ada.Exceptions.Exception_Message (E), False);
         end;

         --  A name sent twice, in different cases.

         declare
            Call : Client.Launch_Call;
         begin
            Client.Start (Call, Program.Launch_Command (Test_Bank.Bank_Cap));
            Client.Cap_Argument
              (Call, "Caps.Create_Endpoint", Tests.Registry.Create_Endpoint);
            Client.Cap_Argument
              (Call, "Caps.Cap_Set_Service", Tests.Registry.Cap_Sets);
            Client.String_Argument (Call, "Name", "first");
            Client.String_Argument (Call, "name", "second");
            Client.Invoke (Call);
            Check ("a repeated name was accepted", False);
         exception
            when E : Rose.Interfaces.Objects.Invocation_Error =>
               Check ("repeated name: "
                      & Ada.Exceptions.Exception_Message (E),
                      Contains
                        (Ada.Exceptions.Exception_Message (E), "twice"));
         end;

         --  A required argument that isn't sent.

         declare
            Call : Client.Launch_Call;
         begin
            Client.Start (Call, Probe.Launch_Command (Test_Bank.Bank_Cap));
            Client.Cap_Argument
              (Call, "Caps.Create_Endpoint", Tests.Registry.Create_Endpoint);
            Client.Cap_Argument
              (Call, "Target", Rose.Capabilities.Null_Capability);
            Client.Invoke (Call);
            Check ("a missing argument was accepted", False);
         exception
            when E : Rose.Interfaces.Objects.Invocation_Error =>
               Check ("missing argument: "
                      & Ada.Exceptions.Exception_Message (E),
                      Ada.Exceptions.Exception_Message (E)
                      = "missing argument Number");
         end;

         Test_Bank.Destroy;
      end;

      return Passed;

   exception
      when E : others =>
         Ada.Text_IO.Put
           (": raised " & Ada.Exceptions.Exception_Message (E));
         return False;
   end Launch_Names_Test;

end Tests.Launch_Names;
