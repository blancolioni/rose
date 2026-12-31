with Ada.Exceptions;
with Ada.Text_IO;

with Rose.System_Calls;

with Rose.Interfaces.Files.Directory;

with Tests.Registry;
with Tests.Suite;

procedure Rose.Core.Run_Self_Tests
  (Find_Command    : in out Rose.Interfaces.Commands.Lookup
    .Lookup_Object'Class;
   Clock_Service   : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Storage_Service : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
   Screen_Service  : in out Rose.Interfaces.Screens.Surface
     .Surface_Object'Class;
   Create_Signal   : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Cap_Set_Service : in out
     Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class;
   Replace_Process : in out Rose.Interfaces.Processes.Replacer
     .Replacer_Object'Class;
   Timer_Service   : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Remote_Hosts_Service : in out Rose.Interfaces.Network.Remote_Hosts
     .Remote_Hosts_Object'Class;
   Status_Service  : in out Rose.Interfaces.Network.Status
     .Status_Object'Class;
   Resolver_Service : in out Rose.Interfaces.Network.Resolver
     .Resolver_Object'Class;
   Http_Service    : in out Rose.Interfaces.Network.Http.Http_Object'Class;
   Leander_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Tests_Library   : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   User_Layers     : in out
     Rose.Interfaces.Packages.User_Layers.User_Layers_Object'Class)
is
   Self_Tests_Failed : exception;
   --  Raised when a test fails, so that the command fails, and its
   --  caller can tell (#460).

   Tests_Run    : Natural := 0;
   Tests_Passed : Natural := 0;

   function Image (X : Natural) return String;
   --  X, with no leading space.

   -----------
   -- Image --
   -----------

   function Image (X : Natural) return String is
      Text : constant String := Natural'Image (X);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

begin
   Tests.Registry.Set_Commands (Find_Command);
   Tests.Registry.Set_Clock (Clock_Service.Clock_Cap);
   Tests.Registry.Set_Bank (Storage_Service.Bank_Cap);
   Tests.Registry.Set_Screen (Screen_Service.Surface_Cap);
   Tests.Registry.Set_Cap_Sets (Cap_Set_Service.Constructor_Cap);
   Tests.Registry.Set_Bank_Cap_Sets (Cap_Set_Service.Bank_Constructor_Cap);
   Tests.Registry.Set_Replacer (Replace_Process.Replacer_Cap);
   Tests.Registry.Set_Timer (Timer_Service.Timer_Cap);
   Tests.Registry.Set_Remote_Hosts (Remote_Hosts_Service.Remote_Hosts_Cap);
   Tests.Registry.Set_Network_Status (Status_Service.Status_Cap);
   Tests.Registry.Set_Resolver (Resolver_Service.Resolver_Cap);
   Tests.Registry.Set_Http (Http_Service.Http_Cap);
   Tests.Registry.Set_Leander_Library (Leander_Library.Directory_Cap);
   Tests.Registry.Set_Tests_Library (Tests_Library.Directory_Cap);
   Tests.Registry.Set_User_Layers (User_Layers.User_Layers_Cap);
   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);

   Ada.Text_IO.Put_Line ("Starting tests");

   for Test of Tests.Suite.Test_Suite loop
      declare
         Success : Boolean;
      begin
         --  A test that raises fails, and the others still run (#724).

         begin
            Success := Test.all;
         exception
            when E : others =>
               Ada.Text_IO.Put
                 (": raised " & Ada.Exceptions.Exception_Name (E)
                  & ": " & Ada.Exceptions.Exception_Message (E));
               Success := False;
         end;
         Tests_Run := Tests_Run + 1;
         Ada.Text_IO.Set_Col (50);
         if Success then
            Ada.Text_IO.Put_Line ("PASS");
            Tests_Passed := Tests_Passed + 1;
         else
            Ada.Text_IO.Put_Line ("FAIL");
         end if;
      end;
   end loop;

   Ada.Text_IO.Put_Line
     ("Test result: tests " & Image (Tests_Run)
      & "; passed " & Image (Tests_Passed)
      & "; score " & Image (Tests_Passed * 100 / Tests_Run) & "%");

   if Tests_Passed < Tests_Run then
      raise Self_Tests_Failed with
        Image (Tests_Run - Tests_Passed) & " of " & Image (Tests_Run)
        & " self tests failed";
   end if;
end Rose.Core.Run_Self_Tests;
