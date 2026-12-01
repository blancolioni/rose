with Ada.Text_IO;

with Rose.System_Calls;

with Petal.Command_Launch;
with Petal.Read;
with Petal.Session;
with Petal.Version;

procedure Rose.Core.Petal
  (Create_Signal  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class;
   Find_Command   : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
   Console        : in out Rose.Interfaces.Screens.Terminal
     .Terminal_Object'Class;
   Clock_Service  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Timer_Service  : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
   Rights_Service : in out Rose.Interfaces.Users.Rights.Rights_Object'Class;
   System_Directory : in out Rose.Interfaces.Files.Fixed_Directory
     .Fixed_Directory_Object'Class;
   Remote_Hosts_Service : in out Rose.Interfaces.Network.Remote_Hosts
     .Remote_Hosts_Object'Class;
   Status_Service : in out Rose.Interfaces.Network.Status
     .Status_Object'Class;
   User           : in out Rose.Interfaces.Users.User.User_Object'Class)
is
begin
   --  Petal gives its Create_Signal cap and the timer to the commands
   --  that have the Create_Signal and Timer_Service roles, so that they
   --  can wait (#1280). It binds network words and roles with the
   --  network's Remote_Hosts and Status (#1188).

   Rose.System_Calls.Use_Capabilities
     (Create_Signal => Create_Signal.Cap_Cap);
   Standard.Petal.Command_Launch.Set_Registry
     (Commands => Find_Command.Lookup_Cap,
      Terminal => Console.Terminal_Cap,
      Clock    => Clock_Service.Clock_Cap,
      Timer    => Timer_Service.Timer_Cap,
      Hosts    => Remote_Hosts_Service.Remote_Hosts_Cap,
      Status   => Status_Service.Status_Cap,
      Rights   => Rights_Service.Rights_Cap);

   Ada.Text_IO.Put_Line
     ("Rose petal, version "
      & Standard.Petal.Version.Version_Name);

   Standard.Petal.Session.Start (User);
   Standard.Petal.Session.Set_System
     (System_Directory.Fixed_Directory_Cap);
   Standard.Petal.Session.Run_Startup_File;
   Standard.Petal.Read.Reader_Loop;
end Rose.Core.Petal;
