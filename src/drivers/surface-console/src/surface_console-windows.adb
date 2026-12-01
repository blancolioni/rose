with Rose.System_Calls;

with Rose.Core.Terminal_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Screens.Display.Client;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;

with Text_Console.Serial;

with Surface_Console.Display;
with Surface_Console.Screen;

package body Surface_Console.Windows is

   use type Rose.Capabilities.Capability;

   Null_Cap : Rose.Capabilities.Capability
     renames Rose.Capabilities.Null_Capability;

   User_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Commands_Cap : Rose.Capabilities.Capability := Null_Cap;
   Windows_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Rescind_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Clock_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Timer_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Rights_Cap   : Rose.Capabilities.Capability := Null_Cap;
   System_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Hosts_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Status_Cap   : Rose.Capabilities.Capability := Null_Cap;
   --  The session's caps, from the console supervisor, or null.

   Max_Windows : constant := 8;

   Opened : array (1 .. Max_Windows) of Rose.Capabilities.Capability :=
              (others => Null_Cap);
   --  The surfaces of the windows opened for the session. End_Session
   --  releases them: their terminals end with the session's bank, and the
   --  display server can't see them go. A window whose terminal released
   --  it already makes the release fail, which is ignored.

   procedure Drop (Cap : in out Rose.Capabilities.Capability);
   --  Delete Cap, if it is a cap, and make it null.

   procedure Release (Surface : Rose.Capabilities.Capability);
   --  Release Surface, if it is still a surface.

   ----------
   -- Drop --
   ----------

   procedure Drop (Cap : in out Rose.Capabilities.Capability) is
   begin
      if Cap /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Cap);
         Cap := Null_Cap;
      end if;
   end Drop;

   -----------------
   -- End_Session --
   -----------------

   procedure End_Session is
   begin
      for Window of Opened loop
         if Window /= Null_Cap then
            Release (Window);
            Drop (Window);
         end if;
      end loop;

      Drop (User_Cap);
      Drop (Commands_Cap);
      Drop (Windows_Cap);
      Drop (Rescind_Cap);
      Drop (Clock_Cap);
      Drop (Timer_Cap);
      Drop (Rights_Cap);
      Drop (System_Cap);
      Drop (Hosts_Cap);
      Drop (Status_Cap);
   end End_Session;

   -----------------
   -- Open_Window --
   -----------------

   procedure Open_Window is
      Display_Cap : constant Rose.Capabilities.Capability :=
                      Surface_Console.Display.Display_Server;
      Slot        : Natural := 0;
      Surface_Cap : Rose.Capabilities.Capability := Null_Cap;
   begin
      if Display_Cap = Null_Cap then
         return;
      elsif User_Cap = Null_Cap or else System_Cap = Null_Cap then
         Text_Console.Serial.Trace ("window: nobody is signed in");
         return;
      end if;

      for Index in Opened'Range loop
         if Opened (Index) = Null_Cap then
            Slot := Index;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Text_Console.Serial.Trace ("window: too many windows");
         return;
      end if;

      declare
         Display : Rose.Interfaces.Screens.Display.Client.Display_Client :=
                     Rose.Interfaces.Screens.Display.Client.From_Cap
                       (Display_Cap);
         Window  : Rose.Interfaces.Screens.Surface.Surface_Object'Class :=
                     Display.Create_Surface
                       (Surface_Console.Screen.Width,
                        Surface_Console.Screen.Height);
      begin
         Surface_Cap := Window.Surface_Cap;
      end;

      --  The terminal runs in a bank below the one that the supervisor
      --  gave for the session's windows, which is below the session's
      --  own: it ends with the session.

      declare
         Lookup  : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client :=
                     Rose.Interfaces.Commands.Lookup.Client.From_Cap
                       (Commands_Cap);
         Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                     Lookup.Find ("terminal");
         Windows : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Windows_Cap);
         Bank    : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Windows.Create_Sub_Bank (0, 0);
      begin
         Rose.Core.Terminal_Client.Call
           (Endpoint         => Program.Launch_Command (Bank.Bank_Cap),
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Rescind_Cap      => Rescind_Cap,
            Find_Command     => Commands_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Surface          => Surface_Cap,
            User             => User_Cap);
      end;

      Opened (Slot) := Surface_Cap;

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("window: open");

   exception
      when others =>
         if Surface_Cap /= Null_Cap then
            Release (Surface_Cap);
         end if;
         Text_Console.Serial.Trace ("window: the terminal didn't start");
   end Open_Window;

   -------------
   -- Release --
   -------------

   procedure Release (Surface : Rose.Capabilities.Capability) is
      Window : Rose.Interfaces.Screens.Surface.Client.Surface_Client :=
                 Rose.Interfaces.Screens.Surface.Client.From_Cap (Surface);
   begin
      Window.Release;
   exception
      when others =>
         null;
   end Release;

   -----------------
   -- Set_Network --
   -----------------

   procedure Set_Network
     (Hosts  : Rose.Capabilities.Capability;
      Status : Rose.Capabilities.Capability)
   is
   begin
      Hosts_Cap := Hosts;
      Status_Cap := Status;
   end Set_Network;

   ------------------
   -- Set_Services --
   ------------------

   procedure Set_Services
     (Clock  : Rose.Capabilities.Capability;
      Timer  : Rose.Capabilities.Capability;
      Rights : Rose.Capabilities.Capability;
      System : Rose.Capabilities.Capability)
   is
   begin
      Clock_Cap := Clock;
      Timer_Cap := Timer;
      Rights_Cap := Rights;
      System_Cap := System;
   end Set_Services;

   -----------------
   -- Set_Session --
   -----------------

   procedure Set_Session
     (User     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Rescind  : Rose.Capabilities.Capability)
   is
   begin
      End_Session;
      User_Cap := User;
      Commands_Cap := Commands;
      Windows_Cap := Windows;
      Rescind_Cap := Rescind;
   end Set_Session;

end Surface_Console.Windows;
