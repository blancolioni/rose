with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Core.Petal_Client;
with Rose.Core.Prompt_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Common.Resource.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Users.User.Client;

package body Session_Run is

   Null_Cap : Rose.Capabilities.Capability
     renames Rose.Capabilities.Null_Capability;

   Console_Cap  : Rose.Capabilities.Capability := Null_Cap;
   User_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Window_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Commands_Cap : Rose.Capabilities.Capability := Null_Cap;
   Clock_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Timer_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Rights_Cap   : Rose.Capabilities.Capability := Null_Cap;
   System_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Hosts_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Status_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Resolver_Cap : Rose.Capabilities.Capability := Null_Cap;
   Http_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Stats_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Observe_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Viewing_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Zones_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Random_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Packages_Cap : Rose.Capabilities.Capability := Null_Cap;
   Layer_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Sink_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Windows_Cap  : Rose.Capabilities.Capability := Null_Cap;

   type String_Access is access constant String;
   Startup_Name     : String_Access;
   Interactive_Flag : Boolean := True;

   procedure Release_Window;
   --  Release the terminal's window, which ends the terminal, and the
   --  session with it.

   procedure Run_Prompt
     (Bank        : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Interpreter : Rose.Capabilities.Capability);
   --  Launch prompt, the terminal front end (#1554), in Bank, with the
   --  console and Interpreter, and wait in its call until it completes,
   --  when the user logs out. Nothing if Interpreter is null, as it is
   --  when petal isn't interactive (#1327).

   ----------
   -- Keep --
   ----------

   procedure Keep
     (Console  : Rose.Capabilities.Capability;
      User     : Rose.Capabilities.Capability;
      Window   : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Http     : Rose.Capabilities.Capability;
      Stats    : Rose.Capabilities.Capability;
      Observe  : Rose.Capabilities.Capability;
      Viewing  : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Random   : Rose.Capabilities.Capability;
      Packages : Rose.Capabilities.Capability;
      Layer    : Rose.Capabilities.Capability;
      Sink     : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Startup  : String;
      Interactive : Boolean)
   is
   begin
      Startup_Name := new String'(Startup);
      Interactive_Flag := Interactive;
      Console_Cap := Console;
      User_Cap := User;
      Window_Cap := Window;
      Commands_Cap := Commands;
      Clock_Cap := Clock;
      Timer_Cap := Timer;
      Rights_Cap := Rights;
      System_Cap := System;
      Hosts_Cap := Hosts;
      Status_Cap := Status;
      Resolver_Cap := Resolver;
      Http_Cap := Http;
      Stats_Cap := Stats;
      Observe_Cap := Observe;
      Viewing_Cap := Viewing;
      Zones_Cap := Zones;
      Random_Cap := Random;
      Packages_Cap := Packages;
      Layer_Cap := Layer;
      Sink_Cap := Sink;
      Windows_Cap := Windows;
   end Keep;

   --------------------
   -- Release_Window --
   --------------------

   procedure Release_Window is
      use type Rose.Capabilities.Capability;
      Window : Rose.Interfaces.Common.Resource.Client.Resource_Client :=
                 Rose.Interfaces.Common.Resource.Client.From_Cap (Window_Cap);
   begin

      --  The display start script's session has no window (#1327).

      if Window_Cap = Null_Cap then
         return;
      end if;
      Window.Release;
   exception
      when others =>
         null;
   end Release_Window;

   ---------
   -- Run --
   ---------

   procedure Run is
   begin
      declare
         Console : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client :=
                     Rose.Interfaces.Screens.Terminal.Client.From_Cap
                       (Console_Cap);
         User    : Rose.Interfaces.Users.User.Client.User_Client :=
                     Rose.Interfaces.Users.User.Client.From_Cap (User_Cap);

         --  The user's first program, petal (#525), against a bank below
         --  the session's own, which ends with the terminal.

         First   : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                     User.First_Process;
         Own     : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Rose.System_Calls.Own_Bank.Cap);
         Bank    : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Own.Create_Sub_Bank (0, 0);
         Interpreter : Rose.Capabilities.Capability;
      begin

         --  Petal's roles and its User argument, as the console
         --  supervisor gives them (#526, #1280, #1188, #1270, #300).
         --  Interactive, petal's call returns with the interpreter it
         --  serves, and prompt reads the user's lines for it until the
         --  user logs out (ADR 0063, #1576). Not interactive, it returns
         --  when the startup file has run, with no interpreter.

         Rose.Core.Petal_Client.Call
           (Endpoint         => First.Launch_Command (Bank.Bank_Cap),
            Standard_Input   => Console.Get_Read_Cap,
            Standard_Output  => Console.Get_Write_Cap,
            Standard_Error   => Console.Get_Write_Cap,
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Rescind_Cap      => Rose.System_Calls.Rescind_Cap_Capability,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Handle_Signal    => Rose.System_Calls.Handle_Signal_Capability,
            Find_Command     => Commands_Cap,
            Console          => Console_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Resolver_Service => Resolver_Cap,
            Http_Service     => Http_Cap,
            System_Statistics_Service => Stats_Cap,
            Observing_Service => Observe_Cap,
            Viewing_Kinds    => Viewing_Cap,
            Zones_Service    => Zones_Cap,
            Random_Service   => Random_Cap,
            Installed_Service => Packages_Cap,
            User_Packages    => Layer_Cap,
            Sink_Service     => Sink_Cap,
            Window_Service   => Windows_Cap,
            Accounting_Service => Rose.Capabilities.Null_Capability,
            User             => User_Cap,
            Startup          => Startup_Name.all,
            Interactive      => Interactive_Flag,
            Interpreter      => Interpreter);
         Run_Prompt (Bank, Interpreter);
      end;
      Release_Window;

   exception
      when others =>
         Release_Window;
   end Run;

   ----------------
   -- Run_Prompt --
   ----------------

   procedure Run_Prompt
     (Bank        : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Interpreter : Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Interpreter = Null_Cap then
         return;
      end if;

      declare
         Commands : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
      begin
         Rose.Interfaces.Commands.Lookup.Client.Open
           (Commands, Commands_Cap);

         declare
            Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class
              := Commands.Find ("prompt");
            Endpoint : constant Rose.Capabilities.Capability :=
                         Launcher.Launch_Command (Bank.Bank_Cap);
         begin
            if Endpoint = Null_Cap then
               return;
            end if;

            Rose.Core.Prompt_Client.Call
              (Endpoint      => Endpoint,
               Console       => Console_Cap,
               Handle_Signal => Rose.System_Calls.Handle_Signal_Capability,
               Interpreter   => Interpreter);
            Rose.System_Calls.Delete_Cap (Endpoint);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Rose.System_Calls.Delete_Cap (Endpoint);
         end;
      end;
   end Run_Prompt;

end Session_Run;
