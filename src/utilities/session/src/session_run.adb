with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Core.Petal_Client;

with Rose.Interfaces.Common.Resource.Client;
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
   Windows_Cap  : Rose.Capabilities.Capability := Null_Cap;

   procedure Release_Window;
   --  Release the terminal's window, which ends the terminal, and the
   --  session with it.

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
      Windows  : Rose.Capabilities.Capability)
   is
   begin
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
      Windows_Cap := Windows;
   end Keep;

   --------------------
   -- Release_Window --
   --------------------

   procedure Release_Window is
      Window : Rose.Interfaces.Common.Resource.Client.Resource_Client :=
                 Rose.Interfaces.Common.Resource.Client.From_Cap (Window_Cap);
   begin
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
         Bank    : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Own.Create_Sub_Bank (0, 0);
      begin

         --  Petal's roles and its User argument, as the console
         --  supervisor gives them (#526, #1280, #1188, #1270, #300). The call
         --  returns when petal logs out.

         Rose.Core.Petal_Client.Call
           (Endpoint         => First.Launch_Command (Bank.Bank_Cap),
            Standard_Input   => Console.Get_Read_Cap,
            Standard_Output  => Console.Get_Write_Cap,
            Standard_Error   => Console.Get_Write_Cap,
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Rescind_Cap      => Rose.System_Calls.Rescind_Cap_Capability,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Find_Command     => Commands_Cap,
            Console          => Console_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Resolver_Service => Resolver_Cap,
            Window_Service   => Windows_Cap,
            User             => User_Cap);
      end;
      Release_Window;

   exception
      when others =>
         Release_Window;
   end Run;

end Session_Run;
