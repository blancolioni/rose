with Rose.Server;
with Rose.System_Calls.Own_Bank;
with Rose.Timer_Waits;
with Rose.Words;

with Rose.Core.Login_Client;
with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Console_Lock.Client;
with Rose.Interfaces.Screens.Session_Lock.Server;
with Rose.Interfaces.Screens.Terminal;
with Rose.Interfaces.Time.Timer.Client;

package body Lock_Loop is

   use type Rose.Capabilities.Capability;

   Retry_Delay : constant Rose.Words.Word := 1_000;
   --  Milliseconds to wait before launching login again, after a launch
   --  or a call that failed, as the call to a login does after a
   --  restore.

   Context : Rose.Server.Server_Context;

   Console_Lock : Rose.Interfaces.Screens.Console_Lock.Client
     .Console_Lock_Client;
   Commands     : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   Timer        : Rose.Interfaces.Time.Timer.Client.Timer_Client;

   Terminal_Cap        : Rose.Capabilities.Capability := 0;
   --  The lock's terminal, which login is given.

   Timer_Interface_Cap : Rose.Capabilities.Capability := 0;
   Auth_Interface_Cap  : Rose.Capabilities.Capability := 0;
   --  Passed on to login.

   User_Name : String (1 .. 64);
   Name_Last : Natural := 0;
   --  The user of the session at the console, or none if Name_Last is 0.

   Pending : Boolean := False;
   --  A restore has come, and the lock prompt hasn't run since.

   type Restorable_Object is
     limited new Rose.Interfaces.Processes.Restorable.Server
       .Restorable_Interface
   with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   overriding procedure Restored (Item : in out Restorable_Object);

   type Session_Lock_Object is
     limited new Rose.Interfaces.Screens.Session_Lock.Server
       .Session_Lock_Interface
   with null record;

   overriding function Session_Lock_Cap
     (Item : in out Session_Lock_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Screens.Session_Lock.Server.Cap_Of (Context, Item));

   overriding procedure Set_User
     (Item : in out Session_Lock_Object;
      Name : String);

   overriding procedure Clear_User (Item : in out Session_Lock_Object);

   The_Restorable   : aliased Restorable_Object;
   The_Session_Lock : aliased Session_Lock_Object;

   procedure Run_Lock;
   --  The console is locked after a restore: ask for the session's user's
   --  password until it is right, and unlock it. With no session, unlock
   --  it at once.

   function Run_Login return Boolean;
   --  Launch login for the session's user, on the lock's terminal, and
   --  wait for it. True if the user gave their password; False if the
   --  launch failed, or the call did, as it does at a restore.

   ----------------
   -- Clear_User --
   ----------------

   overriding procedure Clear_User (Item : in out Session_Lock_Object) is
      pragma Unreferenced (Item);
   begin
      Name_Last := 0;
   end Clear_User;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Lock     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Auth     : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Screens.Console_Lock.Client.Open (Console_Lock, Lock);
      Rose.Interfaces.Commands.Lookup.Client.Open
        (Lock_Loop.Commands, Commands);
      Rose.Interfaces.Time.Timer.Client.Open (Lock_Loop.Timer, Timer);
      Timer_Interface_Cap := Timer;
      Auth_Interface_Cap := Auth;

      declare
         Terminal : constant Rose.Interfaces.Screens.Terminal
           .Terminal_Object'Class :=
             Rose.Interfaces.Screens.Console_Lock.Client.Lock_Terminal
               (Console_Lock);
      begin
         Terminal_Cap := Terminal.Terminal_Cap;
      end;

      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);
      Rose.Interfaces.Screens.Session_Lock.Server.Attach
        (Context, The_Session_Lock'Access);
      Control :=
        Rose.Interfaces.Screens.Session_Lock.Server.Cap_Of
          (Context, The_Session_Lock);
   end Create_Server;

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin
      Pending := True;
   end Restored;

   --------------
   -- Run_Lock --
   --------------

   procedure Run_Lock is
   begin

      --  The console locks itself at a restore. If it isn't locked now,
      --  this is the notice of a restore that came while the prompt was
      --  running, and the prompt has unlocked it since.

      if not Rose.Interfaces.Screens.Console_Lock.Client.Is_Locked
        (Console_Lock)
      then
         return;
      end if;

      --  With a session, only its user's password unlocks the console. A
      --  restore while login is asking ends that login, and locks the
      --  console again: login is launched again.

      if Name_Last > 0 then
         while not Run_Login loop
            Rose.Timer_Waits.Wait (Timer, Retry_Delay);
         end loop;
      end if;

      Rose.Interfaces.Screens.Console_Lock.Client.Unlock (Console_Lock);
   end Run_Lock;

   ---------------
   -- Run_Login --
   ---------------

   function Run_Login return Boolean is
      Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                   Rose.Interfaces.Commands.Lookup.Client.Find
                     (Commands, "login");
      Endpoint : constant Rose.Capabilities.Capability :=
                   Launcher.Launch_Command (Rose.System_Calls.Own_Bank.Cap);
      User     : Rose.Capabilities.Capability;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Login is launched against this process's own bank, so it ends
      --  with the lock. The call completes with the User interface of the
      --  user who gave the password, which the lock doesn't need.

      --  Without the sign-in surface, login asks at the terminal; the
      --  surface and login's libraries are given from #1703 (ADR 0067).

      Rose.Core.Login_Client.Call
        (Endpoint        => Endpoint,
         Console         => Terminal_Cap,
         Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
         Create_Signal   => Rose.System_Calls.Create_Signal_Capability,
         Handle_Signal   => Rose.System_Calls.Handle_Signal_Capability,
         Timer_Service   => Timer_Interface_Cap,
         Html_Library    => Rose.Capabilities.Null_Capability,
         Package_Library => Rose.Capabilities.Null_Capability,
         Auth            => Auth_Interface_Cap,
         User_Name       => User_Name (1 .. Name_Last),
         Sign_In         => Rose.Capabilities.Null_Capability,
         User            => User);
      Rose.System_Calls.Delete_Cap (Endpoint);

      if User = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.System_Calls.Delete_Cap (User);
      return True;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Rose.System_Calls.Delete_Cap (Endpoint);
         return False;
   end Run_Login;

   --------------
   -- Set_User --
   --------------

   overriding procedure Set_User
     (Item : in out Session_Lock_Object;
      Name : String)
   is
      pragma Unreferenced (Item);
   begin
      Name_Last := Natural'Min (Name'Length, User_Name'Length);
      User_Name (1 .. Name_Last) :=
        Name (Name'First .. Name'First + Name_Last - 1);
   end Set_User;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin

      --  The lock prompt runs between receives, so a restore notice is
      --  answered before it starts. While it runs, the supervisor's calls
      --  wait: they come only when a session starts or ends.

      loop
         Rose.Server.Receive_Message (Context);
         if Pending then
            Pending := False;
            Run_Lock;
         end if;
      end loop;
   end Start_Server;

end Lock_Loop;
