with Rose.System_Calls;

with Rose.Core.Session_Client;
with Rose.Core.Window_Terminal_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;

with Text_Console.Serial;

with Surface_Console.Display;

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
   Resolver_Cap : Rose.Capabilities.Capability := Null_Cap;
   Http_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Stats_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Observing_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The session's caps, from the console supervisor, or null.

   Opener_Cap   : Rose.Capabilities.Capability := Null_Cap;
   --  The session's Window_Opener, which the console serves, for the
   --  windows' sessions (#1270). Set_Opener sets it.

   Terminal_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The console's own Terminal, which the display start script runs on,
   --  from Start_Session, or null before it. The server made it and keeps
   --  it, so it is never deleted here.

   Script_Bank_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The bank that the start script last ran in, or null (#1327).

   Start_Script_Name : constant String := "package-state/display/start";
   --  The user's display start script, as a path from home (ADR 0051,
   --  section 6).

   procedure Destroy_Script_Bank;
   --  Destroy the bank that the start script last ran in, if there is
   --  one, which ends whatever it left running.

   Max_Windows : constant := 64;
   --  As trellis's Trellis_Layout.Max_Windows (#1479), which also counts
   --  the console's own surface and the toolbar's, so trellis refuses a
   --  surface before every slot here is full.

   subtype Window_Slot is Positive range 1 .. Max_Windows;

   Opened : array (Window_Slot) of
     Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   --  The surfaces of the windows opened for the session, and of those
   --  opened for its commands (#1330), as clients, so that each loads its
   --  operations' caps once. A slot is free when its client has no cap.
   --  End_Session releases them: their programs end with the session's
   --  bank, and the display server can't see them go. A surface that was
   --  released already makes the release fail, which is ignored.

   procedure Drop (Cap : in out Rose.Capabilities.Capability);
   --  Delete Cap, if it is a cap, and make it null.

   procedure Forget (Slot : Window_Slot);
   --  Delete the caps of the surface in Slot, and free the slot, without
   --  releasing the surface: it is gone, or the caller has released it.

   procedure Forget_Released;
   --  Free the slots of surfaces that have been released. A program
   --  releases its surface when it ends, and the console isn't told (ADR
   --  0022, as amended by #1330). A released surface's caps fail, so ask
   --  each surface for its size.

   function Is_Free (Slot : Window_Slot) return Boolean;
   --  No surface is in Slot.

   procedure Release (Surface : Rose.Capabilities.Capability);
   --  Release Surface, if it is still a surface.

   procedure Take_Slot (Slot : out Window_Slot);
   --  A free slot for a new surface of the display server. If nobody is
   --  signed in, the console isn't on the display server, or every slot
   --  holds a surface that is still there, trace why, and raise
   --  Program_Error.

   procedure Open_On (Surface_Cap : out Rose.Capabilities.Capability);
   --  Make a surface of the display server, and launch window-terminal on
   --  it. Surface_Cap is the surface. If either fails, release the
   --  surface, if there is one, and raise.

   -------------------------
   -- Destroy_Script_Bank --
   -------------------------

   procedure Destroy_Script_Bank is
   begin
      if Script_Bank_Cap /= Null_Cap then
         declare
            Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Script_Bank_Cap);
         begin
            Bank.Destroy;
         exception
            when others =>

               --  The session's bank, and this one with it, has gone
               --  already.

               null;
         end;
         Script_Bank_Cap := Null_Cap;
      end if;
   end Destroy_Script_Bank;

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
      for Slot in Window_Slot loop
         if not Is_Free (Slot) then
            begin
               Opened (Slot).Release;
            exception
               when others =>
                  null;
            end;
            Forget (Slot);
         end if;
      end loop;

      --  A start script still waiting for its jobs ends with its bank.

      Destroy_Script_Bank;
      Terminal_Cap := Null_Cap;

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
      Drop (Resolver_Cap);
      Drop (Http_Cap);
      Drop (Stats_Cap);
      Drop (Observing_Cap);

      --  The server rescinds the Window_Opener; this is a copy of its
      --  cap, which it keeps.

      Opener_Cap := Null_Cap;
   end End_Session;

   ------------
   -- Forget --
   ------------

   procedure Forget (Slot : Window_Slot) is
   begin

      --  Forget, not Close: Close releases the surface first, which
      --  raises for one that is gone, and the console forgets only
      --  surfaces that are gone or that it has just released. With
      --  Close, the first sweep of a session's slots raised, so its
      --  ninth window never opened, and End_Session stopped at the
      --  first window it released (#1388).

      Rose.Interfaces.Screens.Surface.Client.Forget (Opened (Slot));
      Rose.Interfaces.Screens.Surface.Client.Open (Opened (Slot), Null_Cap);
   end Forget;

   ---------------------
   -- Forget_Released --
   ---------------------

   procedure Forget_Released is
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word;
   begin
      for Slot in Window_Slot loop
         if not Is_Free (Slot) then
            begin
               Opened (Slot).Get_Size (Width, Height);
            exception
               when others =>
                  Text_Console.Serial.Trace
                    ("window: forgetting a closed window");
                  Forget (Slot);
            end;
         end if;
      end loop;
   end Forget_Released;

   -----------------
   -- Has_Session --
   -----------------

   function Has_Session return Boolean is
   begin
      return User_Cap /= Null_Cap and then System_Cap /= Null_Cap;
   end Has_Session;

   -------------
   -- Is_Free --
   -------------

   function Is_Free (Slot : Window_Slot) return Boolean is
     (Rose.Interfaces.Screens.Surface.Client.Get_Interface_Cap
        (Opened (Slot)) = Null_Cap);

   ----------
   -- Open --
   ----------

   procedure Open is
      Slot        : Window_Slot;
      Surface_Cap : Rose.Capabilities.Capability := Null_Cap;
   begin
      Take_Slot (Slot);

      begin
         Open_On (Surface_Cap);
      exception
         when others =>
            Text_Console.Serial.Trace ("window: the terminal didn't start");
            raise Program_Error with "the terminal didn't start";
      end;

      Rose.Interfaces.Screens.Surface.Client.Open
        (Opened (Slot), Surface_Cap);

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("window: open");
   end Open;

   -------------
   -- Open_On --
   -------------

   procedure Open_On (Surface_Cap : out Rose.Capabilities.Capability) is
   begin
      Surface_Cap := Null_Cap;
      Surface_Console.Display.Create_Surface (Surface_Cap);

      --  The terminal runs in a bank below the one that the supervisor
      --  gave for the session's windows, which is below the session's
      --  own: it ends with the session. It is given the session's
      --  Window_Opener, which its petal gives to the terminal command.

      declare
         Lookup  : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client :=
                     Rose.Interfaces.Commands.Lookup.Client.From_Cap
                       (Commands_Cap);
         Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                     Lookup.Find ("window-terminal");
         Windows : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Windows_Cap);
         Bank    : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Windows.Create_Sub_Bank (0, 0);
      begin
         Rose.Core.Window_Terminal_Client.Call
           (Endpoint         => Program.Launch_Command (Bank.Bank_Cap),
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Handle_Signal    => Rose.System_Calls.Handle_Signal_Capability,
            Rescind_Cap      => Rescind_Cap,
            Find_Command     => Commands_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Resolver_Service => Resolver_Cap,
            Http_Service     => Http_Cap,
            System_Statistics_Service => Stats_Cap,
            Observing_Service => Observing_Cap,
            Window_Service   => Opener_Cap,
            Surface          => Surface_Cap,
            User             => User_Cap);
      end;

   exception
      when others =>
         if Surface_Cap /= Null_Cap then
            Release (Surface_Cap);
         end if;
         raise;
   end Open_On;

   ------------------
   -- Open_Surface --
   ------------------

   procedure Open_Surface (Surface_Cap : out Rose.Capabilities.Capability) is
      Slot : Window_Slot;
   begin
      Surface_Cap := Null_Cap;
      Take_Slot (Slot);
      Surface_Console.Display.Create_Surface (Surface_Cap);

      Rose.Interfaces.Screens.Surface.Client.Open
        (Opened (Slot), Surface_Cap);

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("window: surface open");

   exception
      when Program_Error =>
         raise;
      when others =>
         Text_Console.Serial.Trace ("window: the display made no surface");
         raise Program_Error with "the display server made no surface";
   end Open_Surface;

   --------------------------
   -- Open_Toolbar_Surface --
   --------------------------

   procedure Open_Toolbar_Surface
     (Width       : Rose.Words.Word;
      At_End      : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;
      Surface_Cap : out Rose.Capabilities.Capability)
   is
      Slot : Window_Slot;
   begin
      Surface_Cap := Null_Cap;
      Take_Slot (Slot);
      Surface_Console.Display.Create_Toolbar_Surface
        (Width, At_End, Surface_Cap);

      Rose.Interfaces.Screens.Surface.Client.Open
        (Opened (Slot), Surface_Cap);

      Text_Console.Serial.Trace ("window: toolbar surface open");

   exception
      when Program_Error =>
         raise;
      when others =>
         Text_Console.Serial.Trace
           ("window: the display made no toolbar surface");
         raise Program_Error
           with "the display server made no toolbar surface";
   end Open_Toolbar_Surface;

   -----------------
   -- Open_Window --
   -----------------

   procedure Open_Window is
   begin
      Open;
   exception
      when others =>
         null;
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

   ----------------------
   -- Run_Start_Script --
   ----------------------

   procedure Run_Start_Script is
   begin
      if Terminal_Cap = Null_Cap
        or else not Has_Session
        or else not Surface_Console.Display.On_Display
      then
         return;
      end if;

      --  Ctrl+Alt+D can bring the console back only once every window is
      --  closed, so the last run has nothing on the display. A job of it
      --  without a window may still be running, and ends here.

      Destroy_Script_Bank;

      declare
         Lookup  : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client :=
                     Rose.Interfaces.Commands.Lookup.Client.From_Cap
                       (Commands_Cap);
         Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                     Lookup.Find ("session");
         Windows : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Windows_Cap);
         Bank    : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Windows.Create_Sub_Bank (0, 0);
      begin
         Script_Bank_Cap := Bank.Bank_Cap;

         --  Session's launch completes at once, and it runs petal
         --  afterwards (#586), so the console isn't held: the script's
         --  terminal lines call it for their windows.

         Rose.Core.Session_Client.Call
           (Endpoint         => Program.Launch_Command (Bank.Bank_Cap),
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Rescind_Cap      => Rescind_Cap,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Handle_Signal    => Rose.System_Calls.Handle_Signal_Capability,
            Find_Command     => Commands_Cap,
            Console          => Terminal_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Resolver_Service => Resolver_Cap,
            Http_Service     => Http_Cap,
            System_Statistics_Service => Stats_Cap,
            Observing_Service => Observing_Cap,
            Window_Service   => Opener_Cap,
            User             => User_Cap,
            Window           => Null_Cap,
            Startup          => Start_Script_Name,
            Interactive      => False);
      end;

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("display: start script");

   exception
      when others =>
         Text_Console.Serial.Trace
           ("display: the start script didn't start");
   end Run_Start_Script;

   --------------
   -- Set_Http --
   --------------

   procedure Set_Http (Http : Rose.Capabilities.Capability) is
   begin
      Http_Cap := Http;
   end Set_Http;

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

   -------------------
   -- Set_Observing --
   -------------------

   procedure Set_Observing (Observing : Rose.Capabilities.Capability) is
   begin
      Observing_Cap := Observing;
   end Set_Observing;

   ----------------
   -- Set_Opener --
   ----------------

   procedure Set_Opener (Opener : Rose.Capabilities.Capability) is
   begin
      Opener_Cap := Opener;
   end Set_Opener;

   ------------------
   -- Set_Resolver --
   ------------------

   procedure Set_Resolver (Resolver : Rose.Capabilities.Capability) is
   begin
      Resolver_Cap := Resolver;
   end Set_Resolver;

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

   --------------------
   -- Set_Statistics --
   --------------------

   procedure Set_Statistics (Statistics : Rose.Capabilities.Capability) is
   begin
      Stats_Cap := Statistics;
   end Set_Statistics;

   -------------------
   -- Start_Session --
   -------------------

   procedure Start_Session (Terminal : Rose.Capabilities.Capability) is
   begin
      Terminal_Cap := Terminal;
      Run_Start_Script;
   end Start_Session;

   ---------------
   -- Take_Slot --
   ---------------

   procedure Take_Slot (Slot : out Window_Slot) is
   begin
      Slot := Window_Slot'First;

      if not Has_Session then
         Text_Console.Serial.Trace ("window: nobody is signed in");
         raise Program_Error with "nobody is signed in";
      elsif not Surface_Console.Display.On_Display then
         Text_Console.Serial.Trace
           ("window: the console isn't on the display server");
         raise Program_Error with "the console isn't on the display server";
      end if;

      for Pass in 1 .. 2 loop
         for Index in Window_Slot loop
            if Is_Free (Index) then
               Slot := Index;
               return;
            end if;
         end loop;

         --  Every slot holds a surface: free those that have been
         --  released, and look again.

         if Pass = 1 then
            Forget_Released;
         end if;
      end loop;

      Text_Console.Serial.Trace ("window: too many windows");
      raise Program_Error with "too many windows";
   end Take_Slot;

end Surface_Console.Windows;
