with Rose.System_Calls;

with Rose.Core.Session_Client;
with Rose.Core.Window_Terminal_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Users.User.Client;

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
   Viewing_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Zones_Cap    : Rose.Capabilities.Capability := Null_Cap;
   Random_Cap   : Rose.Capabilities.Capability := Null_Cap;
   Packages_Cap : Rose.Capabilities.Capability := Null_Cap;
   Sink_Cap     : Rose.Capabilities.Capability := Null_Cap;
   Layer_Cap    : Rose.Capabilities.Capability := Null_Cap;
   --  The session's caps, from the console supervisor, or null. Layer_Cap
   --  is the user's own layer of packages (#2083).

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

   Overrides_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The user's own display settings, home/package-state/display/
   --  settings, as a Tree, found when the session last reached the
   --  display server, or null if the user has none (ADR 0068, section 3;
   --  #1326).

   procedure Find_Overrides;
   --  Find the user's own display settings in their home, and keep them
   --  in Overrides_Cap. If they aren't there, or can't be read, there
   --  are none.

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

   function Slot_Name (Slot : Window_Slot) return String;
   --  The name of the surface in Slot in the state (#1094).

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
      --  The display server forgets the user's settings first, before
      --  the session's Window_Opener is rescinded and the display locks
      --  (ADR 0068, section 3).

      if Overrides_Cap /= Null_Cap then
         Surface_Console.Display.Set_Overrides (Null_Cap);
         Drop (Overrides_Cap);
      end if;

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
      Drop (Viewing_Cap);
      Drop (Zones_Cap);
      Drop (Random_Cap);
      Drop (Packages_Cap);
      Drop (Sink_Cap);
      Drop (Layer_Cap);

      --  The server rescinds the Window_Opener; this is a copy of its
      --  cap, which it keeps.

      Opener_Cap := Null_Cap;
   end End_Session;


   --------------------
   -- Find_Overrides --
   --------------------

   procedure Find_Overrides is
      package Tree renames Rose.Interfaces.Common.Tree;
      package Tree_Client renames Rose.Interfaces.Common.Tree.Client;
      package User_Client renames Rose.Interfaces.Users.User.Client;

      use type Rose.Interfaces.Common.Tree.Entry_Kind;

      procedure Step
        (Item : in out Tree.Tree_Object'Class;
         Name : String;
         Cap  : out Rose.Capabilities.Capability);
      --  Cap is the Tree of Item's branch Name, or null if it has none.

      ----------
      -- Step --
      ----------

      procedure Step
        (Item : in out Tree.Tree_Object'Class;
         Name : String;
         Cap  : out Rose.Capabilities.Capability)
      is
         Index : constant Natural := Item.Find_Entry (Name);
      begin
         Cap := Null_Cap;
         if Index /= 0 and then Item.Entry_Kind_Of (Index) = Tree.Branch then
            declare
               Branch : Tree.Tree_Object'Class := Item.Get_Branch (Index);
            begin
               Cap := Branch.Tree_Cap;
            end;
         end if;
      end Step;

      User   : User_Client.User_Client := User_Client.From_Cap (User_Cap);
      State  : Rose.Capabilities.Capability := Null_Cap;
      Shown  : Rose.Capabilities.Capability := Null_Cap;
      Result : Rose.Capabilities.Capability := Null_Cap;
   begin
      Drop (Overrides_Cap);
      if User_Cap = Null_Cap then
         return;
      end if;

      --  home/package-state: the home's client is closed, which deletes
      --  its caps, and so are the clients of the branches on the way.
      --  The User's own cap is the console's to keep, so only the caps
      --  that its client fetched are deleted.

      declare
         Home : Rose.Interfaces.Files.Kinded_Writable_Directory
           .Kinded_Writable_Directory_Object'Class :=
             User.Home_Directory;
      begin
         Step (Home, "package-state", State);
         Rose.Interfaces.Files.Kinded_Writable_Directory.Client.Close
           (Rose.Interfaces.Files.Kinded_Writable_Directory.Client
              .Kinded_Writable_Directory_Client (Home));
      end;
      Rose.System_Calls.Delete_Cap (User_Client.Get_Name_Cap (User));
      Rose.System_Calls.Delete_Cap
        (User_Client.Get_Home_Directory_Cap (User));
      Rose.System_Calls.Delete_Cap (User_Client.Get_New_Session_Cap (User));
      Rose.System_Calls.Delete_Cap
        (User_Client.Get_First_Process_Cap (User));
      Rose.System_Calls.Delete_Cap
        (User_Client.Get_Observer_Token_Cap (User));

      if State = Null_Cap then
         return;
      end if;

      declare
         Branch : Tree_Client.Tree_Client := Tree_Client.From_Cap (State);
      begin
         Step (Branch, "display", Shown);
         Tree_Client.Close (Branch);
      end;

      if Shown = Null_Cap then
         return;
      end if;

      declare
         Branch : Tree_Client.Tree_Client := Tree_Client.From_Cap (Shown);
      begin
         Step (Branch, "settings", Result);
         Tree_Client.Close (Branch);
      end;

      --  The settings themselves: their client was never called, so the
      --  console holds only their Tree, which the display server is
      --  given.

      Overrides_Cap := Result;
      if Overrides_Cap /= Null_Cap then
         Text_Console.Serial.Trace
           ("display: the user has their own settings");
      end if;

   exception
      when others =>
         Overrides_Cap := Null_Cap;
         Text_Console.Serial.Trace
           ("display: the user's own settings can't be read");
   end Find_Overrides;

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


   --------------------
   -- Give_Overrides --
   --------------------

   procedure Give_Overrides is
   begin
      if Has_Session and then Surface_Console.Display.On_Display then

         --  Looked for again each time: the user may have made them
         --  since signing in, and a restored session doesn't start again.

         Find_Overrides;
         if Overrides_Cap /= Null_Cap then
            Surface_Console.Display.Set_Overrides (Overrides_Cap);
         end if;
      end if;
   end Give_Overrides;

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
         Control : Rose.Capabilities.Capability;
      begin
         --  The terminal's Replaceable interface, Control, isn't kept: an
         --  update finds it for itself (#1094).

         Rose.Core.Window_Terminal_Client.Call
           (Endpoint         => Program.Launch_Command (Bank.Bank_Cap),
            Create_Endpoint  => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
            Handle_Signal    => Rose.System_Calls.Handle_Signal_Capability,
            Rescind_Cap      => Rescind_Cap,
            Cap_Set_Service  => Surface_Console.Display.Cap_Set_Service,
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
            Viewing_Kinds    => Viewing_Cap,
            Zones_Service    => Zones_Cap,
            Random_Service   => Random_Cap,
            Installed_Service => Packages_Cap,
            User_Packages    => Layer_Cap,
            Sink_Service     => Sink_Cap,
            Window_Service   => Opener_Cap,
            Surface          => Surface_Cap,
            User             => User_Cap,
            Control          => Control);
         if Control /= Null_Cap then
            Rose.System_Calls.Delete_Cap (Control);
         end if;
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

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Stream);
   begin
      User_Cap := Named.Cap ("user");
      Commands_Cap := Named.Cap ("commands");
      Windows_Cap := Named.Cap ("windows-bank");
      Rescind_Cap := Named.Cap ("session-rescind");
      Clock_Cap := Named.Cap ("clock");
      Timer_Cap := Named.Cap ("timer");
      Rights_Cap := Named.Cap ("rights");
      System_Cap := Named.Cap ("session-system");
      Hosts_Cap := Named.Cap ("hosts");
      Status_Cap := Named.Cap ("network-status");
      Resolver_Cap := Named.Cap ("resolver");
      Http_Cap := Named.Cap ("http");
      Stats_Cap := Named.Cap ("statistics");
      Observing_Cap := Named.Cap ("observing");
      Viewing_Cap := Named.Cap ("viewing");
      Zones_Cap := Named.Cap ("zones");
      Random_Cap := Named.Cap ("random");
      Packages_Cap := Named.Cap ("packages");
      Sink_Cap := Named.Cap ("sink");
      Layer_Cap := Named.Cap ("user-packages");
      Opener_Cap := Named.Cap ("opener");
      Terminal_Cap := Named.Cap ("terminal");
      Script_Bank_Cap := Named.Cap ("script-bank");

      for Slot in Window_Slot loop
         declare
            Cap : constant Rose.Capabilities.Capability :=
                    Named.Cap (Slot_Name (Slot));
         begin
            if Cap /= Null_Cap then
               Rose.Interfaces.Screens.Surface.Client.Open
                 (Opened (Slot), Cap);
            end if;
         exception
            when others =>
               Text_Console.Serial.Trace
                 ("window: forgetting a closed window");
               Forget (Slot);
         end;
      end loop;
   end Read_State;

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
            Viewing_Kinds    => Viewing_Cap,
            Zones_Service    => Zones_Cap,
            Random_Service   => Random_Cap,
            Installed_Service => Packages_Cap,
            User_Packages    => Layer_Cap,
            Sink_Service     => Sink_Cap,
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
   -- Set_Packages --
   ------------------

   procedure Set_Packages (Packages : Rose.Capabilities.Capability) is
   begin
      Packages_Cap := Packages;
   end Set_Packages;

   ----------------
   -- Set_Random --
   ----------------

   procedure Set_Random (Random : Rose.Capabilities.Capability) is
   begin
      Random_Cap := Random;
   end Set_Random;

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

   --------------
   -- Set_Sink --
   --------------

   procedure Set_Sink (Sink : Rose.Capabilities.Capability) is
   begin
      Sink_Cap := Sink;
   end Set_Sink;

   --------------------
   -- Set_Statistics --
   --------------------

   procedure Set_Statistics (Statistics : Rose.Capabilities.Capability) is
   begin
      Stats_Cap := Statistics;
   end Set_Statistics;

   -----------------------
   -- Set_User_Packages --
   -----------------------

   procedure Set_User_Packages (Layer : Rose.Capabilities.Capability) is
   begin
      Layer_Cap := Layer;
   end Set_User_Packages;

   -----------------
   -- Set_Viewing --
   -----------------

   procedure Set_Viewing (Viewing : Rose.Capabilities.Capability) is
   begin
      Viewing_Cap := Viewing;
   end Set_Viewing;

   ---------------
   -- Set_Zones --
   ---------------

   procedure Set_Zones (Zones : Rose.Capabilities.Capability) is
   begin
      Zones_Cap := Zones;
   end Set_Zones;

   ---------------
   -- Slot_Name --
   ---------------

   function Slot_Name (Slot : Window_Slot) return String is
      Image : constant String := Window_Slot'Image (Slot);
   begin
      return "window-" & Image (Image'First + 1 .. Image'Last);
   end Slot_Name;

   -------------------
   -- Start_Session --
   -------------------

   procedure Start_Session (Terminal : Rose.Capabilities.Capability) is
   begin
      Terminal_Cap := Terminal;
      Give_Overrides;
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

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Stream);

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability);
      --  Name Cap, unless it is null.

      ---------
      -- Add --
      ---------

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability) is
      begin
         if Cap /= Null_Cap then
            Named.Add (Name, Cap);
         end if;
      end Add;

   begin
      Add ("user", User_Cap);
      Add ("commands", Commands_Cap);
      Add ("windows-bank", Windows_Cap);
      Add ("session-rescind", Rescind_Cap);
      Add ("clock", Clock_Cap);
      Add ("timer", Timer_Cap);
      Add ("rights", Rights_Cap);
      Add ("session-system", System_Cap);
      Add ("hosts", Hosts_Cap);
      Add ("network-status", Status_Cap);
      Add ("resolver", Resolver_Cap);
      Add ("http", Http_Cap);
      Add ("statistics", Stats_Cap);
      Add ("observing", Observing_Cap);
      Add ("viewing", Viewing_Cap);
      Add ("zones", Zones_Cap);
      Add ("random", Random_Cap);
      Add ("packages", Packages_Cap);
      Add ("sink", Sink_Cap);
      Add ("user-packages", Layer_Cap);
      Add ("opener", Opener_Cap);
      Add ("terminal", Terminal_Cap);
      Add ("script-bank", Script_Bank_Cap);

      for Slot in Window_Slot loop
         Add (Slot_Name (Slot),
              Rose.Interfaces.Screens.Surface.Client.Get_Interface_Cap
                (Opened (Slot)));
      end loop;
   end Write_State;

end Surface_Console.Windows;
