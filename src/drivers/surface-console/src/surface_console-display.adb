with Ada.Exceptions;

with Interfaces;

with Rose.Configuration;
with Rose.Libraries;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Core.Trellis_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Screens.Toolbar_Display.Client;
with Rose.Interfaces.Screens.Display_Lock.Client;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;

with Text_Console.Serial;

with Surface_Console.Screen;

package body Surface_Console.Display is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   Null_Cap : Rose.Capabilities.Capability
     renames Rose.Capabilities.Null_Capability;

   Server_Cap  : Rose.Capabilities.Capability := Null_Cap;
   --  The display server's Launch cap, from the retired
   --  Set_Display_Server, which the console uses only while it has no
   --  registry: a console installed before #2080, until an update gives
   --  it Commands_Cap.

   Service_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The cap set server's Constructor, from the installer.

   Commands_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The registry's Commands, from init, in which the console finds the
   --  display server by name each time it launches it (#2080).

   The_Commands : Rose.Interfaces.Commands.Lookup.Client.Lookup_Client;
   --  A client of Commands_Cap, while there is one, opened once.

   Display_Server_Name : constant String := "trellis";

   function Find_Server return Rose.Capabilities.Capability;
   --  A Launch cap for the display server: a new one, found by name in
   --  the registry, which the caller deletes, if the console has the
   --  registry; and otherwise Server_Cap itself, which may be null. Null
   --  if the registry has no display server, which is a text-only system.

   function Has_Server return Boolean;
   --  Whether there is a display server to launch.

   Settings_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The display's default settings, a Tree, from init once it has made
   --  the library (ADR 0051, section 4).

   System_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The system directory, a Fixed_Directory, from init once it has
   --  made the library (#1523). Trellis's library role is bound from its
   --  library entry.

   Bank_Cap    : Rose.Capabilities.Capability := Null_Cap;
   --  The bank that trellis runs in, below the console's own. Destroying
   --  it ends trellis, and frees every buffer of trellis's.

   Display_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  Trellis's Display, while the console is on it.

   package Display_Client renames
     Rose.Interfaces.Screens.Toolbar_Display.Client;

   The_Display : Display_Client.Toolbar_Display_Client;
   --  A client of Display_Cap, while the console is on trellis, so that
   --  its operations' caps are loaded once, not with each window. Trellis
   --  serves a Toolbar_Display (ADR 0058).

   Lock_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  Trellis's Display_Lock, while the console is on it (#507).

   Sign_In_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  Trellis's sign-in surface, its lock surface, while the console is
   --  on it (ADR 0067, section 3), or null if trellis wouldn't make one.

   Default_Sign_In_Width  : constant := 480;
   Default_Sign_In_Height : constant := 240;
   --  The sign-in surface's size when the settings don't give it (ADR
   --  0067, section 2).

   procedure Create_Sign_In_Surface;
   --  Ask trellis's Display_Lock for the sign-in surface, at the size that
   --  the settings give, and keep it in Sign_In_Cap. If trellis refuses,
   --  say why on serial, and go on without one: the display then never
   --  locks, and the console's own window shows the text prompts.

   procedure Drop_Display;
   --  Trellis has ended, or didn't start: delete the caps of its Display,
   --  its Display_Lock and the sign-in surface, and forget them.

   Request_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The console's signal cap for Ctrl+Alt+Return (#586).

   Sign_Out_Cap  : Rose.Capabilities.Capability := Null_Cap;
   Text_Mode_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  Its signal caps for Shift+Ctrl+Alt+Q and Ctrl+Alt+D (#1715).

   Own_Window : Rose.Capabilities.Capability := Null_Cap;
   --  The console's own window on trellis, while it has one (#1715).

   procedure Open_Own_Window;
   --  Ask trellis for the console's own window, and move onto it. If
   --  trellis refuses, say why on serial, and stay on no surface.

   procedure Close_Own_Window;
   --  Move onto no surface, and release the console's own window.

   Started : Boolean := False;
   --  True once the console has moved onto the display server at install
   --  (ADR 0067, section 1), or tried to.

   procedure Start_At_Install;
   --  Move onto the display server, once, as soon as the console has the
   --  display server, the settings and the system directory.

   procedure Enter;
   --  Launch trellis on the screen's surface, and move onto a surface of
   --  its.

   procedure Leave;
   --  Move back onto the screen's surface, and end trellis, unless the
   --  console's surface isn't its only one.

   procedure Say (Text : String);
   --  Write Text on the console, on a line of its own.

   Launch_Name    : constant String := "display-launch";
   Commands_Name  : constant String := "display-commands";
   Cap_Sets_Name  : constant String := "display-cap-sets";
   Settings_Name  : constant String := "display-settings";
   System_Name    : constant String := "display-system";
   Bank_Name      : constant String := "display-bank";
   Display_Name   : constant String := "display";
   Lock_Name      : constant String := "display-lock";
   Sign_In_Name   : constant String := "sign-in";
   Requests_Name  : constant String := "requests-signal";
   Sign_Out_Name  : constant String := "sign-out-signal";
   Text_Mode_Name : constant String := "text-mode-signal";
   Window_Name    : constant String := "own-window";
   --  The names of the caps in the state (#1094).

   ----------------------
   -- Close_Own_Window --
   ----------------------

   procedure Close_Own_Window is
   begin
      if Own_Window = Null_Cap then
         return;
      end if;

      Surface_Console.Screen.Move_To (Null_Cap);
      declare
         Window : Rose.Interfaces.Screens.Surface.Client.Surface_Client :=
                    Rose.Interfaces.Screens.Surface.Client.From_Cap
                      (Own_Window);
      begin
         Window.Release;
      exception
         when others =>
            null;
      end;
      Rose.System_Calls.Delete_Cap (Own_Window);
      Own_Window := Null_Cap;
   end Close_Own_Window;

   ----------------------------
   -- Create_Sign_In_Surface --
   ----------------------------

   procedure Create_Sign_In_Surface is

      function Setting (Path : String; Default : Positive)
        return Rose.Words.Word;
      --  The size at Path in the settings, or Default if they don't give
      --  one, or give one that isn't a positive number of pixels.

      -------------
      -- Setting --
      -------------

      function Setting (Path : String; Default : Positive)
        return Rose.Words.Word is
         --  Settings_Cap is the installed tree alone, never with a
         --  user's overrides in front of it: the sign-in surface is shown
         --  when nobody is signed in, so its size is the installer's
         --  (ADR 0068, section 1).

         Config : Rose.Configuration.Settings :=
                    Rose.Configuration.Open (Settings_Cap);
         Value  : Interfaces.Integer_64 := Interfaces.Integer_64 (Default);
      begin
         begin
            Value := Rose.Configuration.Get_Integer
              (Config, Path, Interfaces.Integer_64 (Default));
         exception
            when E : others =>
               Text_Console.Serial.Trace
                 ("display: " & Path & " takes its default: "
                  & Ada.Exceptions.Exception_Message (E));
         end;
         Rose.Configuration.Close (Config);

         if Value not in 1 .. 65_535 then
            Text_Console.Serial.Trace
              ("display: " & Path & " takes its default: out of range");
            Value := Interfaces.Integer_64 (Default);
         end if;
         return Rose.Words.Word (Value);
      end Setting;

      Width  : constant Rose.Words.Word :=
                 Setting ("sign-in/width", Default_Sign_In_Width);
      Height : constant Rose.Words.Word :=
                 Setting ("sign-in/height", Default_Sign_In_Height);
      Lock   : Rose.Interfaces.Screens.Display_Lock.Client
        .Display_Lock_Client :=
          Rose.Interfaces.Screens.Display_Lock.Client.From_Cap (Lock_Cap);
   begin
      declare
         Surface : Rose.Interfaces.Screens.Surface.Surface_Object'Class :=
                     Lock.Create_Lock_Surface (Width, Height);
      begin
         Sign_In_Cap := Surface.Surface_Cap;
      end;
   exception
      when E : others =>
         Sign_In_Cap := Null_Cap;
         Text_Console.Serial.Trace
           ("display: no sign-in surface: "
            & Ada.Exceptions.Exception_Message (E));
   end Create_Sign_In_Surface;

   --------------------
   -- Create_Surface --
   --------------------

   procedure Create_Surface
     (Surface_Cap : out Rose.Capabilities.Capability)
   is
   begin
      if Display_Cap = Null_Cap then
         raise Program_Error with "the console isn't on the display server";
      end if;

      declare
         Window : Rose.Interfaces.Screens.Surface.Surface_Object'Class :=
                    The_Display.Create_Surface
                      (Surface_Console.Screen.Width,
                       Surface_Console.Screen.Height);
      begin
         Surface_Cap := Window.Surface_Cap;
      end;
   end Create_Surface;

   ----------------------------
   -- Create_Toolbar_Surface --
   ----------------------------

   procedure Create_Toolbar_Surface
     (Width       : Rose.Words.Word;
      At_End      : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;
      Surface_Cap : out Rose.Capabilities.Capability)
   is
   begin
      if Display_Cap = Null_Cap then
         raise Program_Error with "the console isn't on the display server";
      end if;

      declare
         Window : Rose.Interfaces.Screens.Surface.Surface_Object'Class :=
                    The_Display.Create_Toolbar_Surface (Width, At_End);
      begin
         Surface_Cap := Window.Surface_Cap;
      end;
   end Create_Toolbar_Surface;

   --------------------
   -- Display_Server --
   --------------------

   function Display_Server return Rose.Capabilities.Capability
   is (Display_Cap);

   ---------------------
   -- Cap_Set_Service --
   ---------------------

   function Cap_Set_Service return Rose.Capabilities.Capability
   is (Service_Cap);

   ------------------
   -- Drop_Display --
   ------------------

   procedure Drop_Display is
   begin
      if Display_Cap /= Null_Cap then
         Display_Client.Close (The_Display);
         Display_Client.Open (The_Display, Null_Cap);
         Display_Cap := Null_Cap;
      end if;
      if Lock_Cap /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Lock_Cap);
         Lock_Cap := Null_Cap;
      end if;
      if Sign_In_Cap /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Sign_In_Cap);
         Sign_In_Cap := Null_Cap;
      end if;
      if Own_Window /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Own_Window);
         Own_Window := Null_Cap;
      end if;
   end Drop_Display;

   -----------
   -- Enter --
   -----------

   procedure Enter is
      Found : Rose.Capabilities.Capability := Null_Cap;
      --  The display server's Launch cap, which Enter deletes if it is a
      --  new one from the registry.
   begin
      if Service_Cap = Null_Cap then
         Say ("display: there is no display server");
         return;
      end if;

      Found := Find_Server;
      if Found = Null_Cap then
         Say ("display: there is no display server");
         return;
      end if;

      if System_Cap = Null_Cap then
         Say ("display: there is no system directory");
         return;
      end if;

      declare
         Own  : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                  Rose.Interfaces.Storage.Bank.Client.From_Cap
                    (Rose.System_Calls.Own_Bank.Cap);
         Bank : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                  Own.Create_Sub_Bank (0, 0);
      begin
         Bank_Cap := Bank.Bank_Cap;
      end;

      declare
         Launch   : Rose.Interfaces.Processes.Launch.Client.Launch_Client :=
                      Rose.Interfaces.Processes.Launch.Client.From_Cap
                        (Found);
         Served   : Rose.Capabilities.Capability := Null_Cap;
         Lock     : Rose.Capabilities.Capability := Null_Cap;
         Control  : Rose.Capabilities.Capability := Null_Cap;

         --  Trellis's library role, which the console binds as petal
         --  would, from system's library entry (ADR 0062, #1523).

         Library  : constant Rose.Capabilities.Capability :=
                      Rose.Libraries.Library_Directory
                        (System_Cap, "Language.Leander");
      begin
         Rose.Core.Trellis_Client.Call
           (Endpoint        => Launch.Launch_Command (Bank_Cap),
            Create_Endpoint => Rose.System_Calls.Create_Endpoint_Capability,
            Create_Signal   => Rose.System_Calls.Create_Signal_Capability,
            Cap_Set_Service => Service_Cap,
            Leander_Library => Library,
            Root            => Surface_Cap,
            Root_Selector   => 1,
            Settings        => Settings_Cap,
            Served          => Served,
            Lock            => Lock,
            Control         => Control);

         --  Trellis has its own copy of the library's cap.

         if Library /= Null_Cap then
            Rose.System_Calls.Delete_Cap (Library);
         end if;

         --  A Launch cap from the registry is the console's own copy, and
         --  Close deletes it, with the operations' caps.

         if Commands_Cap /= Null_Cap then
            Rose.Interfaces.Processes.Launch.Client.Close (Launch);
            Found := Null_Cap;
         end if;

         --  Control, trellis's Replaceable interface, is for an update
         --  to replace it with, which the update boot does through
         --  mem (#830). The console has no use for it.

         if Control /= Null_Cap then
            Rose.System_Calls.Delete_Cap (Control);
         end if;

         if Served = Null_Cap then
            raise Program_Error with "trellis didn't start";
         end if;
         Display_Cap := Served;
         Lock_Cap := Lock;
         Display_Client.Open (The_Display, Display_Cap);
      end;

      --  The console's own surface is an ordinary window, until someone
      --  signs in on the display (#1715). The sign-in surface is trellis's
      --  lock surface, which the display shows alone while it is locked:
      --  at every restore (ADR 0018, section 5, #507), and when the
      --  console locks it (ADR 0067). Login draws its page there.

      declare
         Window : Rose.Capabilities.Capability;
      begin
         Create_Surface (Window);
         Own_Window := Window;
      end;
      if Lock_Cap /= Null_Cap then
         Create_Sign_In_Surface;
      end if;
      Surface_Console.Screen.Move_To (Own_Window);

      --  Trellis tells the console when a new window, signing out or text
      --  mode is asked for.

      if Request_Cap /= Null_Cap then
         The_Display.Notify_Requests (Request_Cap);
      end if;
      if Sign_Out_Cap /= Null_Cap then
         The_Display.Notify_Sign_Out (Sign_Out_Cap);
      end if;
      if Text_Mode_Cap /= Null_Cap then
         The_Display.Notify_Text_Mode (Text_Mode_Cap);
      end if;

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("display: on");

   exception
      when others =>
         if Commands_Cap /= Null_Cap and then Found /= Null_Cap then
            Rose.System_Calls.Delete_Cap (Found);
         end if;
         if Bank_Cap /= Null_Cap then
            declare
               Bank : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                        Rose.Interfaces.Storage.Bank.Client.From_Cap
                          (Bank_Cap);
            begin
               Bank.Destroy;
            exception
               when others =>
                  null;
            end;
         end if;
         Bank_Cap := Null_Cap;
         Drop_Display;
         if Surface_Console.Screen.Current_Surface /= Surface_Cap then
            Surface_Console.Screen.Move_To (Surface_Cap);
         end if;
         Say ("display: the display server didn't start");
   end Enter;

   -----------------
   -- Find_Server --
   -----------------

   function Find_Server return Rose.Capabilities.Capability is
   begin
      if Commands_Cap = Null_Cap then
         return Server_Cap;
      end if;

      declare
         Found : constant Rose.Interfaces.Processes.Launch.Launch_Object'Class
           := The_Commands.Find (Display_Server_Name);
      begin
         return Rose.Interfaces.Processes.Launch.Client.Get_Interface_Cap
           (Rose.Interfaces.Processes.Launch.Client.Launch_Client (Found));
      end;
   exception
      when others =>
         return Null_Cap;
   end Find_Server;

   ----------------
   -- Has_Server --
   ----------------

   function Has_Server return Boolean is
      Found : constant Rose.Capabilities.Capability := Find_Server;
   begin
      if Found = Null_Cap then
         return False;
      end if;
      if Commands_Cap /= Null_Cap then
         Rose.System_Calls.Delete_Cap (Found);
      end if;
      return True;
   end Has_Server;

   -----------
   -- Leave --
   -----------

   procedure Leave is
      Bank  : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                Rose.Interfaces.Storage.Bank.Client.From_Cap (Bank_Cap);
      Count : Rose.Words.Word := 1;
   begin

      --  If trellis can't say, it has failed, and the console goes back
      --  to the screen anyway.

      begin
         Count := The_Display.Surface_Count;
      exception
         when others =>
            null;
      end;

      --  The console's own window, if it has one, is one of trellis's
      --  surfaces, and the sign-in surface is another.

      if Count > (if Own_Window /= Null_Cap then 1 else 0)
                 + (if Sign_In_Cap /= Null_Cap then 1 else 0)
      then
         Say ("display: other windows are open");
         return;
      end if;

      --  The console lets go of trellis's buffer before trellis ends,
      --  which frees it, and only then takes the screen back, so that
      --  nothing trellis draws as it goes is left on the screen.

      Surface_Console.Screen.Unmap;
      Bank.Destroy;
      Bank_Cap := Null_Cap;
      Drop_Display;
      Surface_Console.Screen.Move_To (Surface_Cap);
      Text_Console.Serial.Trace ("display: off");
   end Leave;

   ----------
   -- Lock --
   ----------

   procedure Lock is
   begin
      if Lock_Cap /= Null_Cap and then Sign_In_Cap /= Null_Cap then
         declare
            Lock : Rose.Interfaces.Screens.Display_Lock.Client
              .Display_Lock_Client :=
                Rose.Interfaces.Screens.Display_Lock.Client.From_Cap
                  (Lock_Cap);
         begin
            Lock.Lock;
         exception
            when others =>

               --  Trellis has failed: the console is moved back to the
               --  screen when it leaves the display.

               null;
         end;
      end if;
   end Lock;

   ----------------
   -- On_Display --
   ----------------

   function On_Display return Boolean is (Display_Cap /= Null_Cap);

   ---------------------
   -- Open_Own_Window --
   ---------------------

   procedure Open_Own_Window is
      Window : Rose.Capabilities.Capability;
   begin
      if Own_Window /= Null_Cap then
         return;
      end if;

      Create_Surface (Window);
      Own_Window := Window;
      Surface_Console.Screen.Move_To (Own_Window);
   exception
      when E : others =>
         Text_Console.Serial.Trace
           ("display: no window for the console: "
            & Ada.Exceptions.Exception_Message (E));
   end Open_Own_Window;

   ------------------------
   -- Own_Window_Surface --
   ------------------------

   function Own_Window_Surface return Rose.Capabilities.Capability
   is (Own_Window);

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
   begin
      Boolean'Read (Stream, Started);

      Server_Cap := Named.Cap (Launch_Name);
      Commands_Cap := Named.Cap (Commands_Name);
      if Commands_Cap /= Null_Cap then
         Rose.Interfaces.Commands.Lookup.Client.Open
           (The_Commands, Commands_Cap);
      end if;
      Service_Cap := Named.Cap (Cap_Sets_Name);
      Settings_Cap := Named.Cap (Settings_Name);
      System_Cap := Named.Cap (System_Name);
      Bank_Cap := Named.Cap (Bank_Name);
      Display_Cap := Named.Cap (Display_Name);
      Lock_Cap := Named.Cap (Lock_Name);
      Sign_In_Cap := Named.Cap (Sign_In_Name);
      Request_Cap := Named.Cap (Requests_Name);
      Sign_Out_Cap := Named.Cap (Sign_Out_Name);
      Text_Mode_Cap := Named.Cap (Text_Mode_Name);
      Own_Window := Named.Cap (Window_Name);

      if Display_Cap /= Null_Cap then
         Display_Client.Open (The_Display, Display_Cap);
      end if;
   end Read_State;

   ---------
   -- Say --
   ---------

   procedure Say (Text : String) is
   begin
      Surface_Console.Screen.Put
        (Character'Val (13) & Character'Val (10) & Text
         & Character'Val (13) & Character'Val (10));
   end Say;


   -------------------------
   -- Set_Cap_Set_Service --
   -------------------------

   procedure Set_Cap_Set_Service
     (Cap_Set_Service : Rose.Capabilities.Capability)
   is
   begin
      Service_Cap := Cap_Set_Service;
      Start_At_Install;
   end Set_Cap_Set_Service;

   ------------------
   -- Set_Commands --
   ------------------

   procedure Set_Commands (Commands : Rose.Capabilities.Capability) is
   begin
      if Commands_Cap /= Null_Cap then
         Rose.Interfaces.Commands.Lookup.Client.Close (The_Commands);
      end if;
      Commands_Cap := Commands;
      if Commands_Cap /= Null_Cap then
         Rose.Interfaces.Commands.Lookup.Client.Open
           (The_Commands, Commands_Cap);
      end if;
      Start_At_Install;
   end Set_Commands;

   -------------------
   -- Set_Overrides --
   -------------------

   procedure Set_Overrides (Overrides : Rose.Capabilities.Capability) is
      Tree : Rose.Interfaces.Common.Tree.Client.Tree_Client :=
               Rose.Interfaces.Common.Tree.Client.From_Cap (Overrides);
      --  A client fetches its operations' caps only when one is called,
      --  so this one has only Overrides, which stays the caller's.
   begin
      if On_Display then
         The_Display.Set_Overrides (Tree);
      end if;
   exception
      when others =>
         Text_Console.Serial.Trace
           ("display: the display server refused the user's settings");
   end Set_Overrides;

   ------------------
   -- Set_Requests --
   ------------------

   procedure Set_Requests (Signal : Rose.Capabilities.Capability) is
   begin
      Request_Cap := Signal;
   end Set_Requests;

   ----------------
   -- Set_Server --
   ----------------

   procedure Set_Server
     (Server          : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability)
   is
   begin
      Server_Cap := Server;
      Service_Cap := Cap_Set_Service;
      Start_At_Install;
   end Set_Server;

   ------------------
   -- Set_Settings --
   ------------------

   procedure Set_Settings (Settings : Rose.Capabilities.Capability) is
   begin
      Settings_Cap := Settings;
      Start_At_Install;
   end Set_Settings;

   ------------------
   -- Set_Sign_Out --
   ------------------

   procedure Set_Sign_Out (Signal : Rose.Capabilities.Capability) is
   begin
      Sign_Out_Cap := Signal;
   end Set_Sign_Out;

   ----------------
   -- Set_System --
   ----------------

   procedure Set_System (System : Rose.Capabilities.Capability) is
   begin
      System_Cap := System;
      Start_At_Install;
   end Set_System;

   -------------------
   -- Set_Text_Mode --
   -------------------

   procedure Set_Text_Mode (Signal : Rose.Capabilities.Capability) is
   begin
      Text_Mode_Cap := Signal;
   end Set_Text_Mode;

   ---------------------
   -- Show_Own_Window --
   ---------------------

   procedure Show_Own_Window (Shown : Boolean) is
   begin
      if On_Display then
         if Shown then
            Open_Own_Window;
         else
            Close_Own_Window;
         end if;
      end if;
   end Show_Own_Window;

   ---------------------
   -- Sign_In_Surface --
   ---------------------

   function Sign_In_Surface return Rose.Capabilities.Capability
   is (Sign_In_Cap);

   ----------------------
   -- Start_At_Install --
   ----------------------

   procedure Start_At_Install is
   begin
      if Started
        or else Service_Cap = Null_Cap
        or else Settings_Cap = Null_Cap
        or else System_Cap = Null_Cap
        or else not Has_Server
      then
         return;
      end if;

      --  Once only: after a Ctrl+Alt+D back to the screen, the console
      --  stays there. A restore comes back in the mode that was saved.

      Started := True;
      if not On_Display then
         Enter;
      end if;
   end Start_At_Install;

   ------------
   -- Toggle --
   ------------

   procedure Toggle is
   begin
      if On_Display then
         Leave;
      else
         Enter;
      end if;
   end Toggle;

   ------------
   -- Unlock --
   ------------

   procedure Unlock is
   begin
      if Lock_Cap /= Null_Cap then
         declare
            Lock : Rose.Interfaces.Screens.Display_Lock.Client
              .Display_Lock_Client :=
                Rose.Interfaces.Screens.Display_Lock.Client.From_Cap
                  (Lock_Cap);
         begin
            Lock.Unlock;
         exception
            when others =>

               --  Trellis has failed: the console is unlocked, and is
               --  moved back to the screen when it leaves the display.

               null;
         end;
      end if;
   end Unlock;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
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
      Boolean'Write (Stream, Started);

      Add (Launch_Name, Server_Cap);
      Add (Commands_Name, Commands_Cap);
      Add (Cap_Sets_Name, Service_Cap);
      Add (Settings_Name, Settings_Cap);
      Add (System_Name, System_Cap);
      Add (Bank_Name, Bank_Cap);
      Add (Display_Name, Display_Cap);
      Add (Lock_Name, Lock_Cap);
      Add (Sign_In_Name, Sign_In_Cap);
      Add (Requests_Name, Request_Cap);
      Add (Sign_Out_Name, Sign_Out_Cap);
      Add (Text_Mode_Name, Text_Mode_Cap);
      Add (Window_Name, Own_Window);
   end Write_State;

end Surface_Console.Display;
