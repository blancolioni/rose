with Rose.Libraries;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Core.Trellis_Client;

with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Screens.Toolbar_Display.Client;
with Rose.Interfaces.Screens.Display_Lock.Client;
with Rose.Interfaces.Screens.Surface;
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
   Service_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  From the installer, once it has finished.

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

   Lockable : Boolean := False;
   --  True once the console's lock has been given out: the console's
   --  surface is then the display's lock surface.

   procedure Drop_Display;
   --  Trellis has ended, or didn't start: delete the caps of its Display
   --  and its Display_Lock, and forget them.

   Request_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The console's signal cap for Ctrl+Alt+Return (#586).

   procedure Enter;
   --  Launch trellis on the screen's surface, and move onto a surface of
   --  its.

   procedure Leave;
   --  Move back onto the screen's surface, and end trellis, unless the
   --  console's surface isn't its only one.

   procedure Say (Text : String);
   --  Write Text on the console, on a line of its own.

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
   end Drop_Display;

   -----------
   -- Enter --
   -----------

   procedure Enter is
   begin
      if Server_Cap = Null_Cap or else Service_Cap = Null_Cap then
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
                        (Server_Cap);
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

      declare
         Window : Rose.Capabilities.Capability;
      begin

         --  Once the console's lock has been given out, its surface is the
         --  lock surface, and the whole display locks with the console at
         --  every restore (ADR 0018, section 5, #507).

         if Lockable and then Lock_Cap /= Null_Cap then
            declare
               Lock    : Rose.Interfaces.Screens.Display_Lock.Client
                 .Display_Lock_Client :=
                   Rose.Interfaces.Screens.Display_Lock.Client.From_Cap
                     (Lock_Cap);
               Surface : Rose.Interfaces.Screens.Surface.Surface_Object'Class
                 := Lock.Create_Lock_Surface
                      (Surface_Console.Screen.Width,
                       Surface_Console.Screen.Height);
            begin
               Window := Surface.Surface_Cap;
            end;
         else
            Create_Surface (Window);
         end if;
         Surface_Console.Screen.Move_To (Window);

         --  Trellis tells the console when a new window is asked for.

         if Request_Cap /= Null_Cap then
            The_Display.Notify_Requests (Request_Cap);
         end if;
      end;

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("display: on");

   exception
      when others =>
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

      if Count > 1 then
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

   ----------------
   -- On_Display --
   ----------------

   function On_Display return Boolean is (Display_Cap /= Null_Cap);

   ---------
   -- Say --
   ---------

   procedure Say (Text : String) is
   begin
      Surface_Console.Screen.Put
        (Character'Val (13) & Character'Val (10) & Text
         & Character'Val (13) & Character'Val (10));
   end Say;

   ------------------
   -- Set_Lockable --
   ------------------

   procedure Set_Lockable is
   begin
      Lockable := True;
   end Set_Lockable;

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
   end Set_Server;

   ------------------
   -- Set_Settings --
   ------------------

   procedure Set_Settings (Settings : Rose.Capabilities.Capability) is
   begin
      Settings_Cap := Settings;
   end Set_Settings;

   ----------------
   -- Set_System --
   ----------------

   procedure Set_System (System : Rose.Capabilities.Capability) is
   begin
      System_Cap := System;
   end Set_System;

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

end Surface_Console.Display;
