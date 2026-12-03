with Rose.System_Calls;
with Rose.Words;

with Rose.Core.Window_Terminal_Client;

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
   Resolver_Cap : Rose.Capabilities.Capability := Null_Cap;
   --  The session's caps, from the console supervisor, or null.

   Opener_Cap   : Rose.Capabilities.Capability := Null_Cap;
   --  The session's Window_Opener, which the console serves, for the
   --  windows' sessions (#1270). Set_Opener sets it.

   Max_Windows : constant := 8;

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
   --  Delete the caps of the surface in Slot, and free the slot.

   procedure Forget_Released;
   --  Free the slots of surfaces that have been released. A program
   --  releases its surface when it ends, and the console isn't told (ADR
   --  0022, as amended by #1330). A released surface's caps fail, so ask
   --  each surface for its size.

   function Is_Free (Slot : Window_Slot) return Boolean;
   --  No surface is in Slot.

   procedure Release (Surface : Rose.Capabilities.Capability);
   --  Release Surface, if it is still a surface.

   procedure Take_Slot
     (Display_Cap : out Rose.Capabilities.Capability;
      Slot        : out Window_Slot);
   --  The display server, and a free slot for a new surface. If nobody is
   --  signed in, the console isn't on the display server, or every slot
   --  holds a surface that is still there, trace why, and raise
   --  Program_Error.

   procedure Open_On
     (Display_Cap : Rose.Capabilities.Capability;
      Surface_Cap : out Rose.Capabilities.Capability);
   --  Make a surface of the display server, and launch window-terminal on
   --  it. Surface_Cap is the surface. If either fails, release the
   --  surface, if there is one, and raise.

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

      --  The server rescinds the Window_Opener; this is a copy of its
      --  cap, which it keeps.

      Opener_Cap := Null_Cap;
   end End_Session;

   ------------
   -- Forget --
   ------------

   procedure Forget (Slot : Window_Slot) is
      Free : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   begin
      Rose.Interfaces.Screens.Surface.Client.Close (Opened (Slot));
      Opened (Slot) := Free;
   end Forget;

   ---------------------
   -- Forget_Released --
   ---------------------

   procedure Forget_Released is
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word;
      pragma Unreferenced (Width, Height);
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
      Display_Cap : Rose.Capabilities.Capability;
      Slot        : Window_Slot;
      Surface_Cap : Rose.Capabilities.Capability := Null_Cap;
   begin
      Take_Slot (Display_Cap, Slot);

      begin
         Open_On (Display_Cap, Surface_Cap);
      exception
         when others =>
            Text_Console.Serial.Trace ("window: the terminal didn't start");
            raise Program_Error with "the terminal didn't start";
      end;

      Opened (Slot) :=
        Rose.Interfaces.Screens.Surface.Client.From_Cap (Surface_Cap);

      --  For scripts/test-screen, with pointer-trace on the kernel's
      --  command line.

      Text_Console.Serial.Trace ("window: open");
   end Open;

   -------------
   -- Open_On --
   -------------

   procedure Open_On
     (Display_Cap : Rose.Capabilities.Capability;
      Surface_Cap : out Rose.Capabilities.Capability)
   is
   begin
      Surface_Cap := Null_Cap;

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
            Rescind_Cap      => Rescind_Cap,
            Find_Command     => Commands_Cap,
            Clock_Service    => Clock_Cap,
            Timer_Service    => Timer_Cap,
            Rights_Service   => Rights_Cap,
            System_Directory => System_Cap,
            Remote_Hosts_Service => Hosts_Cap,
            Status_Service   => Status_Cap,
            Resolver_Service => Resolver_Cap,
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
      Display_Cap : Rose.Capabilities.Capability;
      Slot        : Window_Slot;
   begin
      Surface_Cap := Null_Cap;
      Take_Slot (Display_Cap, Slot);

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

      Opened (Slot) :=
        Rose.Interfaces.Screens.Surface.Client.From_Cap (Surface_Cap);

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

   ---------------
   -- Take_Slot --
   ---------------

   procedure Take_Slot
     (Display_Cap : out Rose.Capabilities.Capability;
      Slot        : out Window_Slot)
   is
   begin
      Display_Cap := Surface_Console.Display.Display_Server;
      Slot := Window_Slot'First;

      if not Has_Session then
         Text_Console.Serial.Trace ("window: nobody is signed in");
         raise Program_Error with "nobody is signed in";
      elsif Display_Cap = Null_Cap then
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
