with System.Storage_Elements;

with Interfaces;

with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Bank_Constructor;
with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Commands.Lookup;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Files.Fixed_Directory;
with Rose.Interfaces.Files.Viewing_Kind_Table;
with Rose.Interfaces.Network.Http;
with Rose.Interfaces.Network.Remote_Hosts;
with Rose.Interfaces.Network.Resolver;
with Rose.Interfaces.Network.Status;
with Rose.Interfaces.Processes.Observing;
with Rose.Interfaces.Processes.System_Statistics;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Console_Lock;
with Rose.Interfaces.Screens.Console_Lock.Client;
with Rose.Interfaces.Screens.Console_Lock.Server;
with Rose.Interfaces.Screens.Session_Console;
with Rose.Interfaces.Screens.Session_Console.Server;
with Rose.Interfaces.Screens.Session_Opener.Server;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Terminal;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Screens.Terminal.Server;
with Rose.Interfaces.Screens.Toolbar_Display;
with Rose.Interfaces.Screens.Window_Opener;
with Rose.Interfaces.Screens.Window_Opener.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Time.Clock;
with Rose.Interfaces.Time.Timer;
with Rose.Interfaces.Time.Zones;
with Rose.Interfaces.Entropy.Random;
with Rose.Interfaces.Packages.Installed;
with Rose.Interfaces.Packages.Maintenance;
with Rose.Interfaces.Entropy.Sink;
with Rose.Interfaces.Users.Rights;
with Rose.Interfaces.Users.User;
with Rose.Keys;

with Text_Console;
with Text_Console.Serial;

with Surface_Console.Display;
with Text_Console.Interrupts;
with Surface_Console.Line_Discipline;
with Surface_Console.Screen;
with Surface_Console.Windows;

package body Surface_Console.Server is

   use System.Storage_Elements;

   --  The console is one object, the terminal (#454), as vga-console is.
   --  Its keys come from the surface's events: the surface signals it
   --  when there are some (ADR 0022, as amended by #653), and it reads
   --  them until there are none.

   Events_Signal : constant := 8;
   --  The console's own signal bit for the surface's events.

   Request_Signal : constant := 9;
   --  Its signal bit for Ctrl+Alt+Return, from the display server (#586).

   Sign_Out_Signal  : constant := 10;
   Text_Mode_Signal : constant := 11;
   --  Its signal bits for Shift+Ctrl+Alt+Q and Ctrl+Alt+D, from the
   --  display server (#1715).

   procedure On_Sign_Out;
   --  Shift+Ctrl+Alt+Q: end the session signed in at the console.

   procedure On_Text_Mode;
   --  Ctrl+Alt+D on the display server: move back onto the screen, as
   --  the key does when the console sees it.

   procedure Sign_Out;
   --  End the session signed in at the console, as logout at its prompt
   --  does (#1715): end the input of the console's own terminal, which
   --  the session's front end reads. Nothing happens while the console is
   --  locked, or with no session.

   Key_Event     : constant := 1;
   Pointer_Event : constant := 2;
   Size_Event    : constant := 4;
   Wheel_Event   : constant := 5;
   Event_Bytes   : constant := 16;

   package Console_Server renames
     Rose.Interfaces.Screens.Session_Console.Server;
   package Console_Interfaces renames
     Rose.Interfaces.Screens.Session_Console;
   package Lock_Terminal_Server renames
     Rose.Interfaces.Screens.Terminal.Server;
   package Lock_Server renames
     Rose.Interfaces.Screens.Console_Lock.Server;

   use type Text_Console.Screen_Kind;

   --  The console publishes Session_Console, whose ancestors are
   --  Surface_Console, Lockable_Terminal and the Terminal, so that the
   --  installer can give it the display server (#655) and take its lock
   --  (#507), and the supervisor can give it the session, for the windows
   --  it opens (#586).
   --
   --  It has two terminals (ADR 0018, section 5, #507), as vga-console
   --  has. The session's is published. The lock's is another object of
   --  the same type, attached as a Terminal, which the lock process gets
   --  from the console's Console_Lock. Each terminal writes to its own
   --  screen. While the console is locked, the lock's screen is shown,
   --  the session's reads are held, and Ctrl+Alt+D does nothing; while it
   --  isn't, the lock's reads fail.

   type Console is limited new
     Console_Server.Session_Console_Interface
     and Lock_Terminal_Server.Terminal_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with record
        Screen : Text_Console.Screen_Kind := Text_Console.Session_Screen;
     end record;

   overriding function Take_Lock
     (Item : in out Console)
      return Rose.Interfaces.Screens.Console_Lock.Console_Lock_Object'Class;

   overriding function Lockable_Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   --  The console's lock, which the lock process holds.

   type Lock_Object is limited new Lock_Server.Console_Lock_Interface
     with null record;

   overriding function Lock_Terminal
     (Item : in out Lock_Object)
      return Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;

   overriding function Is_Locked
     (Item : in out Lock_Object)
      return Boolean;

   overriding procedure Unlock (Item : in out Lock_Object);

   overriding function Console_Lock_Cap
     (Item : in out Lock_Object)
      return Rose.Capabilities.Capability;

   overriding function Sign_In_Surface
     (Item : in out Lock_Object)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   --  The display server's sign-in surface, for the lock process to give
   --  to login (ADR 0067, section 3), or the null cap in console mode.

   overriding procedure Set_Display_Server
     (Item            : in out Console;
      Server          : in out
        Rose.Interfaces.Processes.Launch.Launch_Object'Class;
      Cap_Set_Service : in out
        Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class);

   overriding procedure Set_Display_Settings
     (Item     : in out Console;
      Settings : in out Rose.Interfaces.Common.Tree.Tree_Object'Class);

   overriding procedure Set_Commands
     (Item     : in out Console;
      Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class);

   overriding procedure Set_Cap_Set_Service
     (Item            : in out Console;
      Cap_Set_Service : in out
        Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class);

   overriding procedure Set_System_Directory
     (Item   : in out Console;
      System : in out
        Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class);

   overriding function Surface_Console_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding procedure Set_Session
     (Item     : in out Console;
      User     : in out Rose.Interfaces.Users.User.User_Object'Class;
      Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
      Windows  : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Rescind  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class);

   overriding procedure Set_Services
     (Item   : in out Console;
      Clock  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
      Timer  : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
      Rights : in out Rose.Interfaces.Users.Rights.Rights_Object'Class;
      System : in out
        Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class);

   overriding procedure Set_Network
     (Item   : in out Console;
      Hosts  : in out
        Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
      Status : in out Rose.Interfaces.Network.Status.Status_Object'Class);

   overriding procedure Set_Resolver
     (Item     : in out Console;
      Resolver : in out
        Rose.Interfaces.Network.Resolver.Resolver_Object'Class);

   overriding procedure Set_Http
     (Item : in out Console;
      Http : in out Rose.Interfaces.Network.Http.Http_Object'Class);

   overriding procedure Set_Statistics
     (Item       : in out Console;
      Statistics : in out Rose.Interfaces.Processes.System_Statistics
        .System_Statistics_Object'Class);

   overriding procedure Set_Observing
     (Item      : in out Console;
      Observing : in out Rose.Interfaces.Processes.Observing
        .Observing_Object'Class);

   overriding procedure End_Session (Item : in out Console);

   overriding procedure Start_Session (Item : in out Console);
   --  The session's caps are all set: run the user's display start
   --  script if the console is on the display server (#1327), or raise
   --  if no session is set.

   overriding procedure Set_Viewing
     (Item    : in out Console;
      Viewing : in out Rose.Interfaces.Files.Viewing_Kind_Table
        .Viewing_Kind_Table_Object'Class);

   overriding procedure Set_Zones
     (Item  : in out Console;
      Zones : in out Rose.Interfaces.Time.Zones.Zones_Object'Class);

   overriding procedure Set_Random
     (Item   : in out Console;
      Random : in out Rose.Interfaces.Entropy.Random.Random_Object'Class);

   overriding procedure Set_Packages
     (Item     : in out Console;
      Packages : in out
        Rose.Interfaces.Packages.Installed.Installed_Object'Class);
   overriding procedure Set_Sink
     (Item : in out Console;
      Sink : in out Rose.Interfaces.Entropy.Sink.Sink_Object'Class);
   overriding procedure Set_User_Packages
     (Item     : in out Console;
      Packages : in out
        Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class);

   overriding function Session_Console_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Window_Opener
     (Item : in out Console)
      return Rose.Interfaces.Screens.Window_Opener.Window_Opener_Object'Class;
   --  The session's Window_Opener (#1270), or raise if no session is set.

   overriding function Sign_In_Surface
     (Item : in out Console)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   --  The display server's sign-in surface, for the supervisor to give to
   --  login (ADR 0067, section 3), or the null cap in console mode.

   package Opener_Server renames
     Rose.Interfaces.Screens.Session_Opener.Server;

   --  The session's way to open windows (#1270), surfaces for its
   --  commands (#1330), and surfaces in the display server's toolbar
   --  (ADR 0058, #1462), and to sign out (#1715). It is attached once, as
   --  a Session_Opener, and the cap that a session is given is the
   --  Session_Opener's, which serves Toolbar_Opener, Surface_Opener and
   --  Window_Opener clients too. When a session ends,
   --  the console rescinds that cap: every copy that the session was
   --  given fails, wherever it went, and the copies that the next session
   --  is given work.

   type Opener is limited new Opener_Server.Session_Opener_Interface
     with null record;

   overriding procedure Sign_Out (Item : in out Opener);

   overriding procedure Open_Window (Item : in out Opener);

   overriding function Open_Surface
     (Item : in out Opener)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Open_Toolbar_Surface
     (Item   : in out Opener;
      Width  : Rose.Words.Word;
      At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Window_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability;

   overriding function Surface_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability;

   overriding function Toolbar_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability;

   overriding function Session_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability;

   procedure Start_Opener;
   --  A session is set: give the windows a copy of the opener's cap.

   procedure End_Opener;
   --  The session has ended: rescind the copies of the opener's cap.

   overriding procedure Read
     (Item   : in out Console;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Item   : in out Console;
      Buffer : Ada.Streams.Stream_Element_Array);

   overriding procedure Get_Size
     (Item    : in out Console;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word);

   overriding procedure Move_Cursor
     (Item   : in out Console;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word);

   overriding procedure Clear (Item : in out Console);

   overriding procedure Clear_To_End_Of_Line (Item : in out Console);

   overriding procedure Scroll
     (Item  : in out Console;
      Lines : Interfaces.Integer_32);

   overriding procedure Set_Attributes
     (Item          : in out Console;
      Bold          : Boolean;
      Reverse_Video : Boolean);

   overriding procedure Read_Key
     (Item      : in out Console;
      Key       : out Rose.Words.Word;
      Modifiers : out Rose.Words.Word);

   overriding procedure Disable_Line_Editing (Item : in out Console);

   overriding procedure Enable_Line_Editing (Item : in out Console);

   overriding procedure Enable_Echo (Item : in out Console);

   overriding procedure Disable_Echo (Item : in out Console);

   overriding procedure Set_Interrupt
     (Item   : in out Console;
      Signal : Rose.Capabilities.Capability);

   overriding function Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Stream_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Reader_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Writer_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Console);
   --  Drop what was typed before the checkpoint (#523).

   overriding function Restorable_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   function Is_Display_Key
     (Code      : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
      return Boolean;
   --  Code, typed with Modifiers, is Ctrl+Alt+D, which moves the console
   --  onto the display server and back (#655). A letter typed with
   --  Control is its control character, but D is taken too.

   procedure On_Events;
   --  The surface has events: read them all, and give each key to the
   --  line discipline.

   procedure Unblock_Readers;
   --  A key has been typed: let a Read or a Read_Key that is held go
   --  ahead, if it can now: the lock's while the console is locked, and
   --  the session's while it isn't.

   procedure Lock_Console;
   --  Show the lock's screen, keep the session's echo and line editing,
   --  and turn both on for the lock prompt.

   function Held (Screen : Text_Console.Screen_Kind) return Boolean;
   --  True if Screen is the session's, and the console is locked: the
   --  reads of the session's terminal wait for the unlock.

   function Refused (Screen : Text_Console.Screen_Kind) return Boolean;
   --  True if Screen is the lock's, and the console isn't locked: the
   --  reads of the lock's terminal fail, and it can't change echo or line
   --  editing.

   procedure Set_Echo
     (Screen  : Text_Console.Screen_Kind;
      Enabled : Boolean);

   procedure Set_Editing
     (Screen  : Text_Console.Screen_Kind;
      Enabled : Boolean);
   --  Turn echo or line editing on or off for the terminal of Screen: in
   --  the line discipline if Screen is shown, or for the unlock if it is
   --  the session's and the console is locked.

   Server_Context    : aliased Rose.Server.Server_Context;
   The_Console       : aliased Console;
   The_Lock_Terminal : aliased Console;
   The_Lock          : aliased Lock_Object;
   The_Opener        : aliased Opener;

   Lock_Taken : Boolean := False;
   --  The lock process has the console's lock: the console locks at every
   --  restore.

   Locked : Boolean := False;
   --  The lock's screen is shown.

   Session_Started : Boolean := False;
   --  The supervisor has started a session, and hasn't ended it. Without
   --  one, the display server stays locked once it is locked, so that
   --  only the sign-in surface is shown until someone signs in (ADR 0067,
   --  section 2).

   Session_Editing : Boolean := True;
   Session_Echo    : Boolean := True;
   --  The session's line editing and echo, while the console is locked.

   Opener_Set        : Boolean := False;
   --  A session is set, and its copies of the opener's cap work.

   Console_Buffer : Storage_Array (1 .. 4096)
     with Alignment => 4096;

   Events_Signal_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   --  The console's signal cap for the surface's events, which each
   --  surface that it moves onto is given.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of the state that Write_State writes (#1094).

   Taken_Over : Boolean := False;
   --  True if Read_State took the state of the version that this one
   --  replaces.

   type Surface_Kind is (No_Surface, Screen_Surface, Own_Window);
   --  The surface the console is on, in the state: none, during a session
   --  on the display server, the screen driver's, or the console's own
   --  window on the display server.

   Taken_Surface : Surface_Kind := No_Surface;
   --  The surface that the old version was on.

   Console_Id       : Rose.Objects.Capability_Identifier := 0;
   Lock_Terminal_Id : Rose.Objects.Capability_Identifier := 0;
   Lock_Id          : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id    : Rose.Objects.Capability_Identifier := 0;
   Opener_Id        : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the old version's objects had, which clients'
   --  caps name: the sessions', the lock process's, restore's, and those
   --  of the session's copies of the opener.

   Interrupt_Name : constant String := "interrupt";
   Events_Name    : constant String := "events-signal";
   --  The names of the server's caps in the state.

   -----------
   -- Clear --
   -----------

   overriding procedure Clear (Item : in out Console) is
   begin
      Surface_Console.Screen.Operate
        (Item.Screen, (Kind => Text_Console.Clear));
   end Clear;

   --------------------------
   -- Clear_To_End_Of_Line --
   --------------------------

   overriding procedure Clear_To_End_Of_Line (Item : in out Console) is
   begin
      Surface_Console.Screen.Operate
        (Item.Screen, (Kind => Text_Console.Clear_To_End_Of_Line));
   end Clear_To_End_Of_Line;

   ----------------------
   -- Console_Lock_Cap --
   ----------------------

   overriding function Console_Lock_Cap
     (Item : in out Lock_Object)
      return Rose.Capabilities.Capability
   is (Lock_Server.Cap_Of (Server_Context, Item));

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Console         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Console_Buffer'Address, Console_Buffer'Last);

      --  The command's only role is Cap_Set_Service: its own caps are
      --  install caps, in the slots that surface-console.driver puts them
      --  in, which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Rescind_Cap     => Surface_Console.Rescind_Cap,
         Create_Signal   => Create_Signal_Cap,
         Handle_Signal   => Surface_Console.Handle_Signal_Cap);
      Text_Console.Serial.Start
        (Command_Line_Cap, Serial_Data_Cap, Serial_Status_Cap);

      The_Lock_Terminal.Screen := Text_Console.Lock_Screen;

      if Taken_Over then

         --  The old version's objects, with their identifiers, so that
         --  the caps that its clients hold reach this version. Its signal
         --  caps reach this version too, since it takes over the old
         --  version's endpoints: the surface, the display server and the
         --  lock process keep theirs.

         Console_Server.Attach
           (Server_Context, The_Console'Access, Console_Id);
         Lock_Terminal_Server.Attach
           (Server_Context, The_Lock_Terminal'Access, Lock_Terminal_Id);
         Lock_Server.Attach (Server_Context, The_Lock'Access, Lock_Id);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Console'Access, Restorable_Id);
         Opener_Server.Attach
           (Server_Context, The_Opener'Access, Opener_Id);

         Text_Console.Interrupts.Hold (Locked);

         --  Move onto the surface that the old version was on, which maps
         --  its buffer here, and draw the cells on it.

         Surface_Console.Screen.Notify (Events_Signal_Cap);
         Surface_Console.Screen.Move_To
           ((case Taken_Surface is
               when No_Surface     => Rose.Capabilities.Null_Capability,
               when Screen_Surface => Surface_Console.Surface_Cap,
               when Own_Window     =>
                 Surface_Console.Display.Own_Window_Surface));

      else
         Surface_Console.Screen.Open;

         Console_Server.Publish (Server_Context, The_Console'Access);
         Lock_Terminal_Server.Attach
           (Server_Context, The_Lock_Terminal'Access);
         Lock_Server.Attach (Server_Context, The_Lock'Access);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Console'Access);
         Opener_Server.Attach (Server_Context, The_Opener'Access);

         Events_Signal_Cap :=
           Rose.System_Calls.Create_Signal_Cap (Events_Signal);
         Surface_Console.Screen.Notify (Events_Signal_Cap);
         Surface_Console.Display.Set_Requests
           (Rose.System_Calls.Create_Signal_Cap (Request_Signal));
         Surface_Console.Display.Set_Sign_Out
           (Rose.System_Calls.Create_Signal_Cap (Sign_Out_Signal));
         Surface_Console.Display.Set_Text_Mode
           (Rose.System_Calls.Create_Signal_Cap (Text_Mode_Signal));
      end if;

      Text_Console.Interrupts.Set_Reader
        (Console_Server.Identifier_Of
           (Server_Context, The_Console'Access));

      Rose.Server.Set_Signal_Handler
        (Server_Context, Events_Signal, On_Events'Access);
      Rose.Server.Set_Signal_Handler
        (Server_Context, Request_Signal,
         Surface_Console.Windows.Open_Window'Access);
      Rose.Server.Set_Signal_Handler
        (Server_Context, Sign_Out_Signal, On_Sign_Out'Access);
      Rose.Server.Set_Signal_Handler
        (Server_Context, Text_Mode_Signal, On_Text_Mode'Access);

      Rose.Replacement.Attach
        (Server_Context'Access, Write_State'Access, Cap_Set_Service);

      Console := The_Console.Session_Console_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------------
   -- Disable_Echo --
   ------------------

   overriding procedure Disable_Echo (Item : in out Console) is
   begin
      Set_Echo (Item.Screen, False);
   end Disable_Echo;

   --------------------------
   -- Disable_Line_Editing --
   --------------------------

   overriding procedure Disable_Line_Editing (Item : in out Console) is
   begin
      Set_Editing (Item.Screen, False);
   end Disable_Line_Editing;

   -----------------
   -- Enable_Echo --
   -----------------

   overriding procedure Enable_Echo (Item : in out Console) is
   begin
      Set_Echo (Item.Screen, True);
   end Enable_Echo;

   -------------------------
   -- Enable_Line_Editing --
   -------------------------

   overriding procedure Enable_Line_Editing (Item : in out Console) is
   begin
      Set_Editing (Item.Screen, True);
   end Enable_Line_Editing;

   ----------------
   -- End_Opener --
   ----------------

   procedure End_Opener is
   begin
      if Opener_Set then
         Rose.System_Calls.Rescind_Cap
           (Opener_Server.Cap_Of (Server_Context, The_Opener));
         Opener_Set := False;
      end if;
   end End_Opener;

   -----------------
   -- End_Session --
   -----------------

   overriding procedure End_Session (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.End_Session;
      End_Opener;

      --  Signed out: the display shows only the sign-in surface until the
      --  next sign-in (ADR 0067, section 2). The console has its own
      --  window again, behind it, while nobody is signed in (#1715).

      Session_Started := False;
      Surface_Console.Display.Show_Own_Window (True);
      Surface_Console.Display.Lock;
   end End_Session;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item    : in out Console;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word)
   is
   begin
      Columns := Rose.Words.Word (Surface_Console.Screen.Columns);
      Rows := Rose.Words.Word (Surface_Console.Screen.Rows (Item.Screen));
   end Get_Size;

   ----------
   -- Held --
   ----------

   function Held (Screen : Text_Console.Screen_Kind) return Boolean
   is (Locked and then Screen = Text_Console.Session_Screen);

   ---------------
   -- Is_Locked --
   ---------------

   overriding function Is_Locked
     (Item : in out Lock_Object)
      return Boolean
   is (Locked);

   --------------------
   -- Is_Display_Key --
   --------------------

   function Is_Display_Key
     (Code      : Rose.Words.Word;
      Modifiers : Rose.Words.Word)
      return Boolean
   is
      use type Rose.Words.Word;
   begin
      return Modifiers = Rose.Keys.Control + Rose.Keys.Alt
        and then (Code = 4
                  or else Code = Character'Pos ('d')
                  or else Code = Character'Pos ('D'));
   end Is_Display_Key;

   ------------------
   -- Lock_Console --
   ------------------

   procedure Lock_Console is
   begin
      if not Locked then
         Session_Editing := Surface_Console.Line_Discipline.Editing;
         Session_Echo := Surface_Console.Line_Discipline.Echoing;
         Locked := True;
         Text_Console.Interrupts.Hold (True);
      end if;

      Surface_Console.Line_Discipline.Set_Editing (True);
      Surface_Console.Line_Discipline.Set_Echo (True);
      Surface_Console.Screen.Show (Text_Console.Lock_Screen);
   end Lock_Console;

   -------------------
   -- Lock_Terminal --
   -------------------

   overriding function Lock_Terminal
     (Item : in out Lock_Object)
      return Rose.Interfaces.Screens.Terminal.Terminal_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Rose.Interfaces.Screens.Terminal.Client.From_Cap
        (Lock_Terminal_Server.Cap_Of (Server_Context, The_Lock_Terminal));
   end Lock_Terminal;

   ---------------------------
   -- Lockable_Terminal_Cap --
   ---------------------------

   overriding function Lockable_Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Lockable_Terminal_Interface));

   -----------------
   -- Move_Cursor --
   -----------------

   overriding procedure Move_Cursor
     (Item   : in out Console;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word)
   is
   begin
      Surface_Console.Screen.Operate
        (Item.Screen,
         (Text_Console.Move_Cursor,
          Natural (Rose.Words.Word'Min (Column, 65_535)),
          Natural (Rose.Words.Word'Min (Row, 65_535))));
   end Move_Cursor;

   ---------------
   -- On_Events --
   ---------------

   procedure On_Events is
      use Rose.Words;
      use Ada.Streams;
      Buffer : Stream_Element_Array (1 .. 16 * Event_Bytes);
      Last   : Stream_Element_Offset;

      function Get_Word (Offset : Stream_Element_Offset) return Word_32;
      --  The word at Offset in Buffer, in the machine's byte order

      function Image (Value : Word_32) return String;
      --  Value in decimal, with no space before it

      function Signed_Image (Value : Word_32) return String
      is (if Value >= 2 ** 31
          then "-" & Image (Word_32'Last - Value + 1)
          else Image (Value));
      --  Value, an Integer_32 word, in decimal

      --------------
      -- Get_Word --
      --------------

      function Get_Word (Offset : Stream_Element_Offset) return Word_32 is
         Result : Word_32 := 0;
      begin
         for I in reverse Offset .. Offset + 3 loop
            Result := Result * 256 + Word_32 (Buffer (I));
         end loop;
         return Result;
      end Get_Word;

      -----------
      -- Image --
      -----------

      function Image (Value : Word_32) return String is
         Digits_Of : String (1 .. 10);
         First     : Positive := Digits_Of'Last + 1;
         Rest      : Word_32 := Value;
      begin
         loop
            First := First - 1;
            Digits_Of (First) := Character'Val (48 + Natural (Rest mod 10));
            Rest := Rest / 10;
            exit when Rest = 0;
         end loop;
         return Digits_Of (First .. Digits_Of'Last);
      end Image;

      Resized : Boolean := False;
      Toggle  : Boolean := False;

   begin
      loop
         Surface_Console.Screen.Read_Events (Buffer, Last);
         exit when Last < Buffer'First;

         declare
            Start : Stream_Element_Offset := Buffer'First;
         begin
            while Start + Event_Bytes - 1 <= Last loop
               if Get_Word (Start) = Key_Event
                 and then Is_Display_Key
                   (Word (Get_Word (Start + 4) mod 2 ** 24),
                    Word (Get_Word (Start + 8) mod 8))
               then

                  --  Ctrl+Alt+D moves the console onto the display
                  --  server, or back (#655). It is the console's, and no
                  --  reader sees it. The move waits until the events are
                  --  read, since they are the surface's that the console
                  --  is leaving.

                  Toggle := True;
               elsif Get_Word (Start) = Key_Event then
                  Surface_Console.Line_Discipline.On_Key
                    (Word (Get_Word (Start + 4) mod 2 ** 24),
                     Word (Get_Word (Start + 8) mod 8));

               --  The display server has given the console's surface a
               --  new size, and a new buffer (#655).

               elsif Get_Word (Start) = Size_Event then
                  Resized := True;

               --  The console has no use for the pointer (ADR 0022), and
               --  only traces it, with pointer-trace on the kernel's
               --  command line (#588).

               elsif Get_Word (Start) = Pointer_Event then
                  Text_Console.Serial.Trace
                    ("pointer: " & Image (Get_Word (Start + 4))
                     & " " & Image (Get_Word (Start + 8))
                     & " " & Image (Get_Word (Start + 12)));
               elsif Get_Word (Start) = Wheel_Event then
                  Text_Console.Serial.Trace
                    ("wheel: " & Signed_Image (Get_Word (Start + 4)));
               end if;
               Start := Start + Event_Bytes;
            end loop;
         end;
      end loop;

      --  While the console is locked, it stays where it is.

      if Toggle and then not Locked then
         declare
            Was_On : constant Boolean := Surface_Console.Display.On_Display;
         begin
            Surface_Console.Display.Toggle;

            --  Onto the display server, with someone signed in: the
            --  user's own settings are given to it (#1326), and the
            --  user's display start script runs (#1327).

            if not Was_On and then Surface_Console.Display.On_Display then
               Surface_Console.Windows.Give_Overrides;
               Surface_Console.Windows.Run_Start_Script;
            end if;
         end;
      elsif Resized then
         Surface_Console.Screen.Resized;
      end if;

      Unblock_Readers;
   end On_Events;

   -----------------
   -- On_Sign_Out --
   -----------------

   procedure On_Sign_Out is
   begin
      Sign_Out;
   end On_Sign_Out;

   ------------------
   -- On_Text_Mode --
   ------------------

   procedure On_Text_Mode is
   begin
      if not Locked and then Surface_Console.Display.On_Display then
         Surface_Console.Display.Toggle;
      end if;
   end On_Text_Mode;

   ------------------
   -- Open_Surface --
   ------------------

   overriding function Open_Surface
     (Item : in out Opener)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
      Surface_Cap : Rose.Capabilities.Capability;
   begin
      Surface_Console.Windows.Open_Surface (Surface_Cap);
      return Rose.Interfaces.Screens.Surface.Client.From_Cap (Surface_Cap);
   end Open_Surface;

   --------------------------
   -- Open_Toolbar_Surface --
   --------------------------

   overriding function Open_Toolbar_Surface
     (Item   : in out Opener;
      Width  : Rose.Words.Word;
      At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
      Surface_Cap : Rose.Capabilities.Capability;
   begin
      Surface_Console.Windows.Open_Toolbar_Surface
        (Width, At_End, Surface_Cap);
      return Rose.Interfaces.Screens.Surface.Client.From_Cap (Surface_Cap);
   end Open_Toolbar_Surface;

   -----------------
   -- Open_Window --
   -----------------

   overriding procedure Open_Window (Item : in out Opener) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Open;
   end Open_Window;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Console;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
   begin
      Buffer := (others => 0);
      Last := 0;

      if Refused (Item.Screen) then
         raise Program_Error with "the console is not locked";
      elsif not Held (Item.Screen)
        and then Surface_Console.Line_Discipline.Ready
      then
         Surface_Console.Line_Discipline.Take (Buffer, Last);
      else

         --  Hold the request until a line is complete, or until the
         --  unlock: Unblock_Readers unblocks it, and this is called again.

         Rose.Server.Block_Current_Request (Server_Context);
      end if;
   end Read;

   --------------
   -- Read_Key --
   --------------

   overriding procedure Read_Key
     (Item      : in out Console;
      Key       : out Rose.Words.Word;
      Modifiers : out Rose.Words.Word)
   is
   begin
      Key := 0;
      Modifiers := 0;

      if Refused (Item.Screen) then
         raise Program_Error with "the console is not locked";
      elsif Held (Item.Screen) then

         --  The session's line editing is kept for the unlock, and the
         --  call waits for it.

         if Session_Editing then
            raise Program_Error with "line editing is on";
         end if;

         Rose.Server.Block_Current_Request (Server_Context);
      elsif Surface_Console.Line_Discipline.Editing then
         raise Program_Error with "line editing is on";
      elsif Surface_Console.Line_Discipline.Key_Ready then
         Surface_Console.Line_Discipline.Take_Key (Key, Modifiers);
      else

         --  Hold the request until a key is typed: Unblock_Readers
         --  unblocks it, and this is called again.

         Rose.Server.Block_Current_Request (Server_Context);
      end if;
   end Read_Key;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State
           with "surface-console: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Console_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Lock_Terminal_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Lock_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Opener_Id);

      Boolean'Read (Stream, Lock_Taken);
      Boolean'Read (Stream, Locked);
      Boolean'Read (Stream, Session_Started);
      Boolean'Read (Stream, Session_Editing);
      Boolean'Read (Stream, Session_Echo);
      Boolean'Read (Stream, Opener_Set);
      Surface_Kind'Read (Stream, Taken_Surface);

      Surface_Console.Screen.Read_State (Stream);
      Surface_Console.Line_Discipline.Read_State (Stream);
      Surface_Console.Display.Read_State (Stream, Named);
      Surface_Console.Windows.Read_State (Stream, Named);

      Text_Console.Interrupts.Set (Named.Cap (Interrupt_Name));
      Events_Signal_Cap := Named.Cap (Events_Name);

      if Taken_Surface = Own_Window
        and then Surface_Console.Display.Own_Window_Surface
                   = Rose.Capabilities.Null_Capability
      then
         raise Rose.Replacement.Bad_State
           with "surface-console: no window to move onto";
      end if;

      Taken_Over := True;
   end Read_State;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of
         (Server_Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      --  The screen driver redraws the screen, so only the input is
      --  left: what was typed before the checkpoint isn't for the
      --  program that reads next (#523). Each boot has its own kernel
      --  command line, which says whether to copy and trace.

      Surface_Console.Line_Discipline.Discard_Input;

      --  Once the lock is given out, a restore always locks the console
      --  (ADR 0018), and its screen shows the lock's until the unlock.

      if Lock_Taken then
         Lock_Console;
      end if;

      Text_Console.Serial.Start
        (Command_Line_Cap, Serial_Data_Cap, Serial_Status_Cap);
   end Restored;

   -------------
   -- Refused --
   -------------

   function Refused (Screen : Text_Console.Screen_Kind) return Boolean
   is (not Locked and then Screen = Text_Console.Lock_Screen);

   ------------
   -- Scroll --
   ------------

   overriding procedure Scroll
     (Item  : in out Console;
      Lines : Interfaces.Integer_32)
   is
      use type Interfaces.Integer_32;
   begin
      Surface_Console.Screen.Operate
        (Item.Screen,
         (Text_Console.Scroll,
          Integer (Interfaces.Integer_32'Max
                     (-65_536, Interfaces.Integer_32'Min (Lines, 65_536)))));
   end Scroll;

   --------------------
   -- Set_Attributes --
   --------------------

   overriding procedure Set_Attributes
     (Item          : in out Console;
      Bold          : Boolean;
      Reverse_Video : Boolean)
   is
   begin
      Surface_Console.Screen.Operate
        (Item.Screen, (Text_Console.Set_Attributes, (Bold, Reverse_Video)));
   end Set_Attributes;

   -------------------------
   -- Set_Cap_Set_Service --
   -------------------------

   overriding procedure Set_Cap_Set_Service
     (Item            : in out Console;
      Cap_Set_Service : in out
        Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Display.Set_Cap_Set_Service
        (Cap_Set_Service.Bank_Constructor_Cap);
   end Set_Cap_Set_Service;

   ------------------
   -- Set_Commands --
   ------------------

   overriding procedure Set_Commands
     (Item     : in out Console;
      Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Display.Set_Commands (Commands.Lookup_Cap);
   end Set_Commands;

   ------------------------
   -- Set_Display_Server --
   ------------------------

   overriding procedure Set_Display_Server
     (Item            : in out Console;
      Server          : in out
        Rose.Interfaces.Processes.Launch.Launch_Object'Class;
      Cap_Set_Service : in out
        Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Display.Set_Server
        (Server.Launch_Cap, Cap_Set_Service.Bank_Constructor_Cap);
   end Set_Display_Server;

   --------------------------
   -- Set_Display_Settings --
   --------------------------

   overriding procedure Set_Display_Settings
     (Item     : in out Console;
      Settings : in out Rose.Interfaces.Common.Tree.Tree_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Display.Set_Settings (Settings.Tree_Cap);
   end Set_Display_Settings;

   --------------
   -- Set_Echo --
   --------------

   procedure Set_Echo
     (Screen  : Text_Console.Screen_Kind;
      Enabled : Boolean)
   is
   begin
      if Held (Screen) then
         Session_Echo := Enabled;
      elsif not Refused (Screen) then
         Surface_Console.Line_Discipline.Set_Echo (Enabled);
      end if;
   end Set_Echo;

   -----------------
   -- Set_Editing --
   -----------------

   procedure Set_Editing
     (Screen  : Text_Console.Screen_Kind;
      Enabled : Boolean)
   is
   begin
      if Held (Screen) then
         Session_Editing := Enabled;
      elsif not Refused (Screen) then
         Surface_Console.Line_Discipline.Set_Editing (Enabled);
      end if;
   end Set_Editing;

   --------------
   -- Set_Http --
   --------------

   overriding procedure Set_Http
     (Item : in out Console;
      Http : in out Rose.Interfaces.Network.Http.Http_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Http (Http.Http_Cap);
   end Set_Http;

   -------------------
   -- Set_Interrupt --
   -------------------

   overriding procedure Set_Interrupt
     (Item   : in out Console;
      Signal : Rose.Capabilities.Capability)
   is
   begin
      if Item.Screen = Text_Console.Session_Screen then
         Text_Console.Interrupts.Set (Signal);
      else
         Text_Console.Interrupts.Drop (Signal);
      end if;
   end Set_Interrupt;

   -----------------
   -- Set_Network --
   -----------------

   overriding procedure Set_Network
     (Item   : in out Console;
      Hosts  : in out
        Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
      Status : in out Rose.Interfaces.Network.Status.Status_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Network
        (Hosts.Remote_Hosts_Cap, Status.Status_Cap);
   end Set_Network;

   -------------------
   -- Set_Observing --
   -------------------

   overriding procedure Set_Observing
     (Item      : in out Console;
      Observing : in out Rose.Interfaces.Processes.Observing
        .Observing_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Observing (Observing.Observing_Cap);
   end Set_Observing;

   ------------------
   -- Set_Packages --
   ------------------

   overriding procedure Set_Packages
     (Item     : in out Console;
      Packages : in out
        Rose.Interfaces.Packages.Installed.Installed_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Packages (Packages.Installed_Cap);
   end Set_Packages;

   ----------------
   -- Set_Random --
   ----------------

   overriding procedure Set_Random
     (Item   : in out Console;
      Random : in out Rose.Interfaces.Entropy.Random.Random_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Random (Random.Random_Cap);
   end Set_Random;

   ------------------
   -- Set_Resolver --
   ------------------

   overriding procedure Set_Resolver
     (Item     : in out Console;
      Resolver : in out
        Rose.Interfaces.Network.Resolver.Resolver_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Resolver (Resolver.Resolver_Cap);
   end Set_Resolver;

   ------------------
   -- Set_Services --
   ------------------

   overriding procedure Set_Services
     (Item   : in out Console;
      Clock  : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
      Timer  : in out Rose.Interfaces.Time.Timer.Timer_Object'Class;
      Rights : in out Rose.Interfaces.Users.Rights.Rights_Object'Class;
      System : in out
        Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Services
        (Clock.Clock_Cap, Timer.Timer_Cap, Rights.Rights_Cap,
         System.Fixed_Directory_Cap);
   end Set_Services;

   -----------------
   -- Set_Session --
   -----------------

   overriding procedure Set_Session
     (Item     : in out Console;
      User     : in out Rose.Interfaces.Users.User.User_Object'Class;
      Commands : in out Rose.Interfaces.Commands.Lookup.Lookup_Object'Class;
      Windows  : in out Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      Rescind  : in out Rose.Interfaces.Caps.Cap.Cap_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Session
        (User.User_Cap, Commands.Lookup_Cap, Windows.Bank_Cap,
         Rescind.Cap_Cap);
      Start_Opener;
   end Set_Session;

   --------------
   -- Set_Sink --
   --------------

   overriding procedure Set_Sink
     (Item : in out Console;
      Sink : in out Rose.Interfaces.Entropy.Sink.Sink_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Sink (Sink.Sink_Cap);
   end Set_Sink;

   --------------------
   -- Set_Statistics --
   --------------------

   overriding procedure Set_Statistics
     (Item       : in out Console;
      Statistics : in out Rose.Interfaces.Processes.System_Statistics
        .System_Statistics_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Statistics
        (Statistics.System_Statistics_Cap);
   end Set_Statistics;

   --------------------------
   -- Set_System_Directory --
   --------------------------

   overriding procedure Set_System_Directory
     (Item   : in out Console;
      System : in out
        Rose.Interfaces.Files.Fixed_Directory.Fixed_Directory_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Display.Set_System (System.Fixed_Directory_Cap);
   end Set_System_Directory;

   -----------------------
   -- Set_User_Packages --
   -----------------------

   overriding procedure Set_User_Packages
     (Item     : in out Console;
      Packages : in out
        Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_User_Packages (Packages.Maintenance_Cap);
   end Set_User_Packages;

   -----------------
   -- Set_Viewing --
   -----------------

   overriding procedure Set_Viewing
     (Item    : in out Console;
      Viewing : in out Rose.Interfaces.Files.Viewing_Kind_Table
        .Viewing_Kind_Table_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Viewing (Viewing.Viewing_Kind_Table_Cap);
   end Set_Viewing;

   ---------------
   -- Set_Zones --
   ---------------

   overriding procedure Set_Zones
     (Item  : in out Console;
      Zones : in out Rose.Interfaces.Time.Zones.Zones_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Windows.Set_Zones (Zones.Zones_Cap);
   end Set_Zones;

   ---------------------
   -- Sign_In_Surface --
   ---------------------

   overriding function Sign_In_Surface
     (Item : in out Lock_Object)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Rose.Interfaces.Screens.Surface.Client.From_Cap
        (Surface_Console.Display.Sign_In_Surface);
   end Sign_In_Surface;

   overriding function Sign_In_Surface
     (Item : in out Console)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      --  The supervisor asks for it to launch login with no session set,
      --  as after the install, when nothing has locked the display yet.

      if not Session_Started then
         Surface_Console.Display.Lock;
      end if;

      return Rose.Interfaces.Screens.Surface.Client.From_Cap
        (Surface_Console.Display.Sign_In_Surface);
   end Sign_In_Surface;

   --------------
   -- Sign_Out --
   --------------

   overriding procedure Sign_Out (Item : in out Opener) is
      pragma Unreferenced (Item);
   begin
      Sign_Out;
   end Sign_Out;

   procedure Sign_Out is
   begin
      if Locked or else not Session_Started then
         return;
      end if;

      Surface_Console.Line_Discipline.End_Input;
      Unblock_Readers;
   end Sign_Out;

   ------------------
   -- Start_Opener --
   ------------------

   procedure Start_Opener is
   begin
      End_Opener;
      Opener_Set := True;
      Surface_Console.Windows.Set_Opener
        (Opener_Server.Cap_Of (Server_Context, The_Opener));
   end Start_Opener;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Server_Context);
   end Start_Server;

   -------------------
   -- Start_Session --
   -------------------

   overriding procedure Start_Session (Item : in out Console) is
   begin
      if not Surface_Console.Windows.Has_Session then
         raise Program_Error with "no session is set";
      end if;

      --  The console's own Terminal, which the server keeps: the start
      --  script runs on it, as the session's petal at the console does.

      --  Signed in: the display shows the session's windows, unless a
      --  restore has locked the console since (ADR 0067, section 2).

      Session_Started := True;
      if not Locked then
         Surface_Console.Display.Unlock;
      end if;

      --  Signing in opens no terminal (#1715): the console's own window
      --  goes, and the start script, or Ctrl+Alt+Return, opens what the
      --  user wants.

      Surface_Console.Display.Show_Own_Window (False);

      Surface_Console.Windows.Start_Session
        (Console_Server.Cap_Of
           (Server_Context, Item, Console_Interfaces.Terminal_Interface));
   end Start_Session;

   ----------------
   -- Stream_Cap --
   ----------------

   overriding function Stream_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Stream_Interface)
       else Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Stream_Interface));

   -----------------------
   -- Reader_Cap --
   -----------------------

   overriding function Reader_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Reader_Interface)
       else Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Reader_Interface));

   -----------------------
   -- Writer_Cap --
   -----------------------

   overriding function Writer_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Writer_Interface)
       else Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Writer_Interface));

   ------------------
   -- Terminal_Cap --
   ------------------

   overriding function Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Terminal_Interface)
       else Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Terminal_Interface));

   -------------------------
   -- Surface_Console_Cap --
   -------------------------

   overriding function Surface_Console_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Surface_Console_Interface));

   -------------------------
   -- Session_Console_Cap --
   -------------------------

   overriding function Session_Console_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of (Server_Context, Item));

   ---------------
   -- Take_Lock --
   ---------------

   overriding function Take_Lock
     (Item : in out Console)
      return Rose.Interfaces.Screens.Console_Lock.Console_Lock_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if Lock_Taken then
         raise Program_Error with "the lock has been taken";
      end if;

      Lock_Taken := True;
      return Rose.Interfaces.Screens.Console_Lock.Client.From_Cap
        (Lock_Server.Cap_Of (Server_Context, The_Lock));
   end Take_Lock;

   ---------------------
   -- Unblock_Readers --
   ---------------------

   procedure Unblock_Readers is
      Identifier : constant Rose.Objects.Capability_Identifier :=
        (if Locked
         then Lock_Terminal_Server.Identifier_Of
           (Server_Context, The_Lock_Terminal'Access)
         else Console_Server.Identifier_Of
           (Server_Context, The_Console'Access));
   begin
      --  Each is unblocked only if it can go ahead now, since a request
      --  that blocks again would hold back the reply to the call that
      --  brought the key. The terminal whose screen isn't shown has no
      --  keys: the session's waits for the unlock, and the lock's fails.

      if Surface_Console.Line_Discipline.Ready then
         Rose.Server.Unblock
           (Server_Context, Rose.Interfaces.Screens.Terminal.Read_Endpoint,
            Identifier);
      end if;

      if Surface_Console.Line_Discipline.Key_Ready then
         Rose.Server.Unblock
           (Server_Context,
            Rose.Interfaces.Screens.Terminal.Read_Key_Endpoint,
            Identifier);
      end if;
   end Unblock_Readers;

   ------------
   -- Unlock --
   ------------

   overriding procedure Unlock (Item : in out Lock_Object) is
      pragma Unreferenced (Item);
   begin
      if not Locked then
         return;
      end if;

      --  The password is read already; drop anything typed after it, so
      --  the session doesn't read it.

      Locked := False;
      Text_Console.Interrupts.Hold (False);
      Surface_Console.Line_Discipline.Discard_Input;
      Surface_Console.Line_Discipline.Set_Editing (Session_Editing);
      Surface_Console.Line_Discipline.Set_Echo (Session_Echo);
      Surface_Console.Screen.Show (Text_Console.Session_Screen);

      --  Trellis locked the whole display when it was restored, and shows
      --  only the sign-in surface until it is unlocked too. With no
      --  session, it stays locked for the supervisor's sign-in.

      if Session_Started then
         Surface_Console.Display.Unlock;
      end if;
   end Unlock;

   -------------------
   -- Window_Opener --
   -------------------

   overriding function Window_Opener
     (Item : in out Console)
      return Rose.Interfaces.Screens.Window_Opener.Window_Opener_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      if not Opener_Set then
         raise Program_Error with "no session is set";
      end if;

      return Rose.Interfaces.Screens.Window_Opener.Client.From_Cap
        (Opener_Server.Cap_Of (Server_Context, The_Opener));
   end Window_Opener;

   -----------------------
   -- Window_Opener_Cap --
   -----------------------

   overriding function Window_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability
   is (Opener_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Session_Opener.Window_Opener_Interface));

   ------------------------
   -- Surface_Opener_Cap --
   ------------------------

   overriding function Surface_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability
   is (Opener_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Session_Opener.Surface_Opener_Interface));

   ------------------------
   -- Toolbar_Opener_Cap --
   ------------------------

   overriding function Toolbar_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability
   is (Opener_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Session_Opener.Toolbar_Opener_Interface));

   ------------------------
   -- Session_Opener_Cap --
   ------------------------

   overriding function Session_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability
   is (Opener_Server.Cap_Of (Server_Context, Item));

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Console;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
      S : String (1 .. Natural (Buffer'Length));
      for S'Address use Buffer'Address;
      pragma Import (Ada, S);
   begin
      Surface_Console.Screen.Put (Item.Screen, S);
   end Write;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability);
      --  Name Cap, if it is a cap.

      ---------
      -- Add --
      ---------

      procedure Add (Name : String; Cap : Rose.Capabilities.Capability) is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Named.Add (Name, Cap);
         end if;
      end Add;

      Current : constant Rose.Capabilities.Capability :=
                  Surface_Console.Screen.Current_Surface;
      Kind    : Surface_Kind;

   begin
      if Current = Rose.Capabilities.Null_Capability then
         Kind := No_Surface;
      elsif Current = Surface_Console.Surface_Cap then
         Kind := Screen_Surface;
      elsif Current = Surface_Console.Display.Own_Window_Surface then
         Kind := Own_Window;
      else
         raise Program_Error with "surface-console: on an unknown surface";
      end if;

      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Console_Server.Identifier_Of (Server_Context, The_Console'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Lock_Terminal_Server.Identifier_Of
           (Server_Context, The_Lock_Terminal'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Lock_Server.Identifier_Of (Server_Context, The_Lock'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Server_Context, The_Console'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Opener_Server.Identifier_Of (Server_Context, The_Opener'Access));

      Boolean'Write (Stream, Lock_Taken);
      Boolean'Write (Stream, Locked);
      Boolean'Write (Stream, Session_Started);
      Boolean'Write (Stream, Session_Editing);
      Boolean'Write (Stream, Session_Echo);
      Boolean'Write (Stream, Opener_Set);
      Surface_Kind'Write (Stream, Kind);

      Surface_Console.Screen.Write_State (Stream);
      Surface_Console.Line_Discipline.Write_State (Stream);
      Surface_Console.Display.Write_State (Stream, Named);
      Surface_Console.Windows.Write_State (Stream, Named);

      Add (Interrupt_Name, Text_Console.Interrupts.Current);
      Add (Events_Name, Events_Signal_Cap);
   end Write_State;

end Surface_Console.Server;
