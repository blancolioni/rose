with Ada.Streams;
with System.Storage_Elements;

with Interfaces;

with Rose.Capabilities;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Bank_Constructor;
with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Commands.Lookup;
with Rose.Interfaces.Files.Fixed_Directory;
with Rose.Interfaces.Network.Remote_Hosts;
with Rose.Interfaces.Network.Resolver;
with Rose.Interfaces.Network.Status;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Session_Console;
with Rose.Interfaces.Screens.Session_Console.Server;
with Rose.Interfaces.Screens.Surface;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Surface_Opener;
with Rose.Interfaces.Screens.Surface_Opener.Server;
with Rose.Interfaces.Screens.Terminal;
with Rose.Interfaces.Screens.Window_Opener;
with Rose.Interfaces.Screens.Window_Opener.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Time.Clock;
with Rose.Interfaces.Time.Timer;
with Rose.Interfaces.Users.Rights;
with Rose.Interfaces.Users.User;
with Rose.Keys;

with Text_Console;
with Text_Console.Serial;

with Surface_Console.Display;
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

   Key_Event     : constant := 1;
   Pointer_Event : constant := 2;
   Size_Event    : constant := 4;
   Wheel_Event   : constant := 5;
   Event_Bytes   : constant := 16;

   package Console_Server renames
     Rose.Interfaces.Screens.Session_Console.Server;
   package Console_Interfaces renames
     Rose.Interfaces.Screens.Session_Console;

   --  The console publishes Session_Console, whose ancestors are
   --  Surface_Console and the Terminal, so that the installer can give it
   --  the display server (#655), and the supervisor the session, for the
   --  windows it opens (#586).

   type Console is limited new
     Console_Server.Session_Console_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding procedure Set_Display_Server
     (Item            : in out Console;
      Server          : in out
        Rose.Interfaces.Processes.Launch.Launch_Object'Class;
      Cap_Set_Service : in out
        Rose.Interfaces.Caps.Bank_Constructor.Bank_Constructor_Object'Class);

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

   overriding procedure End_Session (Item : in out Console);

   overriding function Session_Console_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Window_Opener
     (Item : in out Console)
      return Rose.Interfaces.Screens.Window_Opener.Window_Opener_Object'Class;
   --  The session's Window_Opener (#1270), or raise if no session is set.

   package Opener_Server renames
     Rose.Interfaces.Screens.Surface_Opener.Server;

   --  The session's way to open windows (#1270), and surfaces for its
   --  commands (#1330). It is attached once, as a Surface_Opener, and the
   --  cap that a session is given is the Surface_Opener's, which serves a
   --  Window_Opener client too. When a session ends, the console rescinds
   --  that cap: every copy that the session was given fails, wherever it
   --  went, and the copies that the next session is given work.

   type Opener is limited new Opener_Server.Surface_Opener_Interface
     with null record;

   overriding procedure Open_Window (Item : in out Opener);

   overriding function Open_Surface
     (Item : in out Opener)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Window_Opener_Cap
     (Item : in out Opener)
      return Rose.Capabilities.Capability;

   overriding function Surface_Opener_Cap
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
   --  ahead, if it can now.

   Server_Context : Rose.Server.Server_Context;
   The_Console    : aliased Console;
   The_Opener     : aliased Opener;
   Opener_Set     : Boolean := False;
   --  A session is set, and its copies of the opener's cap work.

   Console_Buffer : Storage_Array (1 .. 4096)
     with Alignment => 4096;

   -----------
   -- Clear --
   -----------

   overriding procedure Clear (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate ((Kind => Text_Console.Clear));
   end Clear;

   --------------------------
   -- Clear_To_End_Of_Line --
   --------------------------

   overriding procedure Clear_To_End_Of_Line (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate
        ((Kind => Text_Console.Clear_To_End_Of_Line));
   end Clear_To_End_Of_Line;

   ------------------
   -- Disable_Echo --
   ------------------

   overriding procedure Disable_Echo (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Echo (False);
   end Disable_Echo;

   --------------------------
   -- Disable_Line_Editing --
   --------------------------

   overriding procedure Disable_Line_Editing (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Editing (False);
   end Disable_Line_Editing;

   -----------------
   -- Enable_Echo --
   -----------------

   overriding procedure Enable_Echo (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Echo (True);
   end Enable_Echo;

   -------------------------
   -- Enable_Line_Editing --
   -------------------------

   overriding procedure Enable_Line_Editing (Item : in out Console) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Editing (True);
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
   end End_Session;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item    : in out Console;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      Columns := Rose.Words.Word (Surface_Console.Screen.Columns);
      Rows := Rose.Words.Word (Surface_Console.Screen.Rows);
   end Get_Size;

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

   -----------------
   -- Move_Cursor --
   -----------------

   overriding procedure Move_Cursor
     (Item   : in out Console;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate
        ((Text_Console.Move_Cursor,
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

      function Get_Word (Offset : Stream_Element_Offset) return Word;
      --  The word at Offset in Buffer, in the machine's byte order

      function Image (Value : Word) return String;
      --  Value in decimal, with no space before it

      function Signed_Image (Value : Word) return String
      is (if Value >= 2 ** 31
          then "-" & Image (Word'Last - Value + 1)
          else Image (Value));
      --  Value, an Integer_32 word, in decimal

      --------------
      -- Get_Word --
      --------------

      function Get_Word (Offset : Stream_Element_Offset) return Word is
         Result : Word := 0;
      begin
         for I in reverse Offset .. Offset + 3 loop
            Result := Result * 256 + Word (Buffer (I));
         end loop;
         return Result;
      end Get_Word;

      -----------
      -- Image --
      -----------

      function Image (Value : Word) return String is
         Digits_Of : String (1 .. 10);
         First     : Positive := Digits_Of'Last + 1;
         Rest      : Word := Value;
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
                   (Get_Word (Start + 4) mod 2 ** 24,
                    Get_Word (Start + 8) mod 8)
               then

                  --  Ctrl+Alt+D moves the console onto the display
                  --  server, or back (#655). It is the console's, and no
                  --  reader sees it. The move waits until the events are
                  --  read, since they are the surface's that the console
                  --  is leaving.

                  Toggle := True;
               elsif Get_Word (Start) = Key_Event then
                  Surface_Console.Line_Discipline.On_Key
                    (Get_Word (Start + 4) mod 2 ** 24,
                     Get_Word (Start + 8) mod 8);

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

      if Toggle then
         Surface_Console.Display.Toggle;
      elsif Resized then
         Surface_Console.Screen.Resized;
      end if;

      Unblock_Readers;
   end On_Events;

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
      pragma Unreferenced (Item);
   begin
      if Surface_Console.Line_Discipline.Ready then
         Surface_Console.Line_Discipline.Take (Buffer, Last);
      else

         --  Hold the request until a line is complete: Unblock_Readers
         --  unblocks it, and this is called again.

         Buffer := (others => 0);
         Last := 0;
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
      pragma Unreferenced (Item);
   begin
      Key := 0;
      Modifiers := 0;

      if Surface_Console.Line_Discipline.Editing then
         raise Program_Error with "line editing is on";
      elsif Surface_Console.Line_Discipline.Key_Ready then
         Surface_Console.Line_Discipline.Take_Key (Key, Modifiers);
      else

         --  Hold the request until a key is typed: Unblock_Readers
         --  unblocks it, and this is called again.

         Rose.Server.Block_Current_Request (Server_Context);
      end if;
   end Read_Key;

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
      Text_Console.Serial.Start
        (Command_Line_Cap, Serial_Data_Cap, Serial_Status_Cap);
   end Restored;

   ------------
   -- Scroll --
   ------------

   overriding procedure Scroll
     (Item  : in out Console;
      Lines : Interfaces.Integer_32)
   is
      pragma Unreferenced (Item);
      use type Interfaces.Integer_32;
   begin
      Surface_Console.Screen.Operate
        ((Text_Console.Scroll,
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
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate
        ((Text_Console.Set_Attributes, (Bold, Reverse_Video)));
   end Set_Attributes;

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
      Signal : Rose.Capabilities.Capability;
   begin
      Rose.System_Calls.Use_Buffer
        (Console_Buffer'Address, Console_Buffer'Last);

      Surface_Console.Screen.Open;

      Console_Server.Publish (Server_Context, The_Console'Access);
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Server_Context, The_Console'Access);
      Opener_Server.Attach (Server_Context, The_Opener'Access);

      Rose.Server.Set_Signal_Handler
        (Server_Context, Events_Signal, On_Events'Access);
      Signal := Rose.System_Calls.Create_Signal_Cap (Events_Signal);
      Surface_Console.Screen.Notify (Signal);

      Rose.Server.Set_Signal_Handler
        (Server_Context, Request_Signal,
         Surface_Console.Windows.Open_Window'Access);
      Surface_Console.Display.Set_Requests
        (Rose.System_Calls.Create_Signal_Cap (Request_Signal));

      Rose.Server.Start_Server (Server_Context);
   end Start_Server;

   ----------------
   -- Stream_Cap --
   ----------------

   overriding function Stream_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Stream_Interface));

   -----------------------
   -- Reader_Cap --
   -----------------------

   overriding function Reader_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Reader_Interface));

   -----------------------
   -- Writer_Cap --
   -----------------------

   overriding function Writer_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
         (Server_Context, Item,
          Console_Interfaces.Writer_Interface));

   ------------------
   -- Terminal_Cap --
   ------------------

   overriding function Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Console_Server.Cap_Of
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

   ---------------------
   -- Unblock_Readers --
   ---------------------

   procedure Unblock_Readers is
   begin
      --  Each is unblocked only if it can go ahead now, since a request
      --  that blocks again would hold back the reply to the call that
      --  brought the key.

      if Surface_Console.Line_Discipline.Ready then
         Rose.Server.Unblock_Endpoint
           (Server_Context, Rose.Interfaces.Screens.Terminal.Read_Endpoint);
      end if;

      if Surface_Console.Line_Discipline.Key_Ready then
         Rose.Server.Unblock_Endpoint
           (Server_Context, Rose.Interfaces.Screens.Terminal
             .Read_Key_Endpoint);
      end if;
   end Unblock_Readers;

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
          Rose.Interfaces.Screens.Surface_Opener.Window_Opener_Interface));

   ------------------------
   -- Surface_Opener_Cap --
   ------------------------

   overriding function Surface_Opener_Cap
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
      pragma Unreferenced (Item);
      S : String (1 .. Natural (Buffer'Length));
      for S'Address use Buffer'Address;
      pragma Import (Ada, S);
   begin
      Surface_Console.Screen.Put (S);
   end Write;

end Surface_Console.Server;
