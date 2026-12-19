with System.Storage_Elements;

with Interfaces;

with Rose.Keys;
with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Event_Listener.Server;
with Rose.Interfaces.Devices.Event_Source.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Console_Lock.Client;
with Rose.Interfaces.Screens.Console_Lock.Server;
with Rose.Interfaces.Screens.Lockable_Terminal.Server;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Screens.Terminal.Server;

with Text_Console;
with Text_Console.Serial;

with Text_Console.Interrupts;
with VGA_Console.Line_Discipline;
with VGA_Console.Screen;

package body VGA_Console.Server is

   use type Text_Console.Screen_Kind;

   package Terminal_Server renames
     Rose.Interfaces.Screens.Lockable_Terminal.Server;
   package Lock_Terminal_Server renames
     Rose.Interfaces.Screens.Terminal.Server;
   package Lock_Server renames
     Rose.Interfaces.Screens.Console_Lock.Server;

   --  The console is the terminal (#454): it draws what it is written, it
   --  listens to the keyboard's events, and its line discipline gives what
   --  is typed to whoever reads it. It also gets the restore notification
   --  (ADR 0004).
   --
   --  It has two terminals (ADR 0018, section 5, #507). The session's is
   --  published, as a Lockable_Terminal. The lock's is another object of
   --  the same type, attached as a Terminal, which the lock process gets
   --  from the console's Console_Lock. Each terminal writes to its own
   --  screen. While the console is locked, the lock's screen is shown, and
   --  the session's reads are held; while it isn't, the lock's reads fail.

   type Console is limited new
     Terminal_Server.Lockable_Terminal_Interface
     and Lock_Terminal_Server.Terminal_Interface
     and Rose.Interfaces.Devices.Event_Listener.Server.Event_Listener_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with record
        Screen : Text_Console.Screen_Kind := Text_Console.Session_Screen;
     end record;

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

   overriding function Take_Lock
     (Item : in out Console)
      return Rose.Interfaces.Screens.Console_Lock.Console_Lock_Object'Class;

   overriding procedure On_Event
     (Item : in out Console;
      Code : Rose.Words.Word);

   overriding procedure Restored (Item : in out Console);

   --  The console's caps for its interfaces, from the server packages it
   --  is attached to.

   overriding function Lockable_Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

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

   overriding function Event_Listener_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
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
   --  The null cap: a text console has no display server (ADR 0067,
   --  section 3).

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

   Lock_Taken : Boolean := False;
   --  The lock process has the console's lock: the console locks at every
   --  restore.

   Locked : Boolean := False;
   --  The lock's screen is shown.

   Session_Editing : Boolean := True;
   Session_Echo    : Boolean := True;
   --  The session's line editing and echo, while the console is locked.

   Console_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the console's objects with the
   --  identifiers below, which are the old version's.

   Console_Id       : Rose.Objects.Capability_Identifier := 0;
   Lock_Terminal_Id : Rose.Objects.Capability_Identifier := 0;
   Lock_Id          : Rose.Objects.Capability_Identifier := 0;
   Listener_Id      : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id    : Rose.Objects.Capability_Identifier := 0;

   Interrupt_Name : constant String := "interrupt";
   --  The session's Interrupt signal cap, in the handover's named caps.

   -----------
   -- Clear --
   -----------

   overriding procedure Clear (Item : in out Console) is
   begin
      VGA_Console.Screen.Operate (Item.Screen, (Kind => Text_Console.Clear));
   end Clear;

   --------------------------
   -- Clear_To_End_Of_Line --
   --------------------------

   overriding procedure Clear_To_End_Of_Line (Item : in out Console) is
   begin
      VGA_Console.Screen.Operate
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
      --  install caps, in the slots that vga-console.driver puts them in,
      --  which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);
      Text_Console.Serial.Start
        (Command_Line_Cap, Serial_Data_Cap, Serial_Status_Cap);

      The_Lock_Terminal.Screen := Text_Console.Lock_Screen;

      if Taken_Over then

         --  The old version's objects, with their identifiers, so that
         --  the caps that its clients hold reach this version: the
         --  keyboard's listener cap among them, so the keyboard needs
         --  nothing.

         Terminal_Server.Attach
           (Server_Context, The_Console'Access, Console_Id);
         Lock_Terminal_Server.Attach
           (Server_Context, The_Lock_Terminal'Access, Lock_Terminal_Id);
         Lock_Server.Attach (Server_Context, The_Lock'Access, Lock_Id);
         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Server_Context, The_Console'Access, Listener_Id);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Console'Access, Restorable_Id);

         Text_Console.Interrupts.Hold (Locked);

         --  Put back the screen that is shown, as a restore does.

         VGA_Console.Screen.Redraw;

      else
         VGA_Console.Screen.Map;

         Terminal_Server.Publish (Server_Context, The_Console'Access);
         Lock_Terminal_Server.Attach
           (Server_Context, The_Lock_Terminal'Access);
         Lock_Server.Attach (Server_Context, The_Lock'Access);
         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Server_Context, The_Console'Access);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Console'Access);

         --  The console reads the keyboard itself (#454).

         declare
            Keyboard : Rose.Interfaces.Devices.Event_Source.Client
              .Event_Source_Client;
         begin
            Rose.Interfaces.Devices.Event_Source.Client
              .Open (Keyboard, Event_Source_Cap);
            Rose.Interfaces.Devices.Event_Source.Client.Add_Listener
              (Keyboard, The_Console);
         end;
      end if;

      Text_Console.Interrupts.Set_Reader
        (Terminal_Server.Identifier_Of
           (Server_Context, The_Console'Access));

      Rose.Replacement.Attach
        (Server_Context'Access, Write_State'Access, Cap_Set_Service);

      Console := Terminal_Server.Cap_Of (Server_Context, The_Console);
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

   ------------------------
   -- Event_Listener_Cap --
   ------------------------

   overriding function Event_Listener_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Event_Listener.Server.Cap_Of
         (Server_Context, Item));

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
      Columns := Rose.Words.Word (VGA_Console.Screen.Columns);
      Rows := Rose.Words.Word (VGA_Console.Screen.Rows);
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

   ------------------
   -- Lock_Console --
   ------------------

   procedure Lock_Console is
   begin
      if not Locked then
         Session_Editing := VGA_Console.Line_Discipline.Editing;
         Session_Echo := VGA_Console.Line_Discipline.Echoing;
         Locked := True;
         Text_Console.Interrupts.Hold (True);
      end if;

      VGA_Console.Line_Discipline.Set_Editing (True);
      VGA_Console.Line_Discipline.Set_Echo (True);
      VGA_Console.Screen.Show (Text_Console.Lock_Screen);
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
   is (Terminal_Server.Cap_Of (Server_Context, Item));

   -----------------
   -- Move_Cursor --
   -----------------

   overriding procedure Move_Cursor
     (Item   : in out Console;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word)
   is
   begin
      VGA_Console.Screen.Operate
        (Item.Screen,
         (Text_Console.Move_Cursor,
          Natural (Rose.Words.Word'Min (Column, 65_535)),
          Natural (Rose.Words.Word'Min (Row, 65_535))));
   end Move_Cursor;

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Item : in out Console;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      VGA_Console.Line_Discipline.On_Key
        (Rose.Keys.Key_Of (Code), Rose.Keys.Modifiers_Of (Code));
      Unblock_Readers;
   end On_Event;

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
        and then VGA_Console.Line_Discipline.Ready
      then
         VGA_Console.Line_Discipline.Take (Buffer, Last);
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
      elsif VGA_Console.Line_Discipline.Editing then
         raise Program_Error with "line editing is on";
      elsif VGA_Console.Line_Discipline.Key_Ready then
         VGA_Console.Line_Discipline.Take_Key (Key, Modifiers);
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
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State
           with "vga-console: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Console_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Lock_Terminal_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Lock_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Listener_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);

      Boolean'Read (Stream, Lock_Taken);
      Boolean'Read (Stream, Locked);
      Boolean'Read (Stream, Session_Editing);
      Boolean'Read (Stream, Session_Echo);

      VGA_Console.Screen.Read_State (Stream);
      VGA_Console.Line_Discipline.Read_State (Stream);

      Text_Console.Interrupts.Set (Named.Cap (Interrupt_Name));

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Reader_Interface)
       else Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Lockable_Terminal.Reader_Interface));

   -------------
   -- Refused --
   -------------

   function Refused (Screen : Text_Console.Screen_Kind) return Boolean
   is (not Locked and then Screen = Text_Console.Lock_Screen);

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
      --  What was typed before the checkpoint isn't for the program that
      --  reads next (#523).

      VGA_Console.Line_Discipline.Discard_Input;

      --  Once the lock is given out, a restore always locks the console
      --  (ADR 0018), and the session's screen isn't drawn until the
      --  unlock. Without a lock, the screen is put back as it was.

      if Lock_Taken then
         VGA_Console.Screen.Map;
         Lock_Console;
      else
         VGA_Console.Screen.Redraw;
      end if;

      --  This boot's command line says whether to copy to COM2.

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
      use type Interfaces.Integer_32;
   begin
      VGA_Console.Screen.Operate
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
      VGA_Console.Screen.Operate
        (Item.Screen, (Text_Console.Set_Attributes, (Bold, Reverse_Video)));
   end Set_Attributes;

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
         VGA_Console.Line_Discipline.Set_Echo (Enabled);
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
         VGA_Console.Line_Discipline.Set_Editing (Enabled);
      end if;
   end Set_Editing;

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
        (Rose.Capabilities.Null_Capability);
   end Sign_In_Surface;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Server_Context);
   end Start_Server;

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
       else Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Lockable_Terminal.Stream_Interface));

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

   ------------------
   -- Terminal_Cap --
   ------------------

   overriding function Terminal_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of (Server_Context, Item)
       else Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Lockable_Terminal.Terminal_Interface));

   ---------------------
   -- Unblock_Readers --
   ---------------------

   procedure Unblock_Readers is
      Identifier : constant Rose.Objects.Capability_Identifier :=
        (if Locked
         then Lock_Terminal_Server.Identifier_Of
           (Server_Context, The_Lock_Terminal'Access)
         else Terminal_Server.Identifier_Of
           (Server_Context, The_Console'Access));
   begin
      --  Each is unblocked only if it can go ahead now, since a request
      --  that blocks again would hold back the reply to the call that
      --  brought the key. The terminal whose screen isn't shown has no
      --  keys: the session's waits for the unlock, and the lock's fails.

      if VGA_Console.Line_Discipline.Ready then
         Rose.Server.Unblock
           (Server_Context, Rose.Interfaces.Screens.Terminal.Read_Endpoint,
            Identifier);
      end if;

      if VGA_Console.Line_Discipline.Key_Ready then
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
      VGA_Console.Line_Discipline.Discard_Input;
      VGA_Console.Line_Discipline.Set_Editing (Session_Editing);
      VGA_Console.Line_Discipline.Set_Echo (Session_Echo);
      VGA_Console.Screen.Show (Text_Console.Session_Screen);
   end Unlock;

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
      VGA_Console.Screen.Put (Item.Screen, S);
   end Write;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Terminal_Server.Identifier_Of (Server_Context, The_Console'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Lock_Terminal_Server.Identifier_Of
           (Server_Context, The_Lock_Terminal'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Lock_Server.Identifier_Of (Server_Context, The_Lock'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Event_Listener.Server.Identifier_Of
           (Server_Context, The_Console'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Server_Context, The_Console'Access));

      Boolean'Write (Stream, Lock_Taken);
      Boolean'Write (Stream, Locked);
      Boolean'Write (Stream, Session_Editing);
      Boolean'Write (Stream, Session_Echo);

      VGA_Console.Screen.Write_State (Stream);
      VGA_Console.Line_Discipline.Write_State (Stream);

      if Text_Console.Interrupts.Current
        /= Rose.Capabilities.Null_Capability
      then
         Named.Add (Interrupt_Name, Text_Console.Interrupts.Current);
      end if;
   end Write_State;

   ----------------
   -- Writer_Cap --
   ----------------

   overriding function Writer_Cap
     (Item : in out Console)
      return Rose.Capabilities.Capability
   is (if Item.Screen = Text_Console.Lock_Screen
       then Lock_Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Terminal.Writer_Interface)
       else Terminal_Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Lockable_Terminal.Writer_Interface));

end VGA_Console.Server;
