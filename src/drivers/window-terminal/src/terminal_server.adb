with System.Storage_Elements;

with Interfaces;

with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.Words;

with Rose.Core.Session_Client;

with Rose.Interfaces.Commands.Lookup.Client;
with Rose.Interfaces.Common.Resource.Server;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Screens.Terminal.Server;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Keys;

with Text_Console;

with Text_Console.Interrupts;
with Surface_Console.Line_Discipline;
with Surface_Console.Screen;

package body Terminal_Server is

   use System.Storage_Elements;

   --  The terminal is the console's drawing and line discipline on a
   --  window of the display server (#586). Its keys come from the
   --  window's events, which the window signals; a Close event, or the
   --  session releasing the window, ends it.

   Events_Signal : constant := 8;
   --  The terminal's own signal bit for the window's events.

   Key_Event     : constant := 1;
   Size_Event    : constant := 4;
   Close_Event   : constant := 6;
   Event_Bytes   : constant := 16;

   package Terminal_Server_Interface renames
     Rose.Interfaces.Screens.Terminal.Server;

   type Terminal_Object is limited new
     Terminal_Server_Interface.Terminal_Interface with null record;

   overriding procedure Read
     (Item   : in out Terminal_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Item   : in out Terminal_Object;
      Buffer : Ada.Streams.Stream_Element_Array);

   overriding procedure Get_Size
     (Item    : in out Terminal_Object;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word);

   overriding procedure Move_Cursor
     (Item   : in out Terminal_Object;
      Column : Rose.Words.Word;
      Row    : Rose.Words.Word);

   overriding procedure Clear (Item : in out Terminal_Object);

   overriding procedure Clear_To_End_Of_Line (Item : in out Terminal_Object);

   overriding procedure Scroll
     (Item  : in out Terminal_Object;
      Lines : Interfaces.Integer_32);

   overriding procedure Set_Attributes
     (Item          : in out Terminal_Object;
      Bold          : Boolean;
      Reverse_Video : Boolean);

   overriding procedure Read_Key
     (Item      : in out Terminal_Object;
      Key       : out Rose.Words.Word;
      Modifiers : out Rose.Words.Word);

   overriding procedure Disable_Line_Editing (Item : in out Terminal_Object);

   overriding procedure Enable_Line_Editing (Item : in out Terminal_Object);

   overriding procedure Enable_Echo (Item : in out Terminal_Object);

   overriding procedure Disable_Echo (Item : in out Terminal_Object);

   overriding procedure Set_Interrupt
     (Item   : in out Terminal_Object;
      Signal : Rose.Capabilities.Capability);

   overriding function Terminal_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability;

   overriding function Stream_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability;

   overriding function Reader_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability;

   overriding function Writer_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability;

   type Window_Object is limited new
     Rose.Interfaces.Common.Resource.Server.Resource_Interface
     with null record;
   --  The window, as the session sees it: the session releases it when
   --  the user's program ends, and the terminal ends.

   overriding procedure Release (Item : in out Window_Object);

   overriding function Resource_Cap
     (Item : in out Window_Object)
      return Rose.Capabilities.Capability;

   procedure Exit_Process (Status : Integer);
   pragma Import (C, Exit_Process, "exit");
   pragma No_Return (Exit_Process);
   --  End the process, which destroys its bank, and so the session's
   --  below it (ADR 0015).

   procedure Finish
     with No_Return;
   --  Release the window, and end.

   procedure On_Events;
   --  The window has events: read them all, and give each key to the
   --  line discipline.

   procedure Unblock_Readers;
   --  A key has been typed: let a Read or a Read_Key that is held go
   --  ahead, if it can now.

   Context      : aliased Rose.Server.Server_Context;
   The_Terminal : aliased Terminal_Object;
   The_Window   : aliased Window_Object;

   Invocation_Buffer : Storage_Array (1 .. 4096)
     with Alignment => 4096;

   Events_Signal_Cap : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
   --  The terminal's signal cap for the window's events, which the
   --  surface holds, and which a new version takes over (#1094).

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's, and doesn't launch a session.

   Terminal_Id : Rose.Objects.Capability_Identifier := 0;
   Window_Id   : Rose.Objects.Capability_Identifier := 0;

   Interrupt_Name : constant String := "interrupt";
   Events_Name    : constant String := "events-signal";
   --  The names of the server's caps in the state.

   -----------
   -- Clear --
   -----------

   overriding procedure Clear (Item : in out Terminal_Object) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate ((Kind => Text_Console.Clear));
   end Clear;

   --------------------------
   -- Clear_To_End_Of_Line --
   --------------------------

   overriding procedure Clear_To_End_Of_Line
     (Item : in out Terminal_Object)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate
        ((Kind => Text_Console.Clear_To_End_Of_Line));
   end Clear_To_End_Of_Line;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Surface  : Rose.Capabilities.Capability;
      User     : Rose.Capabilities.Capability;
      Commands : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Timer    : Rose.Capabilities.Capability;
      Rights   : Rose.Capabilities.Capability;
      System   : Rose.Capabilities.Capability;
      Hosts    : Rose.Capabilities.Capability;
      Status   : Rose.Capabilities.Capability;
      Resolver : Rose.Capabilities.Capability;
      Http     : Rose.Capabilities.Capability;
      Stats    : Rose.Capabilities.Capability;
      Observe  : Rose.Capabilities.Capability;
      Viewing  : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Random   : Rose.Capabilities.Capability;
      Packages : Rose.Capabilities.Capability;
      Layer    : Rose.Capabilities.Capability;
      Sink     : Rose.Capabilities.Capability;
      Windows  : Rose.Capabilities.Capability;
      Control  : out Rose.Capabilities.Capability)
   is
      procedure Start_Session;
      --  Open Surface, attach the terminal's objects, and launch session
      --  on the terminal. If the session can't start, say so, release
      --  Surface, and end.

      -------------------
      -- Start_Session --
      -------------------

      procedure Start_Session is
      begin
         Surface_Console.Screen.Open_On (Surface);

         Terminal_Server_Interface.Publish (Context, The_Terminal'Access);
         Text_Console.Interrupts.Set_Reader
           (Terminal_Server_Interface.Identifier_Of
              (Context, The_Terminal'Access));
         Rose.Interfaces.Common.Resource.Server.Attach
           (Context, The_Window'Access);

         Rose.Server.Set_Signal_Handler
           (Context, Events_Signal, On_Events'Access);
         Events_Signal_Cap :=
           Rose.System_Calls.Create_Signal_Cap (Events_Signal);
         Surface_Console.Screen.Notify (Events_Signal_Cap);

         --  The session runs the user's program on this terminal. Its
         --  launch completes before it touches the terminal, which serves
         --  it only once this returns.

         declare
            Lookup  : Rose.Interfaces.Commands.Lookup.Client
              .Lookup_Client :=
                Rose.Interfaces.Commands.Lookup.Client.From_Cap (Commands);
            Program : Rose.Interfaces.Processes.Launch.Launch_Object'Class :=
                        Lookup.Find ("session");
            Own     : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                        Rose.Interfaces.Storage.Bank.Client.From_Cap
                          (Rose.System_Calls.Own_Bank.Cap);
            Bank    : constant Rose.Interfaces.Storage.Bank
              .Bank_Object'Class :=
                Own.Create_Sub_Bank (0, 0);
         begin
            Rose.Core.Session_Client.Call
              (Endpoint         => Program.Launch_Command (Bank.Bank_Cap),
               Create_Endpoint  =>
                 Rose.System_Calls.Create_Endpoint_Capability,
               Rescind_Cap      => Rose.System_Calls.Rescind_Cap_Capability,
               Create_Signal    => Rose.System_Calls.Create_Signal_Capability,
               Handle_Signal    => Rose.System_Calls.Handle_Signal_Capability,
               Find_Command     => Commands,
               Console          => The_Terminal.Terminal_Cap,
               Clock_Service    => Clock,
               Timer_Service    => Timer,
               Rights_Service   => Rights,
               System_Directory => System,
               Remote_Hosts_Service => Hosts,
               Status_Service   => Status,
               Resolver_Service => Resolver,
               Http_Service     => Http,
               System_Statistics_Service => Stats,
               Observing_Service => Observe,
               Viewing_Kinds    => Viewing,
               Zones_Service    => Zones,
               Random_Service   => Random,
               Installed_Service => Packages,
               User_Packages    => Layer,
               Sink_Service     => Sink,
               Window_Service   => Windows,
               User             => User,
               Window           => The_Window.Resource_Cap);
         end;

      exception
         when others =>
            Surface_Console.Screen.Put
              ("window-terminal: the session didn't start"
               & Character'Val (13) & Character'Val (10));
            Finish;
      end Start_Session;

   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      if Taken_Over then

         --  The session's caps name the old version's Terminal and window,
         --  and the surface and the session's Set_Interrupt hold its signal
         --  caps, which reach this version, since it takes over the old
         --  version's endpoints. The session runs in a bank below the old
         --  version's, which moves below this version's (ADR 0032, section
         --  6), so it isn't launched again. A failure here fails the
         --  launch, and the old version carries on, with its window.

         Terminal_Server_Interface.Attach
           (Context, The_Terminal'Access, Terminal_Id);
         Text_Console.Interrupts.Set_Reader (Terminal_Id);
         Rose.Interfaces.Common.Resource.Server.Attach
           (Context, The_Window'Access, Window_Id);

         Rose.Server.Set_Signal_Handler
           (Context, Events_Signal, On_Events'Access);

         --  Move onto the window, which maps its buffer here, and draw the
         --  cells on it.

         Surface_Console.Screen.Notify (Events_Signal_Cap);
         Surface_Console.Screen.Move_To (Surface);
      else
         Start_Session;
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------------
   -- Disable_Echo --
   ------------------

   overriding procedure Disable_Echo (Item : in out Terminal_Object) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Echo (False);
   end Disable_Echo;

   --------------------------
   -- Disable_Line_Editing --
   --------------------------

   overriding procedure Disable_Line_Editing
     (Item : in out Terminal_Object)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Editing (False);
   end Disable_Line_Editing;

   -----------------
   -- Enable_Echo --
   -----------------

   overriding procedure Enable_Echo (Item : in out Terminal_Object) is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Echo (True);
   end Enable_Echo;

   -------------------------
   -- Enable_Line_Editing --
   -------------------------

   overriding procedure Enable_Line_Editing
     (Item : in out Terminal_Object)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Line_Discipline.Set_Editing (True);
   end Enable_Line_Editing;

   ------------
   -- Finish --
   ------------

   procedure Finish is
   begin
      begin
         Surface_Console.Screen.Release_Surface;
      exception
         when others =>
            null;
      end;
      Exit_Process (0);
   end Finish;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item    : in out Terminal_Object;
      Columns : out Rose.Words.Word;
      Rows    : out Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      Columns := Rose.Words.Word (Surface_Console.Screen.Columns);
      Rows := Rose.Words.Word (Surface_Console.Screen.Rows);
   end Get_Size;

   -----------------
   -- Move_Cursor --
   -----------------

   overriding procedure Move_Cursor
     (Item   : in out Terminal_Object;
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

      function Get_Word (Offset : Stream_Element_Offset) return Word_32;
      --  The word at Offset in Buffer, in the machine's byte order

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

      Resized : Boolean := False;
      Closed  : Boolean := False;

   begin
      loop
         Surface_Console.Screen.Read_Events (Buffer, Last);
         exit when Last < Buffer'First;

         declare
            Start : Stream_Element_Offset := Buffer'First;
         begin
            while Start + Event_Bytes - 1 <= Last loop
               declare
                  Kind      : constant Word := Word (Get_Word (Start));
                  Code      : constant Word :=
                                Word (Get_Word (Start + 4) mod 2 ** 24);
                  Modifiers : constant Word :=
                                Word (Get_Word (Start + 8) mod 8);
               begin

                  --  A key with Control and Alt that reaches a window is
                  --  one that the display server left to its client, such
                  --  as the console's Ctrl+Alt+D. It means nothing here,
                  --  and isn't typed: Ctrl+Alt+D would end the program's
                  --  input.

                  if Kind = Key_Event
                    and then (Modifiers and Rose.Keys.Control) /= 0
                    and then (Modifiers and Rose.Keys.Alt) /= 0
                  then
                     null;
                  elsif Kind = Key_Event then
                     Surface_Console.Line_Discipline.On_Key
                       (Code, Modifiers);
                  elsif Kind = Size_Event then
                     Resized := True;
                  elsif Kind = Close_Event then
                     Closed := True;
                  end if;
               end;
               Start := Start + Event_Bytes;
            end loop;
         end;
      end loop;

      if Closed then
         Finish;
      elsif Resized then
         Surface_Console.Screen.Resized;
      end if;

      Unblock_Readers;
   end On_Events;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Terminal_Object;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
   begin
      if Surface_Console.Line_Discipline.Ready then
         Surface_Console.Line_Discipline.Take (Buffer, Last);
      else
         Buffer := (others => 0);
         Last := 0;
         Rose.Server.Block_Current_Request (Context);
      end if;
   end Read;

   --------------
   -- Read_Key --
   --------------

   overriding procedure Read_Key
     (Item      : in out Terminal_Object;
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
         Rose.Server.Block_Current_Request (Context);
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
           with "window-terminal: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Terminal_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Window_Id);

      Surface_Console.Screen.Read_State (Stream);
      Surface_Console.Line_Discipline.Read_State (Stream);

      Events_Signal_Cap := Named.Cap (Events_Name);
      if Events_Signal_Cap = Rose.Capabilities.Null_Capability then
         raise Rose.Replacement.Bad_State
           with "window-terminal: no signal for the window's events";
      end if;

      Text_Console.Interrupts.Set (Named.Cap (Interrupt_Name));

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability
   is (Terminal_Server_Interface.Cap_Of
         (Context, Item, Rose.Interfaces.Screens.Terminal.Reader_Interface));

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Window_Object) is
      pragma Unreferenced (Item);
   begin
      Finish;
   end Release;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Window_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Common.Resource.Server.Cap_Of (Context, Item));

   ------------
   -- Scroll --
   ------------

   overriding procedure Scroll
     (Item  : in out Terminal_Object;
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
     (Item          : in out Terminal_Object;
      Bold          : Boolean;
      Reverse_Video : Boolean)
   is
      pragma Unreferenced (Item);
   begin
      Surface_Console.Screen.Operate
        ((Text_Console.Set_Attributes, (Bold, Reverse_Video)));
   end Set_Attributes;

   -------------------
   -- Set_Interrupt --
   -------------------

   overriding procedure Set_Interrupt
     (Item   : in out Terminal_Object;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      Text_Console.Interrupts.Set (Signal);
   end Set_Interrupt;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------
   -- Stream_Cap --
   ----------------

   overriding function Stream_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability
   is (Terminal_Server_Interface.Cap_Of
         (Context, Item, Rose.Interfaces.Screens.Terminal.Stream_Interface));

   ------------------
   -- Terminal_Cap --
   ------------------

   overriding function Terminal_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability
   is (Terminal_Server_Interface.Cap_Of (Context, Item));

   ---------------------
   -- Unblock_Readers --
   ---------------------

   procedure Unblock_Readers is
   begin
      if Surface_Console.Line_Discipline.Ready then
         Rose.Server.Unblock_Endpoint
           (Context, Rose.Interfaces.Screens.Terminal.Read_Endpoint);
      end if;

      if Surface_Console.Line_Discipline.Key_Ready then
         Rose.Server.Unblock_Endpoint
           (Context, Rose.Interfaces.Screens.Terminal.Read_Key_Endpoint);
      end if;
   end Unblock_Readers;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Terminal_Object;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
      pragma Unreferenced (Item);
      S : String (1 .. Natural (Buffer'Length));
      for S'Address use Buffer'Address;
      pragma Import (Ada, S);
   begin
      Surface_Console.Screen.Put (S);
   end Write;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;
      Interrupt : constant Rose.Capabilities.Capability :=
                    Text_Console.Interrupts.Current;
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Terminal_Server_Interface.Identifier_Of
           (Context, The_Terminal'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Common.Resource.Server.Identifier_Of
           (Context, The_Window'Access));

      --  The cells and the line discipline's modes, as surface-console
      --  writes them for its own handover. What was typed and not read
      --  isn't written (#523).

      Surface_Console.Screen.Write_State (Stream);
      Surface_Console.Line_Discipline.Write_State (Stream);

      Named.Add (Events_Name, Events_Signal_Cap);
      if Interrupt /= Rose.Capabilities.Null_Capability then
         Named.Add (Interrupt_Name, Interrupt);
      end if;
   end Write_State;

   ----------------
   -- Writer_Cap --
   ----------------

   overriding function Writer_Cap
     (Item : in out Terminal_Object)
      return Rose.Capabilities.Capability
   is (Terminal_Server_Interface.Cap_Of
         (Context, Item, Rose.Interfaces.Screens.Terminal.Writer_Interface));

end Terminal_Server;
