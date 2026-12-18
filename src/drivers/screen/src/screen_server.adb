with System.Storage_Elements;

with Interfaces;

with Rose.Invocation;
with Rose.Keys;
with Rose.Objects;
with Rose.Server;
with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Devices.Event_Listener.Server;
with Rose.Interfaces.Devices.Input_Controller.Client;
with Rose.Interfaces.Devices.Pointer_Listener.Server;
with Rose.Interfaces.Storage.Region;
with Rose.Interfaces.Storage.Region.Client;
with Rose.Interfaces.Storage.Region_Access.Client;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Reader.Server;
with Rose.Interfaces.Screens.Screen.Server;
with Rose.Interfaces.Screens.Surface;

with Screen.Framebuffer;

package body Screen_Server is

   use Rose.Words;
   use type System.Address;
   use type Interfaces.Integer_32;

   --  The whole screen as one surface (ADR 0022, section 1). Its holder
   --  draws into the buffer, which both of them map shared, and Damage
   --  copies what it changed to the framebuffer. After a restore, the
   --  framebuffer is mapped again and drawn from the buffer. It is a
   --  Screen, so that a display server on it knows to draw the pointer's
   --  cursor (#589).

   type Screen_Surface is limited new
     Rose.Interfaces.Screens.Screen.Server.Screen_Interface
     and Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding procedure Get_Size
     (Item   : in out Screen_Surface;
      Width  : out Rose.Words.Word;
      Height : out Rose.Words.Word);

   overriding function Get_Buffer
     (Item : in out Screen_Surface)
      return Rose.Interfaces.Storage.Region_Access.Region_Access_Object'Class;

   overriding procedure Damage
     (Item   : in out Screen_Surface;
      X      : Rose.Words.Word;
      Y      : Rose.Words.Word;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word);

   overriding function Events
     (Item : in out Screen_Surface)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class;

   overriding procedure Get_Pointer
     (Item    : in out Screen_Surface;
      Over    : out Boolean;
      X       : out Interfaces.Integer_32;
      Y       : out Interfaces.Integer_32;
      Buttons : out Rose.Words.Word);

   overriding procedure Notify
     (Item   : in out Screen_Surface;
      Signal : Rose.Capabilities.Capability);

   overriding procedure Set_Cursor
     (Item  : in out Screen_Surface;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape);

   overriding procedure Release (Item : in out Screen_Surface);

   overriding procedure Restored (Item : in out Screen_Surface);

   overriding function Screen_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability;

   overriding function Surface_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability;

   --  The surface's events. The stream is also the keyboard's
   --  Event_Listener, which queues each key (#653), and the mouse's
   --  Pointer_Listener, which queues its movement and buttons (#588).

   type Event_Stream is limited new
     Rose.Interfaces.Streams.Reader.Server.Reader_Interface
     and Rose.Interfaces.Devices.Event_Listener.Server.Event_Listener_Interface
     and Rose.Interfaces.Devices.Pointer_Listener.Server
       .Pointer_Listener_Interface
     with null record;

   overriding procedure On_Event
     (Item : in out Event_Stream;
      Code : Rose.Words.Word);

   overriding function Event_Listener_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability;

   overriding procedure On_Pointer
     (Item    : in out Event_Stream;
      DX      : Interfaces.Integer_32;
      DY      : Interfaces.Integer_32;
      DZ      : Interfaces.Integer_32;
      Buttons : Rose.Words.Word);

   overriding function Pointer_Listener_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability;

   overriding procedure Read
     (Item   : in out Event_Stream;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding function Reader_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability;

   Server_Context : aliased Rose.Server.Server_Context;
   The_Surface    : aliased Screen_Surface;
   The_Events     : aliased Event_Stream;
   Queue          : Rose.Surface_Events.Event_Queue;
   --  The surface's events, until the holder reads them.

   Holder_Signal  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The signal cap that the holder gave with Notify, or null. While it
   --  isn't null, a Read of the events never waits.

   Buffer_Address : System.Address := System.Null_Address;
   Buffer_Access  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   Buffer_Region  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The surface's buffer, where this driver maps it, the Region_Access
   --  of its region, which the holder is given, and the region, which
   --  releases it. The region is the driver's, and the holder can't
   --  release it (#403). Without a framebuffer, the surface is 0 by 0
   --  and has no buffer. A checkpoint from before #1587 has no region
   --  cap, and the buffer can't be replaced.

   Old_Address    : System.Address := System.Null_Address;
   Old_Access     : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   Old_Region     : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   Replaced       : Boolean := False;
   --  After a restore in another mode, the buffer that the holder had,
   --  which it may still be drawing in, until it asks for the new one
   --  after the Size event (#1587), as trellis keeps a window's.

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;

   Pointer_X       : Interfaces.Integer_32 := 0;
   Pointer_Y       : Interfaces.Integer_32 := 0;
   Pointer_Buttons : Rose.Words.Word := 0;
   --  Where the pointer is, in the screen's pixels, kept on the screen,
   --  and the buttons that are down. It starts in the middle. One count
   --  of the mouse's is one pixel: acceleration belongs in the display
   --  server (#588).

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of the state that Write_State writes (#1094).

   Taken_Over : Boolean := False;
   --  True if Read_State took the state of the version that this one
   --  replaces.

   Surface_Id    : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id : Rose.Objects.Capability_Identifier := 0;
   Reader_Id     : Rose.Objects.Capability_Identifier := 0;
   Listener_Id   : Rose.Objects.Capability_Identifier := 0;
   Pointer_Id    : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the old version's objects had, which clients'
   --  caps name: the surface's holder's, ps2's listener caps, and
   --  restore's Restorable.

   Buffer_Name        : constant String := "buffer";
   Buffer_Access_Name : constant String := "buffer-access";
   Old_Name           : constant String := "old-buffer";
   Old_Access_Name    : constant String := "old-buffer-access";
   Signal_Name        : constant String := "holder-signal";
   --  The names of the caps in the state.

   procedure Map_Buffer
     (Region_Access : Rose.Capabilities.Capability;
      Address       : out System.Address);
   --  Map a buffer that the old version had, if Region_Access is a cap.

   procedure Redraw;
   --  Copy the whole buffer to the framebuffer.

   procedure New_Buffer;
   --  Reserve a buffer of the screen's size from the bank, and map it.

   procedure Free
     (Address       : in out System.Address;
      Region_Access : in out Rose.Capabilities.Capability;
      Region        : in out Rose.Capabilities.Capability);
   --  Unmap a buffer and release its region.

   procedure Replace_Buffer;
   --  The screen has a new size: a new buffer, and the holder's kept as
   --  the old one until it asks for the new one.

   procedure Event_Queued;
   --  An event has been queued: give a waiting Read it, and signal the
   --  holder.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Surface         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command has no Create_Endpoint role: its own is an install
      --  cap, in the slot that screen.driver puts it in, which an update
      --  keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Screen.Create_Endpoint_Cap);

      if Taken_Over then

         --  The buffers are the old version's regions, in the bank tree
         --  that this version takes over: map them again. The framebuffer
         --  is mapped again as after a restore, which also takes a mode
         --  that changed since the old version took it.

         Map_Buffer (Buffer_Access, Buffer_Address);
         Map_Buffer (Old_Access, Old_Address);

         Rose.Interfaces.Screens.Screen.Server.Attach
           (Server_Context, The_Surface'Access, Surface_Id);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Surface'Access, Restorable_Id);
         Rose.Interfaces.Streams.Reader.Server.Attach
           (Server_Context, The_Events'Access, Reader_Id);
         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Server_Context, The_Events'Access, Listener_Id);
         Rose.Interfaces.Devices.Pointer_Listener.Server.Attach
           (Server_Context, The_Events'Access, Pointer_Id);

         Restored (The_Surface);

      else
         declare
            Have_Framebuffer : Boolean;
         begin
            Screen.Framebuffer.Initialize (Have_Framebuffer);

            if Have_Framebuffer then
               New_Buffer;
               Redraw;
               Pointer_X :=
                 Interfaces.Integer_32 (Screen.Framebuffer.Width / 2);
               Pointer_Y :=
                 Interfaces.Integer_32 (Screen.Framebuffer.Height / 2);
            end if;
         end;

         Rose.Interfaces.Screens.Screen.Server.Publish
           (Server_Context, The_Surface'Access);
         Rose.Interfaces.Processes.Restorable.Server.Attach
           (Server_Context, The_Surface'Access);
         Rose.Interfaces.Streams.Reader.Server.Attach
           (Server_Context, The_Events'Access);
         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Server_Context, The_Events'Access);
         Rose.Interfaces.Devices.Pointer_Listener.Server.Attach
           (Server_Context, The_Events'Access);

         --  The screen holds the keyboard and the mouse, and the console
         --  on the surface takes its keys from the surface's events (ADR
         --  0022, #653, #588). A version that took over keeps the
         --  listeners' identifiers, so ps2's caps reach it already.

         declare
            use Rose.Interfaces.Devices.Input_Controller.Client;
            Input : Input_Controller_Client;
         begin
            Open (Input, Screen.Input_Cap);
            Add_Listener (Input, The_Events);
            Add_Pointer_Listener (Input, The_Events);
         end;
      end if;

      Rose.Replacement.Attach
        (Server_Context'Access, Write_State'Access, Cap_Set_Service);

      Surface := The_Surface.Screen_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------
   -- Damage --
   ------------

   overriding procedure Damage
     (Item   : in out Screen_Surface;
      X      : Rose.Words.Word;
      Y      : Rose.Words.Word;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
      Screen_Width  : constant Word := Screen.Framebuffer.Width;
      Screen_Height : constant Word := Screen.Framebuffer.Height;
   begin
      --  Cut the rectangle to the screen, without overflowing.

      if X < Screen_Width and then Y < Screen_Height then
         Screen.Framebuffer.Copy
           (Buffer  => Buffer_Address,
            X       => X,
            Y       => Y,
            Columns => Word'Min (Width, Screen_Width - X),
            Rows    => Word'Min (Height, Screen_Height - Y));
      end if;
   end Damage;

   ------------------------
   -- Event_Listener_Cap --
   ------------------------

   overriding function Event_Listener_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Event_Listener.Server.Cap_Of
         (Server_Context, Item));

   ------------------
   -- Event_Queued --
   ------------------

   procedure Event_Queued is
      use type Rose.Capabilities.Capability;
   begin
      Rose.Server.Unblock_Endpoint
        (Server_Context, Rose.Interfaces.Streams.Reader.Read_Endpoint);

      --  Invoking a signal cap never waits, so this can't deadlock with a
      --  holder that is calling the screen (ADR 0022, as amended).

      if Holder_Signal /= Rose.Capabilities.Null_Capability then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Holder_Signal);
            Rose.System_Calls.Invoke_Capability (Params);
         end;
      end if;
   end Event_Queued;

   ------------
   -- Events --
   ------------

   overriding function Events
     (Item : in out Screen_Surface)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Rose.Interfaces.Streams.Reader.Client.From_Cap
        (Rose.Interfaces.Streams.Reader.Server.Cap_Of
           (Server_Context, The_Events));
   end Events;

   ----------
   -- Free --
   ----------

   procedure Free
     (Address       : in out System.Address;
      Region_Access : in out Rose.Capabilities.Capability;
      Region        : in out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      if Address /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Address);
         Address := System.Null_Address;
      end if;

      --  Closing the region releases it, as trellis's Free does.

      if Region /= Rose.Capabilities.Null_Capability then
         declare
            Client : Rose.Interfaces.Storage.Region.Client.Region_Client;
         begin
            Rose.Interfaces.Storage.Region.Client.Open (Client, Region);
            Rose.Interfaces.Storage.Region.Client.Close (Client);
         end;
         Region := Rose.Capabilities.Null_Capability;
      end if;

      if Region_Access /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Region_Access);
         Region_Access := Rose.Capabilities.Null_Capability;
      end if;
   end Free;

   ----------------
   -- Get_Buffer --
   ----------------

   overriding function Get_Buffer
     (Item : in out Screen_Surface)
      return Rose.Interfaces.Storage.Region_Access.Region_Access_Object'Class
   is
      pragma Unreferenced (Item);
   begin

      --  After a new size, the holder asks for the new buffer: it has
      --  finished with the old one.

      if Replaced then
         Free (Old_Address, Old_Access, Old_Region);
         Replaced := False;
      end if;

      return Rose.Interfaces.Storage.Region_Access.Client.From_Cap
        (Buffer_Access);
   end Get_Buffer;

   -----------------
   -- Get_Pointer --
   -----------------

   overriding procedure Get_Pointer
     (Item    : in out Screen_Surface;
      Over    : out Boolean;
      X       : out Interfaces.Integer_32;
      Y       : out Interfaces.Integer_32;
      Buttons : out Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      --  The surface is the whole screen, so the pointer is always over
      --  it, unless there is no screen.

      Over := Buffer_Address /= System.Null_Address;
      X := (if Over then Pointer_X else 0);
      Y := (if Over then Pointer_Y else 0);
      Buttons := (if Over then Pointer_Buttons else 0);
   end Get_Pointer;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item   : in out Screen_Surface;
      Width  : out Rose.Words.Word;
      Height : out Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      Width := Screen.Framebuffer.Width;
      Height := Screen.Framebuffer.Height;
   end Get_Size;

   ----------------
   -- Map_Buffer --
   ----------------

   procedure Map_Buffer
     (Region_Access : Rose.Capabilities.Capability;
      Address       : out System.Address)
   is
      use type Rose.Capabilities.Capability;
   begin
      Address := System.Null_Address;
      if Region_Access /= Rose.Capabilities.Null_Capability then
         declare
            Client : Rose.Interfaces.Storage.Region_Access.Client
              .Region_Access_Client :=
                Rose.Interfaces.Storage.Region_Access.Client.From_Cap
                  (Region_Access);
         begin
            Address := Rose.Shared_Regions.Map (Client);
         end;
      end if;
   end Map_Buffer;

   ----------------
   -- New_Buffer --
   ----------------

   procedure New_Buffer is
      Bank   : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                 Rose.Interfaces.Storage.Bank.Client.From_Cap
                   (Screen.Bank_Cap);
      Region : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                 Bank.Reserve_Storage
                   (Word_64 (Screen.Framebuffer.Width)
                    * Word_64 (Screen.Framebuffer.Height) * 4);
   begin
      Buffer_Region := Region.Region_Cap;
      Buffer_Access := Region.Region_Access_Cap;
      Buffer_Address := Rose.Shared_Regions.Map (Region);
   end New_Buffer;

   ------------
   -- Notify --
   ------------

   overriding procedure Notify
     (Item   : in out Screen_Surface;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      Holder_Signal := Signal;
   end Notify;

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Item : in out Event_Stream;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      --  The keyboard gives a key and its modifiers in one word, which
      --  are the event's Code and State (surface.idl, #734).

      Rose.Surface_Events.Add
        (Queue, Rose.Surface_Events.Key_Event,
         Word_32 (Rose.Keys.Key_Of (Code)),
         Word_32 (Rose.Keys.Modifiers_Of (Code)));
      Event_Queued;
   end On_Event;

   ----------------
   -- On_Pointer --
   ----------------

   overriding procedure On_Pointer
     (Item    : in out Event_Stream;
      DX      : Interfaces.Integer_32;
      DY      : Interfaces.Integer_32;
      DZ      : Interfaces.Integer_32;
      Buttons : Rose.Words.Word)
   is
      pragma Unreferenced (Item);

      function Moved
        (Position : Interfaces.Integer_32;
         Change   : Interfaces.Integer_32;
         Size     : Rose.Words.Word)
         return Interfaces.Integer_32;
      --  Position moved by Change, kept from 0 to Size - 1

      function To_Word (Value : Interfaces.Integer_32) return Word_32
      is (Word_32'Mod (Value));

      -----------
      -- Moved --
      -----------

      function Moved
        (Position : Interfaces.Integer_32;
         Change   : Interfaces.Integer_32;
         Size     : Rose.Words.Word)
         return Interfaces.Integer_32
      is
         Result : constant Long_Long_Integer :=
                    Long_Long_Integer (Position) + Long_Long_Integer (Change);
      begin
         if Result < 0 or else Size = 0 then
            return 0;
         elsif Result >= Long_Long_Integer (Size) then
            return Interfaces.Integer_32 (Size - 1);
         else
            return Interfaces.Integer_32 (Result);
         end if;
      end Moved;

      Queued : Boolean := False;

   begin
      if Buffer_Address = System.Null_Address then
         return;
      end if;

      --  A move that the edge of the screen stops queues nothing.

      declare
         X : constant Interfaces.Integer_32 :=
               Moved (Pointer_X, DX, Screen.Framebuffer.Width);
         Y : constant Interfaces.Integer_32 :=
               Moved (Pointer_Y, DY, Screen.Framebuffer.Height);
      begin
         if X /= Pointer_X or else Y /= Pointer_Y
           or else Buttons /= Pointer_Buttons
         then
            Pointer_X := X;
            Pointer_Y := Y;
            Pointer_Buttons := Buttons;
            Rose.Surface_Events.Add_Pointer
              (Queue, To_Word (Pointer_X), To_Word (Pointer_Y),
               Word_32 (Pointer_Buttons));
            Queued := True;
         end if;
      end;

      if DZ /= 0 then
         Rose.Surface_Events.Add
           (Queue, Rose.Surface_Events.Wheel_Event, To_Word (DZ));
         Queued := True;
      end if;

      if Queued then
         Event_Queued;
      end if;
   end On_Pointer;

   --------------------------
   -- Pointer_Listener_Cap --
   --------------------------

   overriding function Pointer_Listener_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Pointer_Listener.Server.Cap_Of
         (Server_Context, Item));

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Event_Stream;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
      use type Rose.Capabilities.Capability;
   begin
      if Rose.Surface_Events.Is_Empty (Queue)
        and then Holder_Signal = Rose.Capabilities.Null_Capability
      then

         --  Wait for an event: Event_Queued unblocks the request, and this
         --  is called again.

         Buffer := (others => 0);
         Last := 0;
         Rose.Server.Block_Current_Request (Server_Context);
      else
         Rose.Surface_Events.Take (Queue, Buffer, Last);
      end if;
   end Read;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Ada.Streams.Stream_Element_Offset;
      use type Rose.Capabilities.Capability;
      Version : Rose.Words.Word_32;
      Length  : Ada.Streams.Stream_Element_Offset;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "screen: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Surface_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Reader_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Listener_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Pointer_Id);

      Screen.Framebuffer.Read_State (Stream);

      Interfaces.Integer_32'Read (Stream, Pointer_X);
      Interfaces.Integer_32'Read (Stream, Pointer_Y);
      Rose.Words.Word'Read (Stream, Pointer_Buttons);
      Boolean'Read (Stream, Replaced);

      --  The queued events, as Take gives them, which Add queues again
      --  in the same order.

      Ada.Streams.Stream_Element_Offset'Read (Stream, Length);
      if Length < 0
        or else Length > Rose.Surface_Events.Max_Events
                           * Rose.Surface_Events.Event_Bytes
        or else Length mod Rose.Surface_Events.Event_Bytes /= 0
      then
         raise Rose.Replacement.Bad_State with "screen: bad event queue";
      end if;

      declare
         Events : Ada.Streams.Stream_Element_Array (1 .. Length);
         Offset : Ada.Streams.Stream_Element_Offset := 1;
      begin
         Ada.Streams.Stream_Element_Array'Read (Stream, Events);
         while Offset < Length loop
            Rose.Surface_Events.Add
              (Queue,
               Kind   => Rose.Surface_Events.Word_At (Events, Offset),
               First  => Rose.Surface_Events.Word_At (Events, Offset + 4),
               Second => Rose.Surface_Events.Word_At (Events, Offset + 8),
               Third  => Rose.Surface_Events.Word_At (Events, Offset + 12));
            Offset := Offset + Rose.Surface_Events.Event_Bytes;
         end loop;
      end;

      Buffer_Region := Named.Cap (Buffer_Name);
      Buffer_Access := Named.Cap (Buffer_Access_Name);
      Old_Region := Named.Cap (Old_Name);
      Old_Access := Named.Cap (Old_Access_Name);
      Holder_Signal := Named.Cap (Signal_Name);

      if Replaced
        and then Old_Access = Rose.Capabilities.Null_Capability
      then
         raise Rose.Replacement.Bad_State with "screen: no old buffer";
      end if;

      Taken_Over := True;
   end Read_State;

   ------------
   -- Redraw --
   ------------

   procedure Redraw is
   begin
      Screen.Framebuffer.Copy
        (Buffer  => Buffer_Address,
         X       => 0,
         Y       => 0,
         Columns => Screen.Framebuffer.Width,
         Rows    => Screen.Framebuffer.Height);
   end Redraw;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Screen_Surface) is
      pragma Unreferenced (Item);
   begin
      --  The screen surface is never destroyed: it is handed from one
      --  holder to the next (ADR 0022, section 1).

      null;
   end Release;

   --------------------
   -- Replace_Buffer --
   --------------------

   procedure Replace_Buffer is
   begin

      --  If the holder hasn't asked for the last new buffer, it has never
      --  seen it, and it goes; the one the holder has stays the old one.

      if Replaced then
         Free (Buffer_Address, Buffer_Access, Buffer_Region);
      else
         Old_Address := Buffer_Address;
         Old_Access := Buffer_Access;
         Old_Region := Buffer_Region;
         Buffer_Address := System.Null_Address;
         Buffer_Access := Rose.Capabilities.Null_Capability;
         Buffer_Region := Rose.Capabilities.Null_Capability;
      end if;

      New_Buffer;
      Replaced := True;
   end Replace_Buffer;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Screens.Screen.Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Screen.Resource_Interface));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of
         (Server_Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Screen_Surface) is
      pragma Unreferenced (Item);
      use type Rose.Capabilities.Capability;
      Resized : Boolean;
   begin
      --  The buffer came back with the checkpoint (ADR 0025), and the
      --  framebuffer's pages didn't. A boot without the framebuffer, such
      --  as the install media's update entry in text mode (#1092), keeps
      --  the buffer, and Redraw draws nothing.

      if Buffer_Address /= System.Null_Address then
         Screen.Framebuffer.Restore
           (May_Resize => Buffer_Region /= Rose.Capabilities.Null_Capability,
            Resized    => Resized);

         --  A boot in another mode (#1587): a buffer of the new size, the
         --  pointer kept on the screen, and a Size event, after which the
         --  holder asks for the new buffer and draws it all.

         if Resized then
            Replace_Buffer;
            Pointer_X :=
              Interfaces.Integer_32'Min
                (Pointer_X,
                 Interfaces.Integer_32 (Screen.Framebuffer.Width) - 1);
            Pointer_Y :=
              Interfaces.Integer_32'Min
                (Pointer_Y,
                 Interfaces.Integer_32 (Screen.Framebuffer.Height) - 1);
            Rose.Surface_Events.Add
              (Queue, Rose.Surface_Events.Size_Event,
               Word_32 (Screen.Framebuffer.Width),
               Word_32 (Screen.Framebuffer.Height));
            Event_Queued;
         end if;

         Redraw;
      end if;
   end Restored;

   ----------------
   -- Screen_Cap --
   ----------------

   overriding function Screen_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Screens.Screen.Server.Cap_Of (Server_Context, Item));

   ----------------
   -- Set_Cursor --
   ----------------

   overriding procedure Set_Cursor
     (Item  : in out Screen_Surface;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape)
   is
      pragma Unreferenced (Item, Shape);
   begin
      --  The screen has no cursor of its own: the display server draws
      --  one (ADR 0022, section 4).

      null;
   end Set_Cursor;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Server_Context);
   end Start_Server;

   -----------------------
   -- Reader_Cap --
   -----------------------

   overriding function Reader_Cap
     (Item : in out Event_Stream)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Streams.Reader.Server.Cap_Of (Server_Context, Item));

   -----------------
   -- Surface_Cap --
   -----------------

   overriding function Surface_Cap
     (Item : in out Screen_Surface)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Screens.Screen.Server.Cap_Of
         (Server_Context, Item,
          Rose.Interfaces.Screens.Screen.Surface_Interface));

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      use type Rose.Capabilities.Capability;
      use type Ada.Streams.Stream_Element_Offset;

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

      Copy   : Rose.Surface_Events.Event_Queue := Queue;
      Events : Ada.Streams.Stream_Element_Array
        (1 .. Rose.Surface_Events.Max_Events
              * Rose.Surface_Events.Event_Bytes);
      Last   : Ada.Streams.Stream_Element_Offset;

   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Screens.Screen.Server.Identifier_Of
           (Server_Context, The_Surface'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Processes.Restorable.Server.Identifier_Of
           (Server_Context, The_Surface'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Streams.Reader.Server.Identifier_Of
           (Server_Context, The_Events'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Event_Listener.Server.Identifier_Of
           (Server_Context, The_Events'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Pointer_Listener.Server.Identifier_Of
           (Server_Context, The_Events'Access));

      Screen.Framebuffer.Write_State (Stream);

      Interfaces.Integer_32'Write (Stream, Pointer_X);
      Interfaces.Integer_32'Write (Stream, Pointer_Y);
      Rose.Words.Word'Write (Stream, Pointer_Buttons);
      Boolean'Write (Stream, Replaced);

      --  The queue is taken from a copy, so that the state changes
      --  nothing.

      Rose.Surface_Events.Take (Copy, Events, Last);
      Ada.Streams.Stream_Element_Offset'Write (Stream, Last);
      Ada.Streams.Stream_Element_Array'Write (Stream, Events (1 .. Last));

      Add (Buffer_Name, Buffer_Region);
      Add (Buffer_Access_Name, Buffer_Access);
      Add (Old_Name, Old_Region);
      Add (Old_Access_Name, Old_Access);
      Add (Signal_Name, Holder_Signal);
   end Write_State;

end Screen_Server;
