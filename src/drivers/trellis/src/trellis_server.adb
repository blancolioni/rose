with Ada.Containers.Ordered_Maps;
with Ada.Exceptions;
with Ada.Text_IO;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;

with System.Storage_Elements;

with Interfaces;

with Rose.Configuration;
with Rose.Drawing;
with Rose.Images.QOI;
with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.Words;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Screens.Toolbar_Display;
with Rose.Interfaces.Screens.Toolbar_Display.Server;
with Rose.Interfaces.Screens.Display_Lock.Server;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Surface.Server;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;
with Rose.Interfaces.Storage.Region.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Storage.Region_Access.Client;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Server;

with Trellis_Background;
with Trellis_Cursors;
with Trellis_Cursors.Rose;
with Trellis_Layout;
with Trellis_Scripts;
with Trellis_Sign_In;
with Trellis_Toolbar;
with Trellis_Workspaces;

package body Trellis_Server is

   use Rose.Words;
   use type System.Address;
   use type Rose.Capabilities.Capability;
   use type Interfaces.Integer_32;
   use type Interfaces.Integer_64;

   package Display_Server renames
     Rose.Interfaces.Screens.Toolbar_Display.Server;
   package Lock_Server renames Rose.Interfaces.Screens.Display_Lock.Server;
   package Restorable_Server renames
     Rose.Interfaces.Processes.Restorable.Server;
   package Surface_Server renames Rose.Interfaces.Screens.Surface.Server;
   package Reader_Server renames
     Rose.Interfaces.Streams.Releasable_Reader.Server;

   --  The design (#583): calls go down, from a client to trellis to the
   --  root, and signals come up. Trellis never calls a client: it invokes
   --  a client's signal cap, which never waits, so it can't deadlock with
   --  a client that is calling it. Windows tile and never overlap, so the
   --  root's buffer is the composed screen, and a client's damage is
   --  copied straight into it.

   Max_Windows : constant := Trellis_Layout.Max_Windows;

   subtype Window_Index is Positive range 1 .. Max_Windows;

   subtype Object_Index is Natural range 0 .. Max_Windows;
   --  The window of a surface or of its events, or 0 for the spares,
   --  which belong to no window.

   type Window_Surface is limited new Surface_Server.Surface_Interface
     with record
        Index : Object_Index := 0;
     end record;
   --  A client's surface, served by trellis.

   overriding procedure Get_Size
     (Item   : in out Window_Surface;
      Width  : out Rose.Words.Word;
      Height : out Rose.Words.Word);

   overriding function Get_Buffer
     (Item : in out Window_Surface)
      return Rose.Interfaces.Storage.Region_Access.Region_Access_Object'Class;

   overriding procedure Damage
     (Item   : in out Window_Surface;
      X      : Rose.Words.Word;
      Y      : Rose.Words.Word;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word);

   overriding procedure Notify
     (Item   : in out Window_Surface;
      Signal : Rose.Capabilities.Capability);

   overriding function Events
     (Item : in out Window_Surface)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class;

   overriding procedure Get_Pointer
     (Item    : in out Window_Surface;
      Over    : out Boolean;
      X       : out Interfaces.Integer_32;
      Y       : out Interfaces.Integer_32;
      Buttons : out Rose.Words.Word);

   overriding procedure Set_Cursor
     (Item  : in out Window_Surface;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape);

   overriding procedure Release (Item : in out Window_Surface);

   overriding function Surface_Cap
     (Item : in out Window_Surface)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Window_Surface)
      return Rose.Capabilities.Capability;

   type Window_Events is limited new
     Reader_Server.Releasable_Reader_Interface
     with record
        Index : Object_Index := 0;
     end record;
   --  A client's surface's events. They are a Releasable_Reader only so
   --  that trellis can detach them when the surface is released, which
   --  makes the caps to them fail, so that a client's events can't be
   --  read through the caps of an earlier client of the same window. A
   --  client is given only the Reader, and can't release it.

   overriding procedure Release (Item : in out Window_Events);

   overriding function Releasable_Reader_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability;

   overriding procedure Read
     (Item   : in out Window_Events;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding function Reader_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability;

   type Display_Object is limited new
     Display_Server.Toolbar_Display_Interface
     with null record;
   --  The display, with its toolbar (ADR 0058, #1462). The console holds
   --  it as a Toolbar_Display, and its Display cap is the same object's.

   overriding function Create_Surface
     (Item   : in out Display_Object;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Create_Toolbar_Surface
     (Item   : in out Display_Object;
      Width  : Rose.Words.Word;
      At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Display_Cap
     (Item : in out Display_Object)
      return Rose.Capabilities.Capability;

   overriding function Toolbar_Display_Cap
     (Item : in out Display_Object)
      return Rose.Capabilities.Capability;

   overriding function Surface_Count
     (Item : in out Display_Object)
      return Rose.Words.Word;

   overriding procedure Notify_Requests
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability);

   overriding procedure Notify_Sign_Out
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability);

   overriding procedure Notify_Text_Mode
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability);

   overriding procedure Set_Overrides
     (Item      : in out Display_Object;
      Overrides : in out Rose.Interfaces.Common.Tree.Tree_Object'Class);

   type Lock_Object is limited new Lock_Server.Display_Lock_Interface
     with null record;
   --  The display's lock (ADR 0018, section 5, #507), which only the
   --  console holds.

   overriding function Create_Lock_Surface
     (Item   : in out Lock_Object;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Display_Lock_Cap
     (Item : in out Lock_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Lock (Item : in out Lock_Object);

   overriding procedure Unlock (Item : in out Lock_Object);

   type Restore_Listener is limited new
     Restorable_Server.Restorable_Interface
     with null record;
   --  Told by the kernel that trellis has been restored, before any other
   --  message, so that the display locks before any key is given out.

   overriding function Restorable_Cap
     (Item : in out Restore_Listener)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restore_Listener);

   type Buffer is
      record
         Region        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
         Region_Access : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
         Address       : System.Address := System.Null_Address;
      end record;
   --  A window's buffer: the Region, which only trellis holds, so that a
   --  client can't release the buffer while trellis copies from it
   --  (#403); the Region_Access that the client is given; and where
   --  trellis maps it.

   type Window is
      record
         Area          : Trellis_Layout.Rectangle;
         --  Where the window is on the root, which is its size.
         Current       : Buffer;
         Old           : Buffer;
         Resized       : Boolean := False;
         --  After a resize, Current is the new buffer, and Old the one
         --  the client still has, until it asks for the new one with
         --  Get_Buffer, which frees Old. Until then, Resized is True, and
         --  the client's damage is ignored: it would be from the old
         --  buffer, at the old size, and the window shows the background.
         Queue         : Rose.Surface_Events.Event_Queue;
         Signal        : Rose.Capabilities.Capability :=
                           Rose.Capabilities.Null_Capability;
         --  The client's signal cap, from Notify, or null.
         Cursor        : Rose.Interfaces.Screens.Surface.Cursor_Shape :=
                           Rose.Interfaces.Screens.Surface.Arrow;
         Chosen        : Boolean := False;
         --  The shape that its client chose with Set_Cursor, if Chosen.
         --  Until it chooses one, the rose is drawn over it (#589).
         Has_Focus     : Boolean := False;
         --  What its client was last told with a Focus event: whether
         --  its surface has the keyboard (#584).
         Visible       : Boolean := False;
         --  Whether the shown workspace's layout places it (#1474). One
         --  that it doesn't place keeps its area and its buffer, but
         --  isn't drawn, has no pointer events, and its damage is
         --  ignored, until it is placed again.
      end record;

   Context     : aliased Rose.Server.Server_Context;
   The_Display : aliased Display_Object;
   The_Lock    : aliased Lock_Object;
   Listener    : aliased Restore_Listener;

   package Window_Maps is
     new Ada.Containers.Ordered_Maps (Window_Index, Window);

   Windows     : Window_Maps.Map;
   --  The windows that are used, by index: one is added when its surface
   --  is created, or handed over, and goes when its surface is released.
   --  They are on the heap, so that trellis has room for Max_Windows
   --  without holding them all (#1479): each has its queue of events.

   function Used (Index : Object_Index) return Boolean
   is (Index /= 0 and then Windows.Contains (Index));
   --  True if window Index has a surface.

   Surfaces    : array (Window_Index) of aliased Window_Surface;
   Readers     : array (Window_Index) of aliased Window_Events;

   Spare_Surface : aliased Window_Surface;
   Spare_Reader  : aliased Window_Events;
   --  A surface and its events that are attached when trellis starts, and
   --  never given out. A server package registers its endpoints when its
   --  first object is attached, so without them, a version that had had a
   --  window would have endpoints that a new version with none lacks, and
   --  the kernel would refuse to swap them (ADR 0032, #866). A call to
   --  either fails.

   Buffers : Rose.Capabilities.Capability :=
               Rose.Capabilities.Null_Capability;
   --  A bank below trellis's own, which the windows' buffers are reserved
   --  from. When a new version takes over, the old version's own bank is
   --  destroyed, but the banks below it move to the new version (ADR 0032,
   --  section 5), so the buffers, and the clients' caps to them, outlive
   --  the handover.

   Bank        : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Bank_Opened : Boolean := False;
   --  The client of Buffers, opened when the first buffer is reserved,
   --  and kept: a client fetches the caps for its calls when it is first
   --  used, and a new one each time would hold more (#1408).

   Service_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The cap set server's Constructor, for Rose.Replacement.

   Taken_Over  : Boolean := False;
   Display_Id  : Rose.Objects.Capability_Identifier := 0;
   Lock_Id     : Rose.Objects.Capability_Identifier := 0;
   Surface_Ids : array (Window_Index) of Rose.Objects.Capability_Identifier :=
                   (others => 0);
   Reader_Ids  : array (Window_Index) of Rose.Objects.Capability_Identifier :=
                   (others => 0);
   --  The identifiers of the objects in the version that this one took
   --  over from, if it did.

   Format : constant Rose.Words.Word_32 := 9;
   --  The version of trellis's part of the state (ADR 0032):
   --
   --    the Display's identifier
   --    the number of used windows, and for each, its index (from format
   --    7; before it, for each of Old_Max_Windows windows, whether it is
   --    used, and for each that is):
   --      the identifiers of its surface and of its events
   --      its area, its Resized flag, its cursor, whether its client
   --      chose the cursor (from format 2), whether it was told that it
   --      has the focus (from format 3), whether the layout places it
   --      (from format 6), and its queue of events
   --    whether trellis draws the cursor, the pointer's place, the
   --    buttons that are down, and the window with the grab (from
   --    format 2)
   --    the focused window, and whether the root has the focus (from
   --    format 3)
   --    the layout's tree, the split that a chord chose for the next
   --    window, and whether one did (formats 4 and 5 only)
   --    the workspaces, and the one that was shown before the display
   --    locked (from format 6; from format 7, the workspaces as
   --    Trellis_Workspaces.Write_Display writes them, so that the format
   --    doesn't change with Max_Windows, #1479; from format 9, the
   --    workspaces alone, since the lock surface is on none)
   --    the Display_Lock's identifier, the lock surface's window, and
   --    whether the display is locked (from format 5), and the size that
   --    Create_Lock_Surface asked for (from format 9; before it, the lock
   --    surface was a tile on a workspace, and a version that takes over
   --    from one takes it off, and gives it the root's size, ADR 0067)
   --    the toolbar, as Trellis_Toolbar.Write_Toolbar writes it, and the
   --    toolbar surface that has the keys, or 0 (from format 8; a version
   --    that takes over from an older one starts with an empty toolbar)
   --
   --  Before format 6, the windows were the tiles of a tree (#585), or
   --  before format 4, at most two side by side: a version that takes over
   --  from one puts them all on the first workspace, in the order of their
   --  indices, keeps the focus, and lays them out again.
   --  A version takes over from format 1 as well, with the pointer in the
   --  middle of the root and no grab, and from formats 1 and 2 with the
   --  first window focused, as those versions gave it the keys. The
   --  cursor isn't on the root in the state: the old version takes it off
   --  before writing the state, and the new one draws it on the next
   --  damage or pointer event.
   --
   --  and the caps that it names:
   --
   --    Buffers              the bank of the windows' buffers
   --    Root_Events          the root's events
   --    Window.I.Region      window I's buffer, Current: Region
   --    Window.I.Access      and Region_Access
   --    Window.I.Old_Region  its Old buffer, if it has one
   --    Window.I.Old_Access
   --    Window.I.Signal      its client's signal cap, if it gave one
   --    Requests             the signal cap of Notify_Requests, if any
   --    Sign_Out             the signal cap of Notify_Sign_Out, if any
   --    Text_Mode            the signal cap of Notify_Text_Mode, if any
   --
   --  Root and Cap_Set_Service are the command's arguments, which
   --  Rose.Replacement hands over (#901). The root's signal cap names
   --  trellis's object id, which the new version takes, so the root goes
   --  on signalling it without being told.

   Root          : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   Root_Events   : Rose.Interfaces.Streams.Reader.Client.Reader_Client;
   Root_Events_Cap : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
   Root_Address  : System.Address := System.Null_Address;
   Root_Buffer   : Rose.Interfaces.Storage.Region_Access.Client
     .Region_Access_Client;
   Root_Mapped   : Boolean := False;
   --  The root's buffer, mapped at Root_Address, if Root_Mapped. It is
   --  closed when the root gives a new one.
   Root_Width    : Natural := 0;
   Root_Height   : Natural := 0;

   Config : Rose.Configuration.Settings;
   --  How the display looks (ADR 0051, section 2): the Settings tree that
   --  trellis was given, or no layer, if it was given none.

   Installed : Rose.Configuration.Settings;
   --  The Settings tree alone, for the leaves reserved to the installer
   --  (ADR 0068, section 1): scripts/budget and scripts/heap bound what a
   --  script costs in trellis, which every user shares. A user's
   --  overrides (#1326) go in front of Config only, never here.

   Settings_Cap  : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The Settings tree that trellis was given: Config's last layer.

   Overrides_Cap : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  The signed-in user's own settings, which the console gives with
   --  Set_Overrides (ADR 0068, section 3): Config's first layer, in front
   --  of Settings_Cap, or null if there are none.

   Overrides_Scripts : Boolean := False;
   --  Whether the overrides have a leaf under scripts, or a layouts leaf,
   --  or may have, after a reload: if the overrides had or have one,
   --  Set_Overrides loads the scripts again (ADR 0068, section 3).

   type Pixel_Array is array (Natural range <>) of Rose.Drawing.Pixel;
   type Pixel_Array_Access is access Pixel_Array;

   procedure Free is
     new Ada.Unchecked_Deallocation (Pixel_Array, Pixel_Array_Access);

   Background : Pixel_Array_Access;
   --  The background, composed from the settings, Root_Width by
   --  Root_Height, row by row, which Draw_Background copies from; or null,
   --  if the settings have neither a colour nor an image, and the
   --  background is the weave. It is on the heap, and composed again when
   --  the root has a new size, and by a version that takes over.

   Spaces : Trellis_Workspaces.Display;
   --  Where the windows are (#1474): nine workspaces, one of them shown,
   --  each with its windows in order, the master first, one of them
   --  focused, and a layout.

   Relay_Out : Boolean := False;
   --  This version took over from one whose windows were the tiles of a
   --  tree (before format 6), or whose lock surface was a tile (before
   --  format 9), and lays them out again when it starts.

   Request_Signal : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The signal cap that Notify_Requests gave, which Ctrl+Alt+Return
   --  invokes (#586), or null.

   Sign_Out_Signal  : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   Text_Mode_Signal : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   --  The signal caps that Notify_Sign_Out and Notify_Text_Mode gave,
   --  which Shift+Ctrl+Alt+Q and Ctrl+Alt+D invoke (#1715), or null.

   Script_Text : String (1 .. 32 * 1024);
   --  The text of the script that Load_Scripts is reading.

   Bar : Trellis_Toolbar.Toolbar;
   --  The toolbar's surfaces (ADR 0058, #1462), which are on no
   --  workspace. The strip is there only while it holds one.

   Toolbar_Edge    : Trellis_Toolbar.Edge := Trellis_Toolbar.Default_Edge;
   Toolbar_Setting : Integer := Trellis_Toolbar.Default_Height;
   --  The settings toolbar/edge and toolbar/height, read at start and at
   --  each reload. The height is checked against the root's whenever the
   --  windows are laid out (Strip_Height).

   Toolbar_Keys : Object_Index := 0;
   --  The toolbar surface that has the keys, or 0 if the shown workspace's
   --  focused window has them (ADR 0058, section 3). Only a button going
   --  down over a toolbar surface gives it them. A focus action, a view,
   --  a new tile or the surface's release gives them back.

   function Focused return Object_Index
   is (if Toolbar_Keys /= 0 then Toolbar_Keys
       else Trellis_Workspaces.Focused (Spaces));
   --  The window that has the keyboard, or 0 if there is none (#584): a
   --  toolbar surface that was clicked, or else the shown workspace's
   --  focused window. A new tile takes the focus, as does one that a
   --  button goes down over. When the focused window goes, the next on
   --  its workspace takes it, or else the one before.

   function Strip_Height return Natural
   is (Trellis_Toolbar.Height_Of (Toolbar_Setting, Root_Height));
   --  The toolbar strip's height on the root as it is now.

   function Tiles_Area return Trellis_Layout.Rectangle
   is (Trellis_Toolbar.Tile_Area
         (Bar, Root_Width, Root_Height, Strip_Height, Toolbar_Edge));
   --  Where the shown workspace's layout places its windows: the root,
   --  without the strip and its gutter while the toolbar holds a surface.

   Lock_Window : Object_Index := 0;
   --  The window of the lock surface, which Create_Lock_Surface gave, or
   --  0 if there is none (#507). It is on no workspace and not in the
   --  toolbar: it is shown only while the display is locked, centred on
   --  the root, alone over the background (ADR 0067, section 2, #1700).

   Lock_Width  : Rose.Words.Word := 0;
   Lock_Height : Rose.Words.Word := 0;
   --  The size that Create_Lock_Surface asked for, which the lock surface
   --  has, cut to the root (Trellis_Sign_In.Place).

   Locked : Boolean := False;
   --  True from a restore, or from Display_Lock's Lock, if there is a lock
   --  surface, until the console unlocks the display. While it is, the
   --  lock surface is the only window shown, and it has the keys and the
   --  pointer, whatever has the focus. Trellis's key bindings do nothing.

   function Shown (Index : Window_Index) return Boolean
   is (Used (Index)
       and then Windows (Index).Visible
       and then (not Locked or else Index = Lock_Window));
   --  True if window Index is drawn, and can have the pointer: the layout
   --  places it, and the display isn't locked, or it is the lock surface.

   function Key_Window return Object_Index
   is (if Locked then Lock_Window else Focused);
   --  The window that has the keys: the lock surface's while the display
   --  is locked, and otherwise the focused one.

   Root_Focused : Boolean := True;
   --  Whether the root has the keyboard, as its last Focus event said.
   --  The screen sends none, so a trellis on it always has. A window has
   --  the focus only if it is Focused and the root has the focus, so the
   --  windows of a nested trellis lose it with their root.

   Draws_Cursor : Boolean := False;
   --  True if the root is the screen itself, a Screens.Screen, which no
   --  one else draws a cursor over (#589). A trellis that is nested in a
   --  surface of another draws none: the outer one does.

   Draws_Cursor_Known : Boolean := False;
   --  True if the state that this version took over said whether trellis
   --  draws the cursor.

   Pointer_X       : Interfaces.Integer_32 := 0;
   Pointer_Y       : Interfaces.Integer_32 := 0;
   Pointer_Buttons : Rose.Words.Word_32 := 0;
   --  The pointer, as the root's last Pointer event gave it: its place in
   --  the root's pixels, and the buttons that are down. When trellis is
   --  nested, the place can be off the root, during the outer trellis's
   --  grab.

   Grab : Object_Index := 0;
   --  The window that a button went down over, while any button is still
   --  down, or 0. It has the pointer's events wherever the pointer goes.

   subtype Under_Index is Natural range
     0 .. Trellis_Cursors.Max_Size * Trellis_Cursors.Max_Size - 1;

   Cursor_Shown : Boolean := False;
   Cursor_Area  : Trellis_Layout.Rectangle;
   Under        : array (Under_Index) of Rose.Drawing.Pixel :=
                    (others => 0);
   --  While the cursor is shown, Cursor_Area is where it is, cut to the
   --  root, and Under is what the root had there, row by row, which
   --  Hide_Cursor puts back.

   Root_Signal_Bit : constant := 8;
   --  Trellis's own signal bit, which the root invokes when it queues an
   --  event.

   Black : constant Rose.Drawing.Pixel := 0;
   White : constant Rose.Drawing.Pixel := 16#00FF_FFFF#;

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;

   function Root_Bitmap return Rose.Drawing.Bitmap
   is (Rose.Drawing.To_Bitmap (Root_Address, Root_Width, Root_Height));

   function Cap_Prefix (Index : Window_Index) return String;
   --  The start of the names of window Index's caps in the state.

   procedure Compose_Background;
   --  Compose the background from the settings, at the root's size, or
   --  free it, if the settings have neither a colour nor an image. A leaf
   --  that is missing, can't be read or doesn't parse takes its default,
   --  and the reason goes to serial: a bad setting never stops trellis.

   procedure Damage_Root (Area : Trellis_Layout.Rectangle);
   --  Tell the root that Area of its buffer has changed.

   procedure Draw_Background (Area : Trellis_Layout.Rectangle);
   --  Draw the background over Area of the root: the composed one, or the
   --  weave.

   procedure Event_Queued (Index : Window_Index);
   --  Give a waiting Read of window Index's events the event, and signal
   --  its client.

   procedure Hide_Cursor;
   --  Put back what the root had under the cursor, if it is shown. The
   --  caller tells the root of the change.

   procedure Move_Cursor;
   --  Draw the cursor again, at the pointer, in the shape for where the
   --  pointer is, and tell the root of the place it left and the place
   --  it is.

   procedure On_Pointer
     (X, Y    : Interfaces.Integer_32;
      Buttons : Rose.Words.Word_32);
   --  The root's pointer is at X, Y, with Buttons down: give the event to
   --  the window with the grab, or else to the window under the pointer,
   --  in that window's pixels. A button going down over a window grabs
   --  the pointer for it, until every button is up.

   function Overlaps (A, B : Trellis_Layout.Rectangle) return Boolean;

   function Pointer_Window return Object_Index;
   --  The window whose cursor is drawn: the window with the grab, or else
   --  the one under the pointer, or 0 if there is none.

   procedure Take_Chord
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32;
      Taken : out Boolean);
   --  If Code with State, a key from the root, is a chord, do what the
   --  scripts' on-key asks for, or what the built-in bindings do if there
   --  is none (Trellis_Scripts.On_Key, ADR 0059, section 4). Taken is
   --  True unless the key goes on to the focused window.

   procedure Load_Scripts;
   --  Read the scripts and their settings (ADR 0059, section 7), and
   --  load the scripts into a new machine, which replaces the one in use
   --  if they load (Trellis_Scripts). They are read through Config, so a
   --  user's own script, or layouts list, takes the place of the
   --  installed one, leaf by leaf (ADR 0068, section 3). If they don't
   --  load with the user's, the installed scripts are loaded alone
   --  (section 6). A workspace whose layout is gone then takes the first
   --  of the layouts there are. The budget and the heap are always the
   --  installed settings' (section 1).

   procedure Reload_Settings;
   --  (reload): read the settings again, the background's among them,
   --  load the scripts, and lay out the shown workspace.

   procedure Apply_Overrides;
   --  Make Config the overrides, if there are any, in front of the
   --  installed settings; report a reserved leaf that the overrides have;
   --  compose the background and read the toolbar's settings; load the
   --  scripts again, if the overrides it had or has have a script or a
   --  layouts leaf; and lay out again, as a reload does.

   procedure Update_Focus;
   --  Send a Focus event to each window whose focus has changed since it
   --  was last told: it has the focus if it is the Key_Window and the root
   --  has the focus.

   procedure Show_Cursor;
   --  If trellis draws the cursor and it isn't shown, keep what the root
   --  has where it goes, and draw it there. The caller tells the root of
   --  the change.

   function To_Integer is
     new Ada.Unchecked_Conversion (Rose.Words.Word_32, Interfaces.Integer_32);

   function To_Word is
     new Ada.Unchecked_Conversion (Interfaces.Integer_32, Rose.Words.Word_32);

   function Window_At (X, Y : Interfaces.Integer_32) return Object_Index;
   --  The window at X, Y on the root, or 0 if there is none.


   procedure On_Root_Events;
   --  The root has signalled: read its events until there are none.

   procedure Free (Item : in out Buffer);
   --  Unmap and release Item, if it is a buffer, and delete its caps.

   procedure Forget_Signal (Signal : in out Rose.Capabilities.Capability);
   --  Delete Signal, a client's signal cap that trellis no longer uses,
   --  if it isn't null, and make it null.

   function Map_Region
     (Access_Cap : Rose.Capabilities.Capability)
      return System.Address;
   --  Map the region that Access_Cap gives access to, and keep only
   --  Access_Cap: the caps that the mapping fetched for the region's
   --  calls are deleted.

   function New_Buffer (Area : Trellis_Layout.Rectangle) return Buffer;
   --  Reserve a buffer the size of Area from trellis's own bank, and map
   --  it.

   function New_Window
     (In_Toolbar : Boolean := False;
      Width      : Positive := 1;
      At_End     : Trellis_Toolbar.Toolbar_End := Trellis_Toolbar.Left;
      Sign_In    : Boolean := False)
      return Window_Index;
   --  Lay out a new window, and attach its surface and its events. A tile
   --  goes on the shown workspace, and takes the focus; one In_Toolbar
   --  goes at At_End of the toolbar, Width pixels wide, and doesn't
   --  (ADR 0058). The lock surface, Sign_In, goes on neither, and is
   --  Lock_Window from then on (ADR 0067). Raises if there is no room for
   --  it.

   procedure Lock_Display;
   --  Lock the display, if it has a lock surface: show only the lock
   --  surface, and give it every key and the pointer. A grab ends.

   procedure Read_Toolbar_Settings;
   --  Read toolbar/edge and toolbar/height from the settings (ADR 0058,
   --  section 5). A leaf that is missing takes its default; one that can't
   --  be read, doesn't parse or is out of range does too, and the reason
   --  goes to serial.

   procedure Lay_Out;
   --  Give each window its tile of the root, and each toolbar surface its
   --  place in the strip. A window that moves or changes size gets a new
   --  buffer, and a Size event. Then draw the root again: the background,
   --  and the windows whose clients have their buffers.

   procedure Map_Buffer (Item : in out Buffer);
   --  Map Item, if it is a buffer.

   procedure Map_Root;
   --  Read the root's size, and map its buffer.

   function Window_Count return Natural;

   function Window_Of (Index : Object_Index) return Window_Index;
   --  Index, which a call names through a surface or its events. A spare
   --  belongs to no window, and a call to one fails.


   ---------------------
   -- Apply_Overrides --
   ---------------------

   procedure Apply_Overrides is

      Had_Scripts : constant Boolean := Overrides_Scripts;

      procedure Check_Reserved
        (Own  : in out Rose.Configuration.Settings;
         Path : String);
      --  Report Path if the overrides, Own, have it.

      procedure Found (Name : String);
      --  Note that the overrides have an entry under scripts.

      --------------------
      -- Check_Reserved --
      --------------------

      procedure Check_Reserved
        (Own  : in out Rose.Configuration.Settings;
         Path : String)
      is
      begin
         if Rose.Configuration.Has (Own, Path) then
            Ada.Text_IO.Put_Line
              ("trellis: " & Path
               & " takes the installed value: it is reserved");
         end if;
      exception
         when others =>
            null;
      end Check_Reserved;

      -----------
      -- Found --
      -----------

      procedure Found (Name : String) is
         pragma Unreferenced (Name);
      begin
         Overrides_Scripts := True;
      end Found;

   begin
      Rose.Configuration.Close (Config);
      Rose.Configuration.Add_Layer (Config, Overrides_Cap);
      Rose.Configuration.Add_Layer (Config, Settings_Cap);

      --  The leaves reserved to the installer are never read from a
      --  user's overrides (ADR 0068, section 1): one that is there is
      --  reported, as a bad leaf is, and the installed value is used.

      Overrides_Scripts := False;
      if Overrides_Cap /= Rose.Capabilities.Null_Capability then
         declare
            Own : Rose.Configuration.Settings :=
                    Rose.Configuration.Open (Overrides_Cap);
         begin
            Check_Reserved (Own, "scripts/budget");
            Check_Reserved (Own, "scripts/heap");
            Check_Reserved (Own, "sign-in/height");
            Check_Reserved (Own, "sign-in/width");

            --  A user without scripts or layouts of their own costs no
            --  load of the scripts (ADR 0068, section 3). If the overrides
            --  can't be read, the scripts are loaded, which reports why.

            begin
               Overrides_Scripts := Rose.Configuration.Has (Own, "layouts");
               Rose.Configuration.Iterate_Children
                 (Own, "scripts", Found'Access);
            exception
               when others =>
                  Overrides_Scripts := True;
            end;
            Rose.Configuration.Close (Own);
         end;
      end if;

      Compose_Background;
      Read_Toolbar_Settings;
      if Had_Scripts or else Overrides_Scripts then
         Load_Scripts;
      end if;
      Lay_Out;
      Update_Focus;
   end Apply_Overrides;

   ----------------
   -- Cap_Prefix --
   ----------------

   function Cap_Prefix (Index : Window_Index) return String is
      Image : constant String := Window_Index'Image (Index);
   begin
      return "Window." & Image (Image'First + 1 .. Image'Last) & ".";
   end Cap_Prefix;

   ------------------------
   -- Compose_Background --
   ------------------------

   procedure Compose_Background is

      Colour_Path    : constant String := "background/colour";
      Image_Path     : constant String := "background/image";
      Placement_Path : constant String := "background/placement";

      Has_Colour : Boolean := False;
      Has_Image  : Boolean := False;
      Colour     : Rose.Drawing.Pixel := Black;
      Place      : Trellis_Background.Placement :=
                     Trellis_Background.Centre;

      procedure Draw_Base;
      --  Fill the background with the colour, or the weave.

      procedure Draw_Image;
      --  Decode the image over the base, at its place.

      procedure Trace
        (Path    : String;
         Message : String);
      --  Write to standard output why the leaf at Path takes its default
      --  (ADR 0051, section 2). Trellis has no standard output yet.

      ---------------
      -- Draw_Base --
      ---------------

      procedure Draw_Base is
      begin
         for Y in 0 .. Root_Height - 1 loop
            for X in 0 .. Root_Width - 1 loop
               Background (Y * Root_Width + X) :=
                 (if Has_Colour then Colour
                  elsif Trellis_Layout.Is_Weave (X, Y) then Black
                  else White);
            end loop;
         end loop;
      end Draw_Base;

      ----------------
      -- Draw_Image --
      ----------------

      procedure Draw_Image is
         Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
           .Releasable_Reader_Client;
         Fit    : Trellis_Background.Image_Fit;

         procedure Read
           (Buffer : out Ada.Streams.Stream_Element_Array;
            Last   : out Ada.Streams.Stream_Element_Offset);

         procedure Start (Header : Rose.Images.QOI.Image_Header);

         procedure Put_Row
           (Y   : Natural;
            Row : Rose.Images.QOI.Pixel_Row);

         procedure Decode is
           new Rose.Images.QOI.Decode (Read, Start, Put_Row);

         -------------
         -- Put_Row --
         -------------

         procedure Put_Row
           (Y   : Natural;
            Row : Rose.Images.QOI.Pixel_Row)
         is
            procedure Draw_Row (Root_Row : Natural);

            procedure Draw_Rows is
              new Trellis_Background.Iterate_Rows (Draw_Row);

            --------------
            -- Draw_Row --
            --------------

            procedure Draw_Row (Root_Row : Natural) is
               Base : constant Natural := Root_Row * Root_Width;
            begin
               for X in 0 .. Root_Width - 1 loop
                  declare
                     Column : constant Integer :=
                                Trellis_Background.Source_Column (Fit, X);
                  begin
                     if Column /= Trellis_Background.No_Column then
                        Background (Base + X) :=
                          Rose.Drawing.Pixel
                            (Trellis_Background.Blend
                               (Trellis_Background.Pixel (Row (Column)),
                                Trellis_Background.Pixel
                                  (Background (Base + X))));
                     end if;
                  end;
               end loop;
            end Draw_Row;

         begin
            Draw_Rows (Fit, Y);
         end Put_Row;

         ----------
         -- Read --
         ----------

         procedure Read
           (Buffer : out Ada.Streams.Stream_Element_Array;
            Last   : out Ada.Streams.Stream_Element_Offset)
         is
         begin
            Reader.Read (Buffer, Last);
         end Read;

         -----------
         -- Start --
         -----------

         procedure Start (Header : Rose.Images.QOI.Image_Header) is
         begin
            Fit := Trellis_Background.Fit
              (Root_Width, Root_Height, Header.Width, Header.Height, Place);
         end Start;

      begin
         Rose.Configuration.Open_Reader (Config, Image_Path, Reader);
         begin
            Decode;
         exception
            when others =>
               Rose.Interfaces.Streams.Releasable_Reader.Client.Close
                 (Reader);
               raise;
         end;
         Rose.Interfaces.Streams.Releasable_Reader.Client.Close (Reader);
      end Draw_Image;

      -----------
      -- Trace --
      -----------

      procedure Trace
        (Path    : String;
         Message : String)
      is
      begin
         Ada.Text_IO.Put_Line
           ("trellis: " & Path & " takes its default: " & Message);
      end Trace;

   begin
      Free (Background);

      if Rose.Configuration.Layer_Count (Config) = 0
        or else Root_Width = 0
        or else Root_Height = 0
      then
         return;
      end if;

      begin
         Has_Colour := Rose.Configuration.Has (Config, Colour_Path);
         if Has_Colour then
            Colour := Rose.Drawing.Pixel
              (Rose.Configuration.Get_Colour (Config, Colour_Path, 0));
         end if;
      exception
         when E : others =>
            Trace (Colour_Path, Ada.Exceptions.Exception_Message (E));
            Has_Colour := False;
      end;

      begin
         Has_Image := Rose.Configuration.Has (Config, Image_Path);
      exception
         when E : others =>
            Trace (Image_Path, Ada.Exceptions.Exception_Message (E));
      end;

      if not Has_Colour and then not Has_Image then
         return;
      end if;

      begin
         Place := Trellis_Background.Placement'Val
           (Rose.Configuration.Get_Choice
              (Config, Placement_Path, "centre tile fill", 1) - 1);
      exception
         when E : others =>
            Trace (Placement_Path, Ada.Exceptions.Exception_Message (E));
      end;

      Background := new Pixel_Array (0 .. Root_Width * Root_Height - 1);
      Draw_Base;

      if Has_Image then
         begin
            Draw_Image;
         exception
            when E : others =>
               Trace (Image_Path, Ada.Exceptions.Exception_Message (E));
               Draw_Base;
         end;
      end if;
   end Compose_Background;

   -------------------------
   -- Create_Lock_Surface --
   -------------------------

   overriding function Create_Lock_Surface
     (Item   : in out Lock_Object;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
      Index : Window_Index;
   begin
      if Lock_Window /= 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "the display has a lock surface";
      end if;

      if Width = 0 or else Height = 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "a lock surface needs a width and a height";
      end if;

      --  The size is kept as it was asked for, and cut to the root
      --  whenever the windows are laid out, so that a larger root gives
      --  the surface its whole size again (ADR 0067, section 2).

      Lock_Width := Width;
      Lock_Height := Height;
      Index := New_Window (Sign_In => True);
      return Rose.Interfaces.Screens.Surface.Client.From_Cap
        (Surfaces (Index).Surface_Cap);
   end Create_Lock_Surface;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Root            : Rose.Capabilities.Capability;
      Is_Screen       : Boolean;
      Settings        : Rose.Capabilities.Capability;
      Cap_Set_Service : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Lock            : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      if not Taken_Over then
         Service_Cap := Cap_Set_Service;
      end if;

      Rose.Interfaces.Screens.Surface.Client.Open
        (Trellis_Server.Root, Root);

      --  The settings are read when the root is mapped, and composed at
      --  its size (ADR 0051). A version that takes over is given the old
      --  version's Settings argument, and composes the background again.

      Rose.Configuration.Add_Layer (Config, Settings);
      Rose.Configuration.Add_Layer (Installed, Settings);
      Settings_Cap := Settings;
      Map_Root;
      Read_Toolbar_Settings;

      --  The pointer starts in the middle of the root, as the screen's
      --  does, until the root's first pointer event.

      if not Draws_Cursor_Known then
         Draws_Cursor := Is_Screen;
         Pointer_X := Interfaces.Integer_32 (Root_Width / 2);
         Pointer_Y := Interfaces.Integer_32 (Root_Height / 2);
      end if;

      --  The scripts, which a version that takes over loads again into a
      --  machine of its own (ADR 0059, section 8).

      Load_Scripts;

      for Index in Window_Index loop
         Surfaces (Index).Index := Index;
         Readers (Index).Index := Index;
      end loop;

      if Taken_Over then

         --  The root's buffer has the screen that the old version drew,
         --  and the windows' buffers are as it left them: map them, and
         --  attach each object with the identifier that its clients' caps
         --  name. The root's signal cap names trellis's object id, which
         --  is this version's once the handover commits, so the root
         --  isn't asked for a new one: if the handover fails, the old
         --  version goes on hearing from the root.

         Display_Server.Attach (Context, The_Display'Access, Display_Id);
         for Position in Windows.Iterate loop
            declare
               Index : constant Window_Index := Window_Maps.Key (Position);
               W     : Window renames Windows (Position);
            begin
               Map_Buffer (W.Current);
               Map_Buffer (W.Old);
               Surface_Server.Attach
                 (Context, Surfaces (Index)'Access, Surface_Ids (Index));
               Reader_Server.Attach
                 (Context, Readers (Index)'Access, Reader_Ids (Index));
            end;
         end loop;

         --  The windows of a version before format 6 are where its tree
         --  put them: they go where the first workspace's layout puts
         --  them.

         if Relay_Out then
            Lay_Out;
         end if;
      else
         declare
            Own  : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                     Rose.Interfaces.Storage.Bank.Client.From_Cap
                       (Rose.System_Calls.Own_Bank.Cap);
            Bank : constant Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                     Own.Create_Sub_Bank (0, 0);
         begin
            Buffers := Bank.Bank_Cap;
         end;

         declare
            Events : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                       Trellis_Server.Root.Events;
         begin
            Root_Events_Cap := Events.Reader_Cap;
            Rose.Interfaces.Streams.Reader.Client.Open
              (Root_Events, Root_Events_Cap);
         end;

         Draw_Background ((0, 0, Root_Width, Root_Height));
         Show_Cursor;
         Damage_Root ((0, 0, Root_Width, Root_Height));

         Display_Server.Publish (Context, The_Display'Access);
      end if;

      Surface_Server.Attach (Context, Spare_Surface'Access);
      Reader_Server.Attach (Context, Spare_Reader'Access);

      --  The lock keeps the identifier that the console's cap names, if
      --  this version took over (#507).

      Lock_Server.Attach (Context, The_Lock'Access, Lock_Id);
      Restorable_Server.Attach (Context, Listener'Access);
      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Service_Cap);

      Served := The_Display.Toolbar_Display_Cap;
      Lock := The_Lock.Display_Lock_Cap;
      Control := Rose.Replacement.Replaceable_Cap;

      Rose.Server.Set_Signal_Handler
        (Context, Root_Signal_Bit, On_Root_Events'Access);
      if not Taken_Over then
         Trellis_Server.Root.Notify
           (Rose.System_Calls.Create_Signal_Cap (Root_Signal_Bit));
      end if;
   end Create_Server;

   --------------------
   -- Create_Surface --
   --------------------

   overriding function Create_Surface
     (Item   : in out Display_Object;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item, Width, Height);
      --  The layout decides the size.
      Index : constant Window_Index := New_Window;
   begin
      return Rose.Interfaces.Screens.Surface.Client.From_Cap
        (Surfaces (Index).Surface_Cap);
   end Create_Surface;

   ----------------------------
   -- Create_Toolbar_Surface --
   ----------------------------

   overriding function Create_Toolbar_Surface
     (Item   : in out Display_Object;
      Width  : Rose.Words.Word;
      At_End : Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class
   is
      pragma Unreferenced (Item);
      use all type Rose.Interfaces.Screens.Toolbar_Display.Toolbar_End;
      Index : Window_Index;
   begin
      --  A surface is never narrowed to fit (ADR 0058, section 2).

      if Width = 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "a toolbar surface needs a width";
      elsif Strip_Height = 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "the root has no room for a toolbar";
      elsif not Trellis_Toolbar.Has_Room (Bar, Width, Root_Width) then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "the toolbar hasn't room for" & Width'Image & " pixels";
      end if;

      Index := New_Window
        (In_Toolbar => True,
         Width      => Positive (Width),
         At_End     => (case At_End is
                           when Left  => Trellis_Toolbar.Left,
                           when Right => Trellis_Toolbar.Right));
      return Rose.Interfaces.Screens.Surface.Client.From_Cap
        (Surfaces (Index).Surface_Cap);
   end Create_Toolbar_Surface;

   ------------
   -- Damage --
   ------------

   overriding procedure Damage
     (Item   : in out Window_Surface;
      X      : Rose.Words.Word;
      Y      : Rose.Words.Word;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
   is
      Part   : Trellis_Layout.Rectangle;
      Origin : Trellis_Layout.Rectangle;
      Source : System.Address;
   begin
      --  A released surface's damage is ignored.

      if not Used (Item.Index) then
         return;
      end if;

      declare
         W : Window renames Windows (Item.Index);
      begin
         Part := Trellis_Layout.Clip
                   (X, Y, Width, Height, W.Area.Width, W.Area.Height);
         Origin := W.Area;
         Source := W.Current.Address;
         if W.Resized
           or else not Shown (Item.Index)
           or else Trellis_Layout.Is_Empty (Part)
         then
            return;
         end if;
      end;

      --  The cursor is taken off where the damage goes, and drawn again
      --  over it.

      declare
         Target    : constant Trellis_Layout.Rectangle :=
                       Trellis_Layout.Offset (Part, Origin.X, Origin.Y);
         Was_Shown : constant Boolean := Cursor_Shown;
         Covered   : constant Boolean :=
                       Cursor_Shown and then Overlaps (Cursor_Area, Target);
      begin
         if Covered then
            Hide_Cursor;
         end if;
         Rose.Drawing.Copy
           (Source => Rose.Drawing.To_Bitmap
                        (Source, Origin.Width, Origin.Height),
            Area   => (Part.X, Part.Y, Part.Width, Part.Height),
            Target => Root_Bitmap,
            X      => Target.X,
            Y      => Target.Y);
         Show_Cursor;
         Damage_Root (Target);
         if Cursor_Shown and then not Was_Shown then
            Damage_Root (Cursor_Area);
         end if;
      end;
   end Damage;

   -----------------
   -- Damage_Root --
   -----------------

   procedure Damage_Root (Area : Trellis_Layout.Rectangle) is
   begin
      if not Trellis_Layout.Is_Empty (Area) then
         Root.Damage
           (Word (Area.X), Word (Area.Y),
            Word (Area.Width), Word (Area.Height));
      end if;
   end Damage_Root;

   -----------------
   -- Display_Cap --
   -----------------

   overriding function Display_Cap
     (Item : in out Display_Object)
      return Rose.Capabilities.Capability
   is (Display_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Screens.Toolbar_Display.Display_Interface));

   ----------------------
   -- Display_Lock_Cap --
   ----------------------

   overriding function Display_Lock_Cap
     (Item : in out Lock_Object)
      return Rose.Capabilities.Capability
   is (Lock_Server.Cap_Of (Context, Item));

   ---------------------
   -- Draw_Background --
   ---------------------

   procedure Draw_Background (Area : Trellis_Layout.Rectangle) is
      Pixels : Pixel_Array (0 .. Root_Width * Root_Height - 1)
        with Import, Address => Root_Address;
   begin
      for Y in Area.Y .. Area.Y + Area.Height - 1 loop
         if Background = null then
            for X in Area.X .. Area.X + Area.Width - 1 loop
               Pixels (Y * Root_Width + X) :=
                 (if Trellis_Layout.Is_Weave (X, Y) then Black else White);
            end loop;
         else
            declare
               First : constant Natural := Y * Root_Width + Area.X;
               Last  : constant Natural := First + Area.Width - 1;
            begin
               Pixels (First .. Last) := Background (First .. Last);
            end;
         end if;
      end loop;
   end Draw_Background;

   ------------------
   -- Event_Queued --
   ------------------

   procedure Event_Queued (Index : Window_Index) is
      Signal : constant Rose.Capabilities.Capability :=
                 Windows (Index).Signal;
   begin
      Rose.Server.Unblock_Endpoint
        (Context, Rose.Interfaces.Streams.Reader.Read_Endpoint);

      if Signal /= Rose.Capabilities.Null_Capability then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, Signal);
            Rose.System_Calls.Invoke_Capability (Params);
         end;
      end if;
   end Event_Queued;

   ------------
   -- Events --
   ------------

   overriding function Events
     (Item : in out Window_Surface)
      return Rose.Interfaces.Streams.Reader.Reader_Object'Class
   is (Rose.Interfaces.Streams.Reader.Client.From_Cap
         (Readers (Window_Of (Item.Index)).Reader_Cap));

   -------------------
   -- Forget_Signal --
   -------------------

   procedure Forget_Signal (Signal : in out Rose.Capabilities.Capability) is
   begin
      if Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Signal);
         Signal := Rose.Capabilities.Null_Capability;
      end if;
   end Forget_Signal;

   ----------
   -- Free --
   ----------

   procedure Free (Item : in out Buffer) is
   begin
      if Item.Address /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Item.Address);
      end if;

      --  Closing the region releases it, and deletes Item.Region and the
      --  caps that the release fetched for the region's calls.

      if Item.Region /= Rose.Capabilities.Null_Capability then
         declare
            Region : Rose.Interfaces.Storage.Region.Client.Region_Client;
         begin
            Rose.Interfaces.Storage.Region.Client.Open (Region, Item.Region);
            Rose.Interfaces.Storage.Region.Client.Close (Region);
         end;
      end if;

      if Item.Region_Access /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Item.Region_Access);
      end if;

      Item := (others => <>);
   end Free;

   ----------------
   -- Get_Buffer --
   ----------------

   overriding function Get_Buffer
     (Item : in out Window_Surface)
      return Rose.Interfaces.Storage.Region_Access.Region_Access_Object'Class
   is
      W : Window renames Windows (Window_Of (Item.Index));
   begin

      --  After a resize, the client asks for the new buffer: it has
      --  finished with the old one.

      if W.Resized then
         Free (W.Old);
         W.Resized := False;
      end if;

      return Rose.Interfaces.Storage.Region_Access.Client.From_Cap
        (W.Current.Region_Access);
   end Get_Buffer;

   -----------------
   -- Get_Pointer --
   -----------------

   overriding procedure Get_Pointer
     (Item    : in out Window_Surface;
      Over    : out Boolean;
      X       : out Interfaces.Integer_32;
      Y       : out Interfaces.Integer_32;
      Buttons : out Rose.Words.Word)
   is
      Index : constant Window_Index := Window_Of (Item.Index);
   begin
      if Used (Index)
        and then (Grab = Index
                  or else Window_At (Pointer_X, Pointer_Y) = Index)
      then
         Over := True;
         X := Pointer_X - Interfaces.Integer_32 (Windows (Index).Area.X);
         Y := Pointer_Y - Interfaces.Integer_32 (Windows (Index).Area.Y);
         Buttons := Rose.Words.Word (Pointer_Buttons);
      else
         Over := False;
         X := 0;
         Y := 0;
         Buttons := 0;
      end if;
   end Get_Pointer;

   --------------
   -- Get_Size --
   --------------

   overriding procedure Get_Size
     (Item   : in out Window_Surface;
      Width  : out Rose.Words.Word;
      Height : out Rose.Words.Word)
   is
      W : Window renames Windows (Window_Of (Item.Index));
   begin
      Width := Word (W.Area.Width);
      Height := Word (W.Area.Height);
   end Get_Size;

   -----------------
   -- Hide_Cursor --
   -----------------

   procedure Hide_Cursor is
      Pixels : array (0 .. Root_Width * Root_Height - 1)
        of Rose.Drawing.Pixel
        with Import, Address => Root_Address;
      Area   : Trellis_Layout.Rectangle renames Cursor_Area;
   begin
      if Cursor_Shown then
         for Row in 0 .. Area.Height - 1 loop
            for Col in 0 .. Area.Width - 1 loop
               Pixels ((Area.Y + Row) * Root_Width + Area.X + Col) :=
                 Under (Row * Area.Width + Col);
            end loop;
         end loop;
         Cursor_Shown := False;
      end if;
   end Hide_Cursor;

   -------------
   -- Lay_Out --
   -------------

   procedure Lay_Out is
      Root_Area : constant Trellis_Layout.Rectangle :=
                    (0, 0, Root_Width, Root_Height);
      Strip     : constant Trellis_Layout.Rectangle :=
                    Trellis_Toolbar.Strip
                      (Root_Width, Root_Height, Strip_Height, Toolbar_Edge);
      Number    : constant Trellis_Workspaces.Workspace_Number :=
                    Trellis_Workspaces.Shown (Spaces);
      Places    : Trellis_Workspaces.Places;
      Areas     : array (Window_Index) of Trellis_Layout.Rectangle;
      Placed    : array (Window_Index) of Boolean := (others => False);
      Fresh     : array (Window_Index) of Boolean := (others => False);
      --  The windows that are new, whose buffers have nothing in them.
      Sized     : array (Window_Index) of Boolean := (others => False);
      --  The windows that have an area of their own even when they aren't
      --  placed: the lock surface.
   begin
      --  The layout has the root without the toolbar's strip (ADR 0058,
      --  section 1), whose surfaces are packed from each end, whichever
      --  workspace is shown. One that the strip has no room for, after the
      --  root has narrowed, isn't shown, as a tile that the layout doesn't
      --  place.

      Trellis_Scripts.Lay_Out (Spaces, Number, Tiles_Area, Places);

      for At_End in Trellis_Toolbar.Toolbar_End loop
         for I in 1 .. Trellis_Toolbar.Count (Bar, At_End) loop
            declare
               Index : constant Window_Index :=
                         Trellis_Toolbar.Window_At (Bar, At_End, I);
               Area  : constant Trellis_Layout.Rectangle :=
                         Trellis_Toolbar.Place (Bar, Index, Strip);
            begin
               if not Trellis_Layout.Is_Empty (Area) then
                  Areas (Index) := Area;
                  Placed (Index) := True;
               end if;
            end;
         end loop;
      end loop;

      for I in 1 .. Places.Count loop
         declare
            Index : constant Window_Index :=
                      Trellis_Workspaces.Window_At
                        (Spaces, Number, Places.Items (I).Window);
         begin
            Areas (Index) := Places.Items (I).Area;
            Placed (Index) := True;
         end;
      end loop;

      --  The lock surface is on no workspace. Its place is centred on the
      --  root, at the size it asked for, cut to the root; it keeps that
      --  place while the display is unlocked, and is shown only while it
      --  is locked (ADR 0067, section 2).

      if Lock_Window /= 0 and then Used (Lock_Window) then
         Areas (Lock_Window) :=
           Trellis_Sign_In.Place
             (Lock_Width, Lock_Height, Root_Width, Root_Height);
         Placed (Lock_Window) := Locked;
         Sized (Lock_Window) := True;
      end if;

      for Position in Windows.Iterate loop
         declare
            Index : constant Window_Index := Window_Maps.Key (Position);
            W     : Window renames Windows (Position);
         begin
            W.Visible := Placed (Index);

            --  A window that the layout doesn't place keeps its area and
            --  its buffer, and has no Size event; unless it is new, when
            --  its buffer is the root's size until it is placed.

            if Placed (Index)
              or else Sized (Index)
              or else Trellis_Layout.Is_Empty (W.Area)
            then
               declare
                  Area : constant Trellis_Layout.Rectangle :=
                           (if Placed (Index) or else Sized (Index)
                            then Areas (Index)
                            else Root_Area);
                  New_Size : constant Boolean :=
                               Area.Width /= W.Area.Width
                               or else Area.Height /= W.Area.Height;
               begin
                  if Trellis_Layout.Is_Empty (W.Area) then

                     --  A new window: its client asks for the buffer.

                     W.Area := Area;
                     W.Current := New_Buffer (Area);
                     Fresh (Index) := True;
                  elsif New_Size then

                     --  The client keeps the buffer it has until it asks
                     --  for the new one, after the Size event. If it
                     --  hadn't asked for the last new one yet, that one is
                     --  never seen, and goes.

                     if W.Resized then
                        Free (W.Current);
                     else
                        W.Old := W.Current;
                     end if;
                     W.Area := Area;
                     W.Current := New_Buffer (Area);
                     W.Resized := True;
                     Rose.Surface_Events.Add
                       (W.Queue, Rose.Surface_Events.Size_Event,
                        Word_32 (Area.Width), Word_32 (Area.Height));
                     Event_Queued (Index);
                  else

                     --  Moved, at the same size: the buffer is copied to
                     --  its new place below.

                     W.Area := Area;
                  end if;
               end;
            end if;
         end;
      end loop;

      --  The root again: the background, then each window that shows its
      --  buffer, then the cursor. A window that is waiting for its client
      --  shows the background, as does a new one until its first damage,
      --  and every window but the lock surface while the display is
      --  locked. One that the layout doesn't place isn't drawn.

      Cursor_Shown := False;
      Draw_Background ((0, 0, Root_Width, Root_Height));
      for Position in Windows.Iterate loop
         declare
            Index : constant Window_Index := Window_Maps.Key (Position);
            W     : Window renames Windows (Position);
         begin
            if Shown (Index)
              and then not W.Resized
              and then not Fresh (Index)
            then
               Rose.Drawing.Copy
                 (Source => Rose.Drawing.To_Bitmap
                              (W.Current.Address,
                               W.Area.Width, W.Area.Height),
                  Area   => (0, 0, W.Area.Width, W.Area.Height),
                  Target => Root_Bitmap,
                  X      => W.Area.X,
                  Y      => W.Area.Y);
            end if;
         end;
      end loop;
      Show_Cursor;
      Damage_Root ((0, 0, Root_Width, Root_Height));
   end Lay_Out;

   ------------------
   -- Load_Scripts --
   ------------------

   procedure Load_Scripts is

      Max_Names : constant := 16;
      Max_Name  : constant := 64;

      type Leaf_Name is
         record
            Text : String (1 .. Max_Name);
            Last : Natural := 0;
         end record;

      type Leaf_Names is array (1 .. Max_Names) of Leaf_Name;

      procedure Load_From
        (From   : in out Rose.Configuration.Settings;
         Label  : String;
         Loaded : out Boolean);
      --  Load the scripts in From, and its layouts list. Loaded is False
      --  if they failed to load, and True if they loaded, or From has
      --  none. Label is what the message of a load says was loaded.

      function Setting
        (Path    : String;
         Default : Positive)
         return Positive;
      --  The setting at Path, a positive number, or Default.

      ---------------
      -- Load_From --
      ---------------

      procedure Load_From
        (From   : in out Rose.Configuration.Settings;
         Label  : String;
         Loaded : out Boolean)
      is
         Has_Scripts : Boolean := False;

         procedure Found (Name : String);
         --  Note that the branch scripts has an entry.

         procedure Load_Branch (Branch : String);
         --  Load each leaf of Branch, in order of its name.

         procedure Load_Leaf (Path : String);
         --  Read the leaf at Path, and load it as a script.

         -----------
         -- Found --
         -----------

         procedure Found (Name : String) is
            pragma Unreferenced (Name);
         begin
            Has_Scripts := True;
         end Found;

         -----------------
         -- Load_Branch --
         -----------------

         procedure Load_Branch (Branch : String) is
            Names : Leaf_Names;
            Count : Natural := 0;

            procedure Take (Name : String);

            ----------
            -- Take --
            ----------

            procedure Take (Name : String) is
               Position : Positive;
            begin
               if Count = Max_Names or else Name'Length > Max_Name then
                  Trellis_Scripts.Fail_Load
                    (Branch & ": left out " & Name);
                  return;
               end if;

               --  In order of name: layers promise none.

               Position := Count + 1;
               while Position > 1
                 and then Names (Position - 1).Text
                            (1 .. Names (Position - 1).Last) > Name
               loop
                  Names (Position) := Names (Position - 1);
                  Position := Position - 1;
               end loop;
               Names (Position).Text (1 .. Name'Length) := Name;
               Names (Position).Last := Name'Length;
               Count := Count + 1;
            end Take;

         begin
            Rose.Configuration.Iterate_Children
              (From, Branch, Take'Access);
            for I in 1 .. Count loop
               Load_Leaf (Branch & "/" & Names (I).Text (1 .. Names (I).Last));
            end loop;
         end Load_Branch;

         ---------------
         -- Load_Leaf --
         ---------------

         procedure Load_Leaf (Path : String) is
            use Ada.Streams;
            Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
              .Releasable_Reader_Client;
            Buffer : Stream_Element_Array (1 .. 512);
            Last   : Stream_Element_Offset;
            Length : Natural := 0;
         begin
            Rose.Configuration.Open_Reader (From, Path, Reader);
            begin
               loop
                  Reader.Read (Buffer, Last);
                  exit when Last < Buffer'First;
                  for Element of Buffer (Buffer'First .. Last) loop
                     if Length = Script_Text'Last then
                        raise Constraint_Error with "too long";
                     end if;
                     Length := Length + 1;
                     Script_Text (Length) := Character'Val (Element);
                  end loop;
               end loop;
            exception
               when others =>
                  Rose.Interfaces.Streams.Releasable_Reader.Client.Close
                    (Reader);
                  raise;
            end;
            Rose.Interfaces.Streams.Releasable_Reader.Client.Close (Reader);
            Trellis_Scripts.Load_Script (Path, Script_Text (1 .. Length));
         exception
            when E : others =>
               Trellis_Scripts.Fail_Load
                 (Path & ": not read: "
                  & Ada.Exceptions.Exception_Name (E) & " "
                  & Ada.Exceptions.Exception_Message (E));
         end Load_Leaf;

      begin
         Loaded := True;

         begin
            Trellis_Scripts.Set_Layout_Names
              (Rose.Configuration.Get_String (From, "layouts", ""));
         exception
            when E : others =>
               Ada.Text_IO.Put_Line
                 ("trellis: layouts takes its default: "
                  & Ada.Exceptions.Exception_Name (E));
               Trellis_Scripts.Set_Layout_Names ("");
         end;

         --  Without scripts, trellis has the built-in layouts and keys,
         --  and no machine.

         Rose.Configuration.Iterate_Children
           (From, "scripts", Found'Access);
         if not Has_Scripts then
            return;
         end if;

         Trellis_Scripts.Set_Budget
           (Setting ("scripts/budget", Trellis_Scripts.Default_Budget));
         Trellis_Scripts.Start_Load
           (Spaces, Setting ("scripts/heap", Trellis_Scripts.Default_Heap));

         Load_Branch ("scripts/library");
         Load_Branch ("scripts/layouts");
         if Rose.Configuration.Has (From, "scripts/keys") then
            Load_Leaf ("scripts/keys");
         end if;

         Trellis_Scripts.Finish_Load (Spaces, Tiles_Area, Loaded);
         if Loaded then
            Ada.Text_IO.Put_Line ("trellis: " & Label & " loaded");
         end if;
      end Load_From;

      -------------
      -- Setting --
      -------------

      function Setting
        (Path    : String;
         Default : Positive)
         return Positive
      is
         Value : constant Interfaces.Integer_64 :=
                   Rose.Configuration.Get_Integer
                     (Installed, Path, Interfaces.Integer_64 (Default));
      begin
         if Value < 1 or else Value > Interfaces.Integer_64 (Integer'Last)
         then
            Ada.Text_IO.Put_Line
              ("trellis: " & Path & " takes its default: out of range");
            return Default;
         end if;
         return Positive (Value);
      exception
         when E : others =>
            Ada.Text_IO.Put_Line
              ("trellis: " & Path & " takes its default: "
               & Ada.Exceptions.Exception_Name (E));
            return Default;
      end Setting;

      Loaded : Boolean;

   begin
      if Rose.Configuration.Layer_Count (Installed) = 0 then
         return;
      end if;

      if Overrides_Cap = Rose.Capabilities.Null_Capability then
         Load_From (Config, "scripts", Loaded);
      else
         Load_From (Config, "scripts, through the user's settings", Loaded);

         --  A user's scripts that fail cost only that user: the installed
         --  scripts are loaded alone, and the built-ins are used only if
         --  they fail too (ADR 0068, section 6).

         if not Loaded then
            Ada.Text_IO.Put_Line
              ("trellis: the user's scripts failed to load:"
               & " loading the installed scripts alone");
            Load_From (Installed, "the installed scripts", Loaded);
         end if;
      end if;

      Trellis_Workspaces.Keep_Layouts (Spaces, Trellis_Scripts.Layouts);
   end Load_Scripts;

   ----------
   -- Lock --
   ----------

   overriding procedure Lock (Item : in out Lock_Object) is
      pragma Unreferenced (Item);
   begin
      if not Locked then
         Lock_Display;
      end if;
   end Lock;

   ------------------
   -- Lock_Display --
   ------------------

   procedure Lock_Display is
   begin
      if Lock_Window = 0 then
         return;
      end if;

      --  A grab ends: after a restore its buttons are long up, and the
      --  window that has it is no longer shown.

      Locked := True;
      Grab := 0;
      Lay_Out;
      Update_Focus;
   end Lock_Display;

   ----------------
   -- Map_Buffer --
   ----------------

   procedure Map_Buffer (Item : in out Buffer) is
   begin
      if Item.Region_Access /= Rose.Capabilities.Null_Capability then
         Item.Address := Map_Region (Item.Region_Access);
      end if;
   end Map_Buffer;

   ----------------
   -- Map_Region --
   ----------------

   function Map_Region
     (Access_Cap : Rose.Capabilities.Capability)
      return System.Address
   is
      use Rose.Interfaces.Storage.Region_Access.Client;
      Region  : Region_Access_Client;
      Address : System.Address;
   begin
      Open (Region, Access_Cap);
      Address := Rose.Shared_Regions.Map (Region);

      --  Mapping read the region's range, which fetched the caps for
      --  all its calls.

      Rose.System_Calls.Delete_Cap (Get_Get_Range_Cap (Region));
      Rose.System_Calls.Delete_Cap (Get_Get_Cap (Region));
      Rose.System_Calls.Delete_Cap (Get_Put_Cap (Region));
      Rose.System_Calls.Delete_Cap (Get_Read_Cap (Region));
      return Address;
   end Map_Region;

   --------------
   -- Map_Root --
   --------------

   procedure Map_Root is
      Width, Height : Word;
   begin

      --  The cursor is on the old buffer, if anywhere.

      Cursor_Shown := False;

      if Root_Address /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Root_Address);
         Root_Address := System.Null_Address;
      end if;

      if Root_Mapped then
         Rose.Interfaces.Storage.Region_Access.Client.Close (Root_Buffer);
         Root_Mapped := False;
      end if;

      Root.Get_Size (Width, Height);
      Root_Width := Natural (Width);
      Root_Height := Natural (Height);

      declare
         Region : Rose.Interfaces.Storage.Region_Access
           .Region_Access_Object'Class := Root.Get_Buffer;
      begin
         Rose.Interfaces.Storage.Region_Access.Client.Open
           (Root_Buffer, Region.Region_Access_Cap);
         Root_Mapped := True;
         Root_Address := Rose.Shared_Regions.Map (Root_Buffer);
      end;

      Compose_Background;
   end Map_Root;

   -----------------
   -- Move_Cursor --
   -----------------

   procedure Move_Cursor is
      Was_Shown : constant Boolean := Cursor_Shown;
      Old       : constant Trellis_Layout.Rectangle := Cursor_Area;
   begin
      if Draws_Cursor then
         Hide_Cursor;
         Show_Cursor;
         if Was_Shown then
            Damage_Root (Old);
         end if;
         if Cursor_Shown then
            Damage_Root (Cursor_Area);
         end if;
      end if;
   end Move_Cursor;

   ----------------
   -- New_Buffer --
   ----------------

   function New_Buffer (Area : Trellis_Layout.Rectangle) return Buffer is
   begin
      if not Bank_Opened then
         Rose.Interfaces.Storage.Bank.Client.Open (Bank, Buffers);
         Bank_Opened := True;
      end if;

      declare
         Region : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                    Bank.Reserve_Storage
                      (Word_64'Max
                         (Word_64 (Area.Width) * Word_64 (Area.Height) * 4,
                          4));
         Result : Buffer;
      begin

         --  The region is used only for its caps, so it fetches none for
         --  its calls; it is mapped through its Region_Access.

         Result.Region := Region.Region_Cap;
         Result.Region_Access := Region.Region_Access_Cap;
         Result.Address := Map_Region (Result.Region_Access);
         return Result;
      end;
   end New_Buffer;

   ----------------
   -- New_Window --
   ----------------

   function New_Window
     (In_Toolbar : Boolean := False;
      Width      : Positive := 1;
      At_End     : Trellis_Toolbar.Toolbar_End := Trellis_Toolbar.Left;
      Sign_In    : Boolean := False)
      return Window_Index
   is
   begin
      for Index in Window_Index loop
         if not Used (Index) then

            --  A new tile goes on the shown workspace, in front of the
            --  focused one, and takes the focus, from a toolbar surface
            --  too: the client asked for the surface to use it. A new
            --  toolbar surface goes after the others at its end, and
            --  takes nothing: a clock shouldn't take the keys from the
            --  terminal being typed in (ADR 0058, section 3). The lock
            --  surface goes on neither (ADR 0067, section 2). The window
            --  has no area yet, so Lay_Out gives it a buffer with no Size
            --  event, and moves the others.

            Windows.Insert (Index, (others => <>));
            if In_Toolbar then
               Trellis_Toolbar.Add (Bar, Index, Width, At_End);
            elsif Sign_In then
               Lock_Window := Index;
            else
               Trellis_Workspaces.Add (Spaces, Index);
               Toolbar_Keys := 0;
            end if;
            Lay_Out;

            Surface_Server.Attach (Context, Surfaces (Index)'Access);
            Reader_Server.Attach (Context, Readers (Index)'Access);
            Update_Focus;

            return Index;
         end if;
      end loop;

      raise Rose.Interfaces.Objects.Invocation_Error
        with "no room for another surface";
   end New_Window;

   ------------
   -- Notify --
   ------------

   overriding procedure Notify
     (Item   : in out Window_Surface;
      Signal : Rose.Capabilities.Capability)
   is
      W : Window renames Windows (Window_Of (Item.Index));
   begin
      if Signal /= W.Signal then
         Forget_Signal (W.Signal);
      end if;
      W.Signal := Signal;
   end Notify;

   ---------------------
   -- Notify_Requests --
   ---------------------

   overriding procedure Notify_Requests
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      if Signal /= Request_Signal then
         Forget_Signal (Request_Signal);
      end if;
      Request_Signal := Signal;
   end Notify_Requests;

   ---------------------
   -- Notify_Sign_Out --
   ---------------------

   overriding procedure Notify_Sign_Out
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      if Signal /= Sign_Out_Signal then
         Forget_Signal (Sign_Out_Signal);
      end if;
      Sign_Out_Signal := Signal;
   end Notify_Sign_Out;

   ----------------------
   -- Notify_Text_Mode --
   ----------------------

   overriding procedure Notify_Text_Mode
     (Item   : in out Display_Object;
      Signal : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      if Signal /= Text_Mode_Signal then
         Forget_Signal (Text_Mode_Signal);
      end if;
      Text_Mode_Signal := Signal;
   end Notify_Text_Mode;

   ----------------
   -- On_Pointer --
   ----------------

   procedure On_Pointer
     (X, Y    : Interfaces.Integer_32;
      Buttons : Rose.Words.Word_32)
   is
      Target : Object_Index;
   begin
      --  A button going down over a window grabs the pointer for it,
      --  and gives it the focus: a toolbar surface's the keys, while its
      --  workspace keeps its own focused window (ADR 0058, section 3).
      --  Its Focus event comes before the pointer's.

      if Pointer_Buttons = 0 and then Buttons /= 0 then
         Grab := Window_At (X, Y);
         if Grab /= 0 and then Grab /= Focused then
            if Trellis_Toolbar.Contains (Bar, Grab) then
               Toolbar_Keys := Grab;
            else
               Toolbar_Keys := 0;
               Trellis_Workspaces.Set_Focus (Spaces, Grab);
            end if;
            Update_Focus;
         end if;
      end if;

      Pointer_X := X;
      Pointer_Y := Y;
      Pointer_Buttons := Buttons;

      Target := (if Grab /= 0 then Grab else Window_At (X, Y));
      if Target /= 0 then
         declare
            W : Window renames Windows (Target);
         begin
            Rose.Surface_Events.Add
              (W.Queue, Rose.Surface_Events.Pointer_Event,
               To_Word (X - Interfaces.Integer_32 (W.Area.X)),
               To_Word (Y - Interfaces.Integer_32 (W.Area.Y)),
               Buttons);
            Event_Queued (Target);
         end;
      end if;

      --  The grab ends when the last button is up, once its window has
      --  been told.

      if Buttons = 0 then
         Grab := 0;
      end if;
   end On_Pointer;

   --------------------
   -- On_Root_Events --
   --------------------

   procedure On_Root_Events is
      use Ada.Streams;
      use Rose.Surface_Events;
      Buffer  : Stream_Element_Array (1 .. 16 * Event_Bytes);
      Last    : Stream_Element_Offset;
      Resized : Boolean := False;
      Moved   : Boolean := False;
      Focus   : Boolean := False;
   begin
      loop
         Root_Events.Read (Buffer, Last);
         exit when Last < Buffer'First;

         declare
            Start : Stream_Element_Offset := Buffer'First;
         begin
            while Start + Event_Bytes - 1 <= Last loop
               declare
                  Kind : constant Word_32 := Word_At (Buffer, Start);
               begin

                  --  Keys go to the focused window, and to no other
                  --  (#584). The pointer and the wheel go to the window
                  --  with the grab, or else to the one under the pointer
                  --  (#589). Any kind this version doesn't know is
                  --  dropped.

                  --  While the display is locked, every key goes to
                  --  the lock surface, chords among them (#507).

                  if Kind = Key_Event then
                     declare
                        Taken  : Boolean := False;
                        Target : constant Object_Index := Key_Window;
                     begin
                        if not Locked then
                           Take_Chord
                             (Word_At (Buffer, Start + 4),
                              Word_At (Buffer, Start + 8), Taken);
                        end if;
                        if not Taken and then Target /= 0 then
                           Add (Windows (Target).Queue, Kind,
                                Word_At (Buffer, Start + 4),
                                Word_At (Buffer, Start + 8),
                                Word_At (Buffer, Start + 12));
                           Event_Queued (Target);
                        end if;
                     end;

                  --  The root has gained or lost the keyboard: trellis
                  --  is nested, and the outer one moved its focus. The
                  --  focused window is told, after any new size.

                  elsif Kind = Focus_Event then
                     Root_Focused := Word_At (Buffer, Start + 4) /= 0;
                     Focus := True;

                  elsif Kind = Pointer_Event then
                     On_Pointer
                       (To_Integer (Word_At (Buffer, Start + 4)),
                        To_Integer (Word_At (Buffer, Start + 8)),
                        Word_At (Buffer, Start + 12));
                     Moved := True;

                  elsif Kind = Wheel_Event then
                     declare
                        Target : constant Object_Index := Pointer_Window;
                     begin
                        if Target /= 0 then
                           Add (Windows (Target).Queue, Kind,
                                Word_At (Buffer, Start + 4), 0, 0);
                           Event_Queued (Target);
                        end if;
                     end;

                  --  The root has a new size: trellis is nested, and its
                  --  parent laid out its windows again. Its buffer is a
                  --  new one.

                  elsif Kind = Size_Event then
                     Resized := True;
                  end if;
               end;
               Start := Start + Event_Bytes;
            end loop;
         end;
      end loop;

      --  The cursor is drawn once for all the events: Lay_Out draws it,
      --  after a new size.

      if Resized then
         Map_Root;
         Lay_Out;
      elsif Moved then
         Move_Cursor;
      end if;

      if Focus then
         Update_Focus;
      end if;
   end On_Root_Events;

   --------------
   -- Overlaps --
   --------------

   function Overlaps (A, B : Trellis_Layout.Rectangle) return Boolean
   is (not Trellis_Layout.Is_Empty (A)
       and then not Trellis_Layout.Is_Empty (B)
       and then A.X < B.X + B.Width and then B.X < A.X + A.Width
       and then A.Y < B.Y + B.Height and then B.Y < A.Y + A.Height);

   --------------------
   -- Pointer_Window --
   --------------------

   function Pointer_Window return Object_Index
   is (if Grab /= 0 then Grab else Window_At (Pointer_X, Pointer_Y));

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Window_Events;
      Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      W : Window renames Windows (Window_Of (Item.Index));
   begin
      if Rose.Surface_Events.Is_Empty (W.Queue)
        and then W.Signal = Rose.Capabilities.Null_Capability
      then
         Buffer := (others => 0);
         Last := 0;
         Rose.Server.Block_Current_Request (Context);
      else
         Rose.Surface_Events.Take (W.Queue, Buffer, Last);
      end if;
   end Read;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version   : Rose.Words.Word_32;
      Old_Focus : Object_Index := 0;
      Before_Lock : Trellis_Workspaces.Workspace_Number := 1;
      --  Before format 9, the workspace that was shown before the display
      --  locked, which the lock surface's workspace replaced until it
      --  unlocked.

      procedure Read_Window (Index : Window_Index);
      --  Read the state of window Index, which is used, after its Used
      --  flag or its index.

      -----------------
      -- Read_Window --
      -----------------

      procedure Read_Window (Index : Window_Index) is
         W      : Window renames Windows (Index);
         Prefix : constant String := Cap_Prefix (Index);
      begin
         Rose.Objects.Capability_Identifier'Read
           (Stream, Surface_Ids (Index));
         Rose.Objects.Capability_Identifier'Read
           (Stream, Reader_Ids (Index));
         Trellis_Layout.Rectangle'Read (Stream, W.Area);
         Boolean'Read (Stream, W.Resized);
         Rose.Interfaces.Screens.Surface.Cursor_Shape'Read
           (Stream, W.Cursor);
         if Version >= 2 then
            Boolean'Read (Stream, W.Chosen);
         end if;
         if Version >= 3 then
            Boolean'Read (Stream, W.Has_Focus);
         end if;
         if Version >= 6 then
            Boolean'Read (Stream, W.Visible);
         end if;
         Rose.Surface_Events.Event_Queue'Read (Stream, W.Queue);
         W.Current :=
           (Region        => Named.Cap (Prefix & "Region"),
            Region_Access => Named.Cap (Prefix & "Access"),
            Address       => System.Null_Address);
         W.Old :=
           (Region        => Named.Cap (Prefix & "Old_Region"),
            Region_Access => Named.Cap (Prefix & "Old_Access"),
            Address       => System.Null_Address);
         W.Signal := Named.Cap (Prefix & "Signal");

         if W.Current.Region = Rose.Capabilities.Null_Capability
           or else W.Current.Region_Access
             = Rose.Capabilities.Null_Capability
         then
            raise Rose.Replacement.Bad_State
              with "trellis: a window has no buffer";
         end if;
      end Read_Window;

   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "trellis: unknown format";
      end if;

      --  A saved state names no caps, and its buffers can't be restored:
      --  trellis only takes over from a running version.

      Buffers := Named.Cap ("Buffers");
      Root_Events_Cap := Named.Cap ("Root_Events");
      Request_Signal := Named.Cap ("Requests");
      Sign_Out_Signal := Named.Cap ("Sign_Out");
      Text_Mode_Signal := Named.Cap ("Text_Mode");
      if Buffers = Rose.Capabilities.Null_Capability
        or else Root_Events_Cap = Rose.Capabilities.Null_Capability
      then
         raise Rose.Replacement.Bad_State
           with "trellis: no buffers to take over";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Display_Id);

      --  From format 7, the number of used windows, and each one's index
      --  and state; before it, each of the Old_Max_Windows windows' Used
      --  flag, and the state of each that is used.

      if Version >= 7 then
         declare
            Count : Rose.Words.Word_32;
            Index : Rose.Words.Word_32;
         begin
            Rose.Words.Word_32'Read (Stream, Count);
            if Count > Max_Windows then
               raise Rose.Replacement.Bad_State
                 with "trellis: too many windows";
            end if;
            for I in 1 .. Count loop
               Rose.Words.Word_32'Read (Stream, Index);
               if Index not in 1 .. Max_Windows
                 or else Used (Window_Index (Index))
               then
                  raise Rose.Replacement.Bad_State
                    with "trellis: bad window index";
               end if;
               Windows.Insert (Window_Index (Index), (others => <>));
               Read_Window (Window_Index (Index));
            end loop;
         end;
      else
         for Index in 1 .. Trellis_Layout.Old_Max_Windows loop
            declare
               Is_Used : Boolean;
            begin
               Boolean'Read (Stream, Is_Used);
               if Is_Used then
                  Windows.Insert (Index, (others => <>));
                  Read_Window (Index);
               end if;
            end;
         end loop;
      end if;

      if Version >= 2 then
         Boolean'Read (Stream, Draws_Cursor);
         Interfaces.Integer_32'Read (Stream, Pointer_X);
         Interfaces.Integer_32'Read (Stream, Pointer_Y);
         Rose.Words.Word_32'Read (Stream, Pointer_Buttons);
         Object_Index'Read (Stream, Grab);
         Draws_Cursor_Known := True;
      end if;

      --  Before format 3, keys went to the first window, which is taken
      --  as focused and as having been told.

      if Version >= 3 then
         Object_Index'Read (Stream, Old_Focus);
         Boolean'Read (Stream, Root_Focused);
      else
         if not Windows.Is_Empty then
            Old_Focus := Windows.First_Key;
            Windows (Old_Focus).Has_Focus := True;
         end if;
      end if;

      --  The tree of formats 4 and 5 is read, and goes: the windows go
      --  on the first workspace, master first, and the focus stays.

      if Version in 4 .. 5 then
         declare
            Tree   : Trellis_Layout.Tree;
            Split  : Trellis_Layout.Split_Kind;
            Chosen : Boolean;
            pragma Warnings (Off, Tree);
            pragma Warnings (Off, Split);
            pragma Warnings (Off, Chosen);
         begin
            Trellis_Layout.Tree'Read (Stream, Tree);
            Trellis_Layout.Split_Kind'Read (Stream, Split);
            Boolean'Read (Stream, Chosen);
         end;
      end if;

      if Version >= 7 then
         Trellis_Workspaces.Read_Display (Stream, Spaces);
         if Version <= 8 then
            Trellis_Workspaces.Workspace_Number'Read (Stream, Before_Lock);
         end if;
      elsif Version = 6 then
         Trellis_Workspaces.Read_Display_6 (Stream, Spaces);
         Trellis_Workspaces.Workspace_Number'Read (Stream, Before_Lock);
      else
         for Position in reverse Windows.Iterate loop
            Trellis_Workspaces.Add (Spaces, Window_Maps.Key (Position));
         end loop;
         if Used (Old_Focus) then
            Trellis_Workspaces.Set_Focus (Spaces, Old_Focus);
         end if;
         Relay_Out := True;
      end if;

      if Version >= 5 then
         Rose.Objects.Capability_Identifier'Read (Stream, Lock_Id);
         Object_Index'Read (Stream, Lock_Window);
         Boolean'Read (Stream, Locked);
      end if;

      --  From format 9, the lock surface's size; it is on no workspace.
      --  Before it, the lock surface was a tile: it comes off its
      --  workspace, with the root's size, and the workspace that was shown
      --  before the display locked is shown again (ADR 0067, #1700).

      if Version >= 9 then
         Rose.Words.Word'Read (Stream, Lock_Width);
         Rose.Words.Word'Read (Stream, Lock_Height);
         if Lock_Window /= 0
           and then (not Used (Lock_Window)
                     or else Trellis_Workspaces.Contains
                               (Spaces, Lock_Window))
         then
            raise Rose.Replacement.Bad_State
              with "trellis: bad lock window";
         end if;
      elsif Lock_Window /= 0 then
         Lock_Width := Rose.Words.Word'Last;
         Lock_Height := Rose.Words.Word'Last;
         Trellis_Workspaces.Remove (Spaces, Lock_Window);
         if Locked then
            Trellis_Workspaces.View (Spaces, Before_Lock);
         end if;
         Relay_Out := True;
      end if;

      --  From format 8, the toolbar (ADR 0058, section 4). Its windows are
      --  used, and on no workspace; the one with the keys is one of them.

      if Version >= 8 then
         Trellis_Toolbar.Read_Toolbar (Stream, Bar);
         Object_Index'Read (Stream, Toolbar_Keys);

         for At_End in Trellis_Toolbar.Toolbar_End loop
            for I in 1 .. Trellis_Toolbar.Count (Bar, At_End) loop
               declare
                  Index : constant Window_Index :=
                            Trellis_Toolbar.Window_At (Bar, At_End, I);
               begin
                  if not Used (Index)
                    or else Trellis_Workspaces.Contains (Spaces, Index)
                  then
                     raise Rose.Replacement.Bad_State
                       with "trellis: bad toolbar window";
                  end if;
               end;
            end loop;
         end loop;

         if Toolbar_Keys /= 0
           and then not Trellis_Toolbar.Contains (Bar, Toolbar_Keys)
         then
            raise Rose.Replacement.Bad_State
              with "trellis: the keys are on no toolbar window";
         end if;
      end if;

      Rose.Interfaces.Streams.Reader.Client.Open
        (Root_Events, Root_Events_Cap);
      Taken_Over := True;
   end Read_State;

   ---------------------------
   -- Read_Toolbar_Settings --
   ---------------------------

   procedure Read_Toolbar_Settings is
      Edge_Path   : constant String := "toolbar/edge";
      Height_Path : constant String := "toolbar/height";

      procedure Trace (Path, Message : String);
      --  Say on serial that Path takes its default, and why.

      -----------
      -- Trace --
      -----------

      procedure Trace (Path, Message : String) is
      begin
         Ada.Text_IO.Put_Line
           ("trellis: " & Path & " takes its default: " & Message);
      end Trace;

   begin
      Toolbar_Edge := Trellis_Toolbar.Default_Edge;
      Toolbar_Setting := Trellis_Toolbar.Default_Height;

      if Rose.Configuration.Layer_Count (Config) = 0 then
         return;
      end if;

      begin
         Toolbar_Edge := Trellis_Toolbar.Edge'Val
           (Rose.Configuration.Get_Choice
              (Config, Edge_Path, "top bottom", 1) - 1);
      exception
         when E : others =>
            Trace (Edge_Path, Ada.Exceptions.Exception_Message (E));
            Toolbar_Edge := Trellis_Toolbar.Default_Edge;
      end;

      --  A height that is out of range for this root is kept, and
      --  Strip_Height uses the default in its place, so that it is used if
      --  the root grows (#1461).

      declare
         Value : Interfaces.Integer_64;
      begin
         Value := Rose.Configuration.Get_Integer
           (Config, Height_Path,
            Interfaces.Integer_64 (Trellis_Toolbar.Default_Height));
         if Value not in 1 .. Interfaces.Integer_64 (Integer'Last) then
            Trace (Height_Path, "out of range");
         else
            Toolbar_Setting := Integer (Value);
            if not Trellis_Toolbar.Is_Valid_Height
              (Toolbar_Setting, Root_Height)
            then
               Trace (Height_Path, "out of range");
            end if;
         end if;
      exception
         when E : others =>
            Trace (Height_Path, Ada.Exceptions.Exception_Message (E));
      end;
   end Read_Toolbar_Settings;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Reader_Interface));

   ---------------------------
   -- Releasable_Reader_Cap --
   ---------------------------

   overriding function Releasable_Reader_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Window_Events) is
      pragma Unreferenced (Item);
   begin
      --  No client holds this interface: trellis detaches the events
      --  itself when their surface is released.

      null;
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Window_Surface) is
   begin
      if not Used (Item.Index) then
         return;
      end if;

      --  The generated handler detaches the surface. Its events go with
      --  it, and the other windows take its place.

      Reader_Server.Detach (Context, Readers (Item.Index)'Access);
      if Grab = Item.Index then
         Grab := 0;
      end if;

      declare
         W : Window renames Windows (Item.Index);
      begin
         Free (W.Current);
         Free (W.Old);
         Forget_Signal (W.Signal);
      end;

      Windows.Delete (Item.Index);
      Trellis_Workspaces.Remove (Spaces, Item.Index);

      --  A toolbar surface's neighbours close up, and the last one takes
      --  the strip away. If it had the keys, they go back to the shown
      --  workspace.

      Trellis_Toolbar.Remove (Bar, Item.Index);
      if Toolbar_Keys = Item.Index then
         Toolbar_Keys := 0;
      end if;

      --  Without its lock surface, the display no longer locks, and the
      --  windows are shown again.

      if Lock_Window = Window_Of (Item.Index) then
         Lock_Window := 0;
         Locked := False;
      end if;

      Lay_Out;
      Update_Focus;
   end Release;

   ---------------------
   -- Reload_Settings --
   ---------------------

   procedure Reload_Settings is
   begin
      Compose_Background;

      --  A new edge or height moves the strip at once: Lay_Out gives each
      --  toolbar surface the new height, with a Size event if it changed,
      --  and lays the workspace out in its new area (ADR 0058, section 5).

      Read_Toolbar_Settings;

      --  The user may have made scripts of their own since the overrides
      --  were given: they are loaded now, and the next Set_Overrides
      --  loads the scripts again, so that none of them stays after a
      --  sign-out (ADR 0068, section 3).

      if Overrides_Cap /= Rose.Capabilities.Null_Capability then
         Overrides_Scripts := True;
      end if;
      Load_Scripts;
      Lay_Out;
      Update_Focus;
   end Reload_Settings;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Window_Events)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Resource_Interface));

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Window_Surface)
      return Rose.Capabilities.Capability
   is (Surface_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Screens.Surface.Resource_Interface));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Restore_Listener)
      return Rose.Capabilities.Capability
   is (Restorable_Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restore_Listener) is
      pragma Unreferenced (Item);
   begin

      --  With a lock surface, the display locks at every restore, before
      --  it gives out any key (ADR 0018, section 5, #507).

      Lock_Display;
   end Restored;

   ----------------
   -- Set_Cursor --
   ----------------

   overriding procedure Set_Cursor
     (Item  : in out Window_Surface;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape)
   is
      Index : constant Window_Index := Window_Of (Item.Index);
   begin
      Windows (Index).Cursor := Shape;
      Windows (Index).Chosen := True;
      if Pointer_Window = Index then
         Move_Cursor;
      end if;
   end Set_Cursor;


   -------------------
   -- Set_Overrides --
   -------------------

   overriding procedure Set_Overrides
     (Item      : in out Display_Object;
      Overrides : in out Rose.Interfaces.Common.Tree.Tree_Object'Class)
   is
      pragma Unreferenced (Item);
      Tree : constant Rose.Capabilities.Capability := Overrides.Tree_Cap;
   begin
      if Tree /= Overrides_Cap then
         Rose.Configuration.Close (Config);
         Forget_Signal (Overrides_Cap);
      end if;
      Overrides_Cap := Tree;
      Apply_Overrides;
   end Set_Overrides;

   -----------------
   -- Show_Cursor --
   -----------------

   procedure Show_Cursor is
      Pixels : array (0 .. Root_Width * Root_Height - 1)
        of Rose.Drawing.Pixel
        with Import, Address => Root_Address;

      procedure Draw
        (Image        : Trellis_Cursors.Cursor_Image;
         Hot_X, Hot_Y : Natural);
      --  Draw Image with its hotspot at the pointer, kept on the root.

      ----------
      -- Draw --
      ----------

      procedure Draw
        (Image        : Trellis_Cursors.Cursor_Image;
         Hot_X, Hot_Y : Natural)
      is
         X     : constant Integer :=
                   Integer
                     (Interfaces.Integer_32'Max
                        (0, Interfaces.Integer_32'Min
                              (Pointer_X,
                               Interfaces.Integer_32 (Root_Width - 1))));
         Y     : constant Integer :=
                   Integer
                     (Interfaces.Integer_32'Max
                        (0, Interfaces.Integer_32'Min
                              (Pointer_Y,
                               Interfaces.Integer_32 (Root_Height - 1))));
         Left  : constant Integer := X - Hot_X;
         Top   : constant Integer := Y - Hot_Y;
         X0    : constant Natural := Integer'Max (Left, 0);
         Y0    : constant Natural := Integer'Max (Top, 0);
         X1    : constant Integer :=
                   Integer'Min (Left + Image'Length (2), Root_Width);
         Y1    : constant Integer :=
                   Integer'Min (Top + Image'Length (1), Root_Height);
      begin
         if X1 <= X0 or else Y1 <= Y0 then
            return;
         end if;

         Cursor_Area := (X0, Y0, X1 - X0, Y1 - Y0);
         for Row in Y0 .. Y1 - 1 loop
            for Col in X0 .. X1 - 1 loop
               declare
                  Pixel : Rose.Drawing.Pixel renames
                            Pixels (Row * Root_Width + Col);
                  Ink   : constant Character :=
                            Image (Image'First (1) + Row - Top,
                                   Image'First (2) + Col - Left);
               begin
                  Under ((Row - Y0) * (X1 - X0) + Col - X0) := Pixel;
                  if Ink = '#' then
                     Pixel := Black;
                  elsif Ink = 'o' then
                     Pixel := White;
                  end if;
               end;
            end loop;
         end loop;
      end Draw;

      Index : Object_Index;

   begin
      if not Draws_Cursor
        or else Cursor_Shown
        or else Root_Address = System.Null_Address
        or else Root_Width = 0
        or else Root_Height = 0
      then
         return;
      end if;

      Cursor_Area := (others => 0);
      Index := Pointer_Window;

      if not Used (Index) or else not Windows (Index).Chosen then
         Draw (Trellis_Cursors.Rose.Image,
               Trellis_Cursors.Rose.Hot_X, Trellis_Cursors.Rose.Hot_Y);
      else
         case Windows (Index).Cursor is
            when Rose.Interfaces.Screens.Surface.Arrow =>
               Draw (Trellis_Cursors.Arrow,
                     Trellis_Cursors.Arrow_Hot_X, Trellis_Cursors.Arrow_Hot_Y);
            when Rose.Interfaces.Screens.Surface.Text =>
               Draw (Trellis_Cursors.Text,
                     Trellis_Cursors.Text_Hot_X, Trellis_Cursors.Text_Hot_Y);
            when Rose.Interfaces.Screens.Surface.Crosshair =>
               Draw (Trellis_Cursors.Crosshair,
                     Trellis_Cursors.Crosshair_Hot_X,
                     Trellis_Cursors.Crosshair_Hot_Y);
            when Rose.Interfaces.Screens.Surface.Busy =>
               Draw (Trellis_Cursors.Busy,
                     Trellis_Cursors.Busy_Hot_X, Trellis_Cursors.Busy_Hot_Y);
         end case;
      end if;

      Cursor_Shown := True;
   end Show_Cursor;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Surface_Cap --
   -----------------

   overriding function Surface_Cap
     (Item : in out Window_Surface)
      return Rose.Capabilities.Capability
   is (Surface_Server.Cap_Of (Context, Item));

   -------------------
   -- Surface_Count --
   -------------------

   overriding function Surface_Count
     (Item : in out Display_Object)
      return Rose.Words.Word
   is (Rose.Words.Word (Window_Count));

   ----------------
   -- Take_Chord --
   ----------------

   procedure Take_Chord
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32;
      Taken : out Boolean)
   is
      Result  : Trellis_Scripts.Key_Result;
      Changed : Boolean := False;
      Again   : Boolean := False;

      procedure Send (Signal : Rose.Capabilities.Capability);
      --  Invoke Signal, never waiting, if there is one.

      ----------
      -- Send --
      ----------

      procedure Send (Signal : Rose.Capabilities.Capability) is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         if Signal /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Initialize_Send (Params, Signal);
            Rose.System_Calls.Invoke_Capability (Params);
         end if;
      end Send;

   begin
      Trellis_Scripts.On_Key (Spaces, Code, State, Result);

      --  A key that on-key asks nothing of, or asks to pass, goes to the
      --  focused surface, as does any key without Control and Alt.

      Taken := not Result.Pass;

      --  The actions all take effect, in order, once on-key has returned
      --  (ADR 0059, section 2).

      for I in 1 .. Result.Count loop
         declare
            Item : Trellis_Workspaces.Action renames Result.Actions (I);
         begin
            case Item.Kind is
               when Trellis_Workspaces.No_Action | Trellis_Workspaces.Pass =>
                  null;

               when Trellis_Workspaces.New_Terminal =>

                  --  Trellis only says that a new window is wanted:
                  --  whoever gave it the signal cap opens it (#586).

                  Send (Request_Signal);

               when Trellis_Workspaces.Sign_Out =>

                  --  The console ends the session signed in at it, which
                  --  locks the display on the sign-in page (#1715).

                  Send (Sign_Out_Signal);

               when Trellis_Workspaces.Text_Mode =>

                  --  The console moves back onto the screen, if it can
                  --  (#1715). Without a signal cap, the key goes to the
                  --  focused window, as it did before.

                  if Text_Mode_Signal = Rose.Capabilities.Null_Capability
                  then
                     Taken := False;
                  else
                     Send (Text_Mode_Signal);
                  end if;

               when Trellis_Workspaces.Close =>

                  --  The client of the surface that has the keys, a tile
                  --  or a toolbar surface, is asked to release it; the
                  --  window stays until it does.

                  if Focused /= 0 then
                     Rose.Surface_Events.Add
                       (Windows (Focused).Queue,
                        Rose.Surface_Events.Close_Event);
                     Event_Queued (Focused);
                  end if;

               when Trellis_Workspaces.Reload =>

                  --  After the other actions: a reload makes a new
                  --  machine, and this one is the one that asked.

                  Again := True;

               when others =>
                  Trellis_Workspaces.Apply
                    (Spaces, Item, Trellis_Scripts.Layouts);
                  Changed := True;

                  --  The actions that move the focus give the keys back
                  --  from a toolbar surface to the shown workspace's
                  --  focused window. The others act on the workspace, and
                  --  leave the keys where they are (ADR 0058, section 3).

                  if Item.Kind in Trellis_Workspaces.Focus_Next
                                | Trellis_Workspaces.Focus_Previous
                                | Trellis_Workspaces.Focus_Master
                                | Trellis_Workspaces.View
                  then
                     Toolbar_Keys := 0;
                  end if;
            end case;
         end;
      end loop;

      if Again then
         Reload_Settings;
      elsif Changed then
         Lay_Out;
         Update_Focus;
      end if;
   end Take_Chord;

   -------------------------
   -- Toolbar_Display_Cap --
   -------------------------

   overriding function Toolbar_Display_Cap
     (Item : in out Display_Object)
      return Rose.Capabilities.Capability
   is (Display_Server.Cap_Of (Context, Item));

   ------------
   -- Unlock --
   ------------

   overriding procedure Unlock (Item : in out Lock_Object) is
      pragma Unreferenced (Item);
   begin
      if not Locked then
         return;
      end if;

      Locked := False;
      Lay_Out;
      Update_Focus;
   end Unlock;

   ------------------
   -- Update_Focus --
   ------------------

   procedure Update_Focus is
   begin
      for Position in Windows.Iterate loop
         declare
            Index : constant Window_Index := Window_Maps.Key (Position);
            W     : Window renames Windows (Position);
            Has   : constant Boolean :=
                      Root_Focused and then Key_Window = Index;
         begin
            if Has /= W.Has_Focus then
               W.Has_Focus := Has;
               Rose.Surface_Events.Add
                 (W.Queue, Rose.Surface_Events.Focus_Event,
                  (if Has then 1 else 0), 0);
               Event_Queued (Index);
            end if;
         end;
      end loop;
   end Update_Focus;

   ---------------
   -- Window_At --
   ---------------

   function Window_At (X, Y : Interfaces.Integer_32) return Object_Index is

      function Within
        (Value : Interfaces.Integer_32;
         First : Natural;
         Count : Natural)
         return Boolean
      is (Interfaces.Integer_64 (Value) >= Interfaces.Integer_64 (First)
          and then Interfaces.Integer_64 (Value)
            < Interfaces.Integer_64 (First) + Interfaces.Integer_64 (Count));

   begin
      for Position in Windows.Iterate loop
         declare
            Index : constant Window_Index := Window_Maps.Key (Position);
            W     : Window renames Windows (Position);
         begin
            if Shown (Index)
              and then Within (X, W.Area.X, W.Area.Width)
              and then Within (Y, W.Area.Y, W.Area.Height)
            then
               return Index;
            end if;
         end;
      end loop;
      return 0;
   end Window_At;

   ------------------
   -- Window_Count --
   ------------------

   function Window_Count return Natural is
   begin
      return Natural (Windows.Length);
   end Window_Count;

   ---------------
   -- Window_Of --
   ---------------

   function Window_Of (Index : Object_Index) return Window_Index is
   begin
      if Index = 0 then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "not a surface of trellis";
      end if;
      return Index;
   end Window_Of;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      procedure Add
        (Name : String;
         Cap  : Rose.Capabilities.Capability);
      --  Name Cap, if it is a cap.

      ---------
      -- Add --
      ---------

      procedure Add
        (Name : String;
         Cap  : Rose.Capabilities.Capability)
      is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Named.Add (Name, Cap);
         end if;
      end Add;

   begin

      --  The new version can't know what is under the cursor, so the
      --  cursor comes off the root first. Whichever version goes on draws
      --  it again on the next damage or pointer event.

      if Cursor_Shown then
         declare
            Area : constant Trellis_Layout.Rectangle := Cursor_Area;
         begin
            Hide_Cursor;
            Damage_Root (Area);
         end;
      end if;

      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Display_Server.Identifier_Of (Context, The_Display'Access));

      Rose.Words.Word_32'Write (Stream, Rose.Words.Word_32 (Windows.Length));

      for Position in Windows.Iterate loop
         declare
            Index  : constant Window_Index := Window_Maps.Key (Position);
            W      : Window renames Windows (Position);
            Prefix : constant String := Cap_Prefix (Index);
         begin
            Rose.Words.Word_32'Write (Stream, Rose.Words.Word_32 (Index));
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Surface_Server.Identifier_Of
                 (Context, Surfaces (Index)'Access));
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Reader_Server.Identifier_Of
                 (Context, Readers (Index)'Access));
            Trellis_Layout.Rectangle'Write (Stream, W.Area);
            Boolean'Write (Stream, W.Resized);
            Rose.Interfaces.Screens.Surface.Cursor_Shape'Write
              (Stream, W.Cursor);
            Boolean'Write (Stream, W.Chosen);
            Boolean'Write (Stream, W.Has_Focus);
            Boolean'Write (Stream, W.Visible);
            Rose.Surface_Events.Event_Queue'Write (Stream, W.Queue);
            Add (Prefix & "Region", W.Current.Region);
            Add (Prefix & "Access", W.Current.Region_Access);
            Add (Prefix & "Old_Region", W.Old.Region);
            Add (Prefix & "Old_Access", W.Old.Region_Access);
            Add (Prefix & "Signal", W.Signal);
         end;
      end loop;

      Boolean'Write (Stream, Draws_Cursor);
      Interfaces.Integer_32'Write (Stream, Pointer_X);
      Interfaces.Integer_32'Write (Stream, Pointer_Y);
      Rose.Words.Word_32'Write (Stream, Pointer_Buttons);
      Object_Index'Write (Stream, Grab);
      Object_Index'Write (Stream, Trellis_Workspaces.Focused (Spaces));
      Boolean'Write (Stream, Root_Focused);
      Trellis_Workspaces.Write_Display (Stream, Spaces);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Lock_Server.Identifier_Of (Context, The_Lock'Access));
      Object_Index'Write (Stream, Lock_Window);
      Boolean'Write (Stream, Locked);
      Rose.Words.Word'Write (Stream, Lock_Width);
      Rose.Words.Word'Write (Stream, Lock_Height);
      Trellis_Toolbar.Write_Toolbar (Stream, Bar);
      Object_Index'Write (Stream, Toolbar_Keys);

      Add ("Buffers", Buffers);
      Add ("Root_Events", Root_Events_Cap);
      Add ("Requests", Request_Signal);
      Add ("Sign_Out", Sign_Out_Signal);
      Add ("Text_Mode", Text_Mode_Signal);
   end Write_State;

end Trellis_Server;
