with System.Storage_Elements;

with Interfaces;

with Rose.Drawing;
with Rose.Invocation;
with Rose.Objects;
with Rose.Server;
with Rose.Shared_Regions;
with Rose.Surface_Events;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;
with Rose.Words;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Screens.Display.Server;
with Rose.Interfaces.Screens.Surface.Client;
with Rose.Interfaces.Screens.Surface.Server;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Region;
with Rose.Interfaces.Storage.Region.Client;
with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Storage.Region_Access.Client;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Server;

with Trellis_Layout;

package body Trellis_Server is

   use Rose.Words;
   use type System.Address;
   use type Rose.Capabilities.Capability;

   package Display_Server renames Rose.Interfaces.Screens.Display.Server;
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

   Windows_Allowed : constant := 2;
   --  Windows that can exist at once: one, which has the whole root, or
   --  two, side by side, until #585 tiles more.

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
     Rose.Interfaces.Screens.Display.Server.Display_Interface
     with null record;

   overriding function Create_Surface
     (Item   : in out Display_Object;
      Width  : Rose.Words.Word;
      Height : Rose.Words.Word)
      return Rose.Interfaces.Screens.Surface.Surface_Object'Class;

   overriding function Display_Cap
     (Item : in out Display_Object)
      return Rose.Capabilities.Capability;

   overriding function Surface_Count
     (Item : in out Display_Object)
      return Rose.Words.Word;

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
         Used          : Boolean := False;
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
         --  The shape it asked for, which is drawn from #589.
      end record;

   Context     : aliased Rose.Server.Server_Context;
   The_Display : aliased Display_Object;
   Windows     : array (Window_Index) of Window;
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

   Service_Cap : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   --  The cap set server's Constructor, for Rose.Replacement.

   Taken_Over  : Boolean := False;
   Display_Id  : Rose.Objects.Capability_Identifier := 0;
   Surface_Ids : array (Window_Index) of Rose.Objects.Capability_Identifier :=
                   (others => 0);
   Reader_Ids  : array (Window_Index) of Rose.Objects.Capability_Identifier :=
                   (others => 0);
   --  The identifiers of the objects in the version that this one took
   --  over from, if it did.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of trellis's part of the state (ADR 0032):
   --
   --    the Display's identifier
   --    for each window, whether it is used, and for each that is:
   --      the identifiers of its surface and of its events
   --      its area, its Resized flag, its cursor, and its queue of events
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
   Root_Width    : Natural := 0;
   Root_Height   : Natural := 0;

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

   procedure Damage_Root (Area : Trellis_Layout.Rectangle);
   --  Tell the root that Area of its buffer has changed.

   procedure Draw_Background (Area : Trellis_Layout.Rectangle);
   --  Draw the weave over Area of the root.

   procedure Event_Queued (Index : Window_Index);
   --  Give a waiting Read of window Index's events the event, and signal
   --  its client.

   procedure On_Root_Events;
   --  The root has signalled: read its events until there are none.

   procedure Free (Item : in out Buffer);
   --  Unmap and release Item, if it is a buffer.

   function New_Buffer (Area : Trellis_Layout.Rectangle) return Buffer;
   --  Reserve a buffer the size of Area from trellis's own bank, and map
   --  it.

   procedure Lay_Out;
   --  Give each window its tile of the root. A window that moves or
   --  changes size gets a new buffer, and a Size event. Then draw the
   --  root again: the background, and the windows whose clients have
   --  their buffers.

   procedure Map_Buffer (Item : in out Buffer);
   --  Map Item, if it is a buffer.

   procedure Map_Root;
   --  Read the root's size, and map its buffer.

   function Window_Count return Natural;

   function Window_Of (Index : Object_Index) return Window_Index;
   --  Index, which a call names through a surface or its events. A spare
   --  belongs to no window, and a call to one fails.

   ----------------
   -- Cap_Prefix --
   ----------------

   function Cap_Prefix (Index : Window_Index) return String is
      Image : constant String := Window_Index'Image (Index);
   begin
      return "Window." & Image (Image'First + 1 .. Image'Last) & ".";
   end Cap_Prefix;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Root            : in out
        Rose.Interfaces.Screens.Surface.Surface_Object'Class;
      Cap_Set_Service : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      if not Taken_Over then
         Service_Cap := Cap_Set_Service;
      end if;

      Rose.Interfaces.Screens.Surface.Client.Open
        (Trellis_Server.Root, Root.Surface_Cap);
      Map_Root;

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
         for Index in Window_Index loop
            if Windows (Index).Used then
               Map_Buffer (Windows (Index).Current);
               Map_Buffer (Windows (Index).Old);
               Surface_Server.Attach
                 (Context, Surfaces (Index)'Access, Surface_Ids (Index));
               Reader_Server.Attach
                 (Context, Readers (Index)'Access, Reader_Ids (Index));
            end if;
         end loop;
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
         Damage_Root ((0, 0, Root_Width, Root_Height));

         Display_Server.Publish (Context, The_Display'Access);
      end if;

      Surface_Server.Attach (Context, Spare_Surface'Access);
      Reader_Server.Attach (Context, Spare_Reader'Access);
      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Service_Cap);

      Served := The_Display.Display_Cap;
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
   begin
      if Window_Count >= Windows_Allowed then
         raise Rose.Interfaces.Objects.Invocation_Error
           with "no room for another surface";
      end if;

      for Index in Window_Index loop
         if not Windows (Index).Used then
            declare
               W : Window renames Windows (Index);
            begin

               --  The new window has no area yet, so Lay_Out gives it a
               --  buffer with no Size event, and moves the others.

               W := (Used   => True,
                     Area   => (others => 0),
                     Signal => Rose.Capabilities.Null_Capability,
                     Cursor => Rose.Interfaces.Screens.Surface.Arrow,
                     others => <>);
               Lay_Out;

               Surface_Server.Attach (Context, Surfaces (Index)'Access);
               Reader_Server.Attach (Context, Readers (Index)'Access);

               return Rose.Interfaces.Screens.Surface.Client.From_Cap
                 (Surfaces (Index).Surface_Cap);
            end;
         end if;
      end loop;

      raise Rose.Interfaces.Objects.Invocation_Error
        with "no room for another surface";
   end Create_Surface;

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
      W    : Window renames Windows (Window_Of (Item.Index));
      Part : constant Trellis_Layout.Rectangle :=
               Trellis_Layout.Clip
                 (X, Y, Width, Height, W.Area.Width, W.Area.Height);
   begin
      if not W.Used or else W.Resized or else Trellis_Layout.Is_Empty (Part)
      then
         return;
      end if;

      Rose.Drawing.Copy
        (Source => Rose.Drawing.To_Bitmap
                     (W.Current.Address, W.Area.Width, W.Area.Height),
         Area   => (Part.X, Part.Y, Part.Width, Part.Height),
         Target => Root_Bitmap,
         X      => W.Area.X + Part.X,
         Y      => W.Area.Y + Part.Y);
      Damage_Root (Trellis_Layout.Offset (Part, W.Area.X, W.Area.Y));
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
   is (Rose.Interfaces.Screens.Display.Server.Cap_Of (Context, Item));

   ---------------------
   -- Draw_Background --
   ---------------------

   procedure Draw_Background (Area : Trellis_Layout.Rectangle) is
      Pixels : array (0 .. Root_Width * Root_Height - 1)
        of Rose.Drawing.Pixel
        with Import, Address => Root_Address;
   begin
      for Y in Area.Y .. Area.Y + Area.Height - 1 loop
         for X in Area.X .. Area.X + Area.Width - 1 loop
            Pixels (Y * Root_Width + X) :=
              (if Trellis_Layout.Is_Weave (X, Y) then Black else White);
         end loop;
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

   ----------
   -- Free --
   ----------

   procedure Free (Item : in out Buffer) is
   begin
      if Item.Address /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Item.Address);
      end if;

      if Item.Region /= Rose.Capabilities.Null_Capability then
         declare
            Region : Rose.Interfaces.Storage.Region.Client.Region_Client :=
                       Rose.Interfaces.Storage.Region.Client.From_Cap
                         (Item.Region);
         begin
            Region.Release;
         end;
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
      pragma Unreferenced (Item);
   begin
      --  The pointer is routed from #589. Until then, it is over no
      --  surface.

      Over := False;
      X := 0;
      Y := 0;
      Buttons := 0;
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

   -------------
   -- Lay_Out --
   -------------

   procedure Lay_Out is
      Count    : constant Natural := Window_Count;
      Position : Natural := 0;
      Fresh    : array (Window_Index) of Boolean := (others => False);
      --  The windows that are new, whose buffers have nothing in them.
   begin
      for Index in Window_Index loop
         declare
            W : Window renames Windows (Index);
         begin
            if W.Used then
               Position := Position + 1;
               declare
                  Area : constant Trellis_Layout.Rectangle :=
                           Trellis_Layout.Tile
                             (Count, Position, Root_Width, Root_Height);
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
      --  buffer. A window that is waiting for its client shows the
      --  background, as does a new one until its first damage.

      Draw_Background ((0, 0, Root_Width, Root_Height));
      for Index in Window_Index loop
         declare
            W : Window renames Windows (Index);
         begin
            if W.Used and then not W.Resized and then not Fresh (Index) then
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
      Damage_Root ((0, 0, Root_Width, Root_Height));
   end Lay_Out;

   ----------------
   -- Map_Buffer --
   ----------------

   procedure Map_Buffer (Item : in out Buffer) is
   begin
      if Item.Region_Access /= Rose.Capabilities.Null_Capability then
         declare
            Region : Rose.Interfaces.Storage.Region_Access.Client
              .Region_Access_Client :=
                Rose.Interfaces.Storage.Region_Access.Client.From_Cap
                  (Item.Region_Access);
         begin
            Item.Address := Rose.Shared_Regions.Map (Region);
         end;
      end if;
   end Map_Buffer;

   --------------
   -- Map_Root --
   --------------

   procedure Map_Root is
      Width, Height : Word;
   begin
      if Root_Address /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Root_Address);
         Root_Address := System.Null_Address;
      end if;

      Root.Get_Size (Width, Height);
      Root_Width := Natural (Width);
      Root_Height := Natural (Height);

      declare
         Region : Rose.Interfaces.Storage.Region_Access
           .Region_Access_Object'Class := Root.Get_Buffer;
      begin
         Root_Address := Rose.Shared_Regions.Map (Region);
      end;
   end Map_Root;

   ----------------
   -- New_Buffer --
   ----------------

   function New_Buffer (Area : Trellis_Layout.Rectangle) return Buffer is
      Bank   : Rose.Interfaces.Storage.Bank.Client.Bank_Client :=
                 Rose.Interfaces.Storage.Bank.Client.From_Cap (Buffers);
      Region : Rose.Interfaces.Storage.Region.Region_Object'Class :=
                 Bank.Reserve_Storage
                   (Word_64'Max
                      (Word_64 (Area.Width) * Word_64 (Area.Height) * 4,
                       4));
   begin
      return (Region        => Region.Region_Cap,
              Region_Access => Region.Region_Access_Cap,
              Address       => Rose.Shared_Regions.Map (Region));
   end New_Buffer;

   ------------
   -- Notify --
   ------------

   overriding procedure Notify
     (Item   : in out Window_Surface;
      Signal : Rose.Capabilities.Capability)
   is
   begin
      Windows (Window_Of (Item.Index)).Signal := Signal;
   end Notify;

   --------------------
   -- On_Root_Events --
   --------------------

   procedure On_Root_Events is
      use Ada.Streams;
      use Rose.Surface_Events;
      Buffer  : Stream_Element_Array (1 .. 16 * Event_Bytes);
      Last    : Stream_Element_Offset;
      Resized : Boolean := False;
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

                  --  Keys go to the first window until #584 brings
                  --  focus. The pointer and the wheel are routed from
                  --  #589; until then, they and any kind this version
                  --  doesn't know are dropped.

                  if Kind = Key_Event then
                     for Index in Window_Index loop
                        if Windows (Index).Used then
                           Add (Windows (Index).Queue, Kind,
                                Word_At (Buffer, Start + 4),
                                Word_At (Buffer, Start + 8),
                                Word_At (Buffer, Start + 12));
                           Event_Queued (Index);
                           exit;
                        end if;
                     end loop;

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

      if Resized then
         Map_Root;
         Lay_Out;
      end if;
   end On_Root_Events;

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
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "trellis: unknown format";
      end if;

      --  A saved state names no caps, and its buffers can't be restored:
      --  trellis only takes over from a running version.

      Buffers := Named.Cap ("Buffers");
      Root_Events_Cap := Named.Cap ("Root_Events");
      if Buffers = Rose.Capabilities.Null_Capability
        or else Root_Events_Cap = Rose.Capabilities.Null_Capability
      then
         raise Rose.Replacement.Bad_State
           with "trellis: no buffers to take over";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Display_Id);

      for Index in Window_Index loop
         declare
            W      : Window renames Windows (Index);
            Prefix : constant String := Cap_Prefix (Index);
         begin
            Boolean'Read (Stream, W.Used);
            if W.Used then
               Rose.Objects.Capability_Identifier'Read
                 (Stream, Surface_Ids (Index));
               Rose.Objects.Capability_Identifier'Read
                 (Stream, Reader_Ids (Index));
               Trellis_Layout.Rectangle'Read (Stream, W.Area);
               Boolean'Read (Stream, W.Resized);
               Rose.Interfaces.Screens.Surface.Cursor_Shape'Read
                 (Stream, W.Cursor);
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
            end if;
         end;
      end loop;

      Rose.Interfaces.Streams.Reader.Client.Open
        (Root_Events, Root_Events_Cap);
      Taken_Over := True;
   end Read_State;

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
      W : Window renames Windows (Window_Of (Item.Index));
   begin
      if not W.Used then
         return;
      end if;

      --  The generated handler detaches the surface. Its events go with
      --  it, and the other windows take its place.

      Reader_Server.Detach (Context, Readers (Window_Of (Item.Index))'Access);
      Free (W.Current);
      Free (W.Old);
      W := (others => <>);
      Lay_Out;
   end Release;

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

   ----------------
   -- Set_Cursor --
   ----------------

   overriding procedure Set_Cursor
     (Item  : in out Window_Surface;
      Shape : Rose.Interfaces.Screens.Surface.Cursor_Shape)
   is
   begin
      Windows (Window_Of (Item.Index)).Cursor := Shape;
   end Set_Cursor;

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

   ------------------
   -- Window_Count --
   ------------------

   function Window_Count return Natural is
      Count : Natural := 0;
   begin
      for W of Windows loop
         if W.Used then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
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
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, Display_Server.Identifier_Of (Context, The_Display'Access));

      for Index in Window_Index loop
         declare
            W      : Window renames Windows (Index);
            Prefix : constant String := Cap_Prefix (Index);
         begin
            Boolean'Write (Stream, W.Used);
            if W.Used then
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
               Rose.Surface_Events.Event_Queue'Write (Stream, W.Queue);
               Add (Prefix & "Region", W.Current.Region);
               Add (Prefix & "Access", W.Current.Region_Access);
               Add (Prefix & "Old_Region", W.Old.Region);
               Add (Prefix & "Old_Access", W.Old.Region_Access);
               Add (Prefix & "Signal", W.Signal);
            end if;
         end;
      end loop;

      Add ("Buffers", Buffers);
      Add ("Root_Events", Root_Events_Cap);
   end Write_State;

end Trellis_Server;
