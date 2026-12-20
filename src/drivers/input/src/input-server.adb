with Interfaces;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Event_Listener.Client;
with Rose.Interfaces.Devices.Event_Listener.Server;
with Rose.Interfaces.Devices.Input_Controller.Client;
with Rose.Interfaces.Devices.Input_Controller.Server;
with Rose.Interfaces.Devices.Pointer_Listener.Client;
with Rose.Interfaces.Devices.Pointer_Listener.Server;

package body Input.Server is

   --  One object is the Input_Controller that input serves, whose
   --  ancestors are the keyboard's Event_Source and the mouse's
   --  Pointer_Source. Another is the Event_Listener and the
   --  Pointer_Listener that input gives its sources, which passes on
   --  what they send.

   type Controller_Object is limited new
     Rose.Interfaces.Devices.Input_Controller.Server
       .Input_Controller_Interface
     with null record;

   overriding function Input_Controller_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability;

   overriding function Event_Source_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability;

   overriding function Pointer_Source_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Add_Listener
     (Item     : in out Controller_Object;
      Listener : in out
        Rose.Interfaces.Devices.Event_Listener.Event_Listener_Object'Class);

   overriding procedure Add_Pointer_Listener
     (Item     : in out Controller_Object;
      Listener : in out
        Rose.Interfaces.Devices.Pointer_Listener
          .Pointer_Listener_Object'Class);

   type Source_Listener is limited new
     Rose.Interfaces.Devices.Event_Listener.Server.Event_Listener_Interface
     and Rose.Interfaces.Devices.Pointer_Listener.Server
       .Pointer_Listener_Interface
     with null record;

   overriding function Event_Listener_Cap
     (Item : in out Source_Listener)
      return Rose.Capabilities.Capability;

   overriding procedure On_Event
     (Item : in out Source_Listener;
      Code : Rose.Words.Word);

   overriding function Pointer_Listener_Cap
     (Item : in out Source_Listener)
      return Rose.Capabilities.Capability;

   overriding procedure On_Pointer
     (Item    : in out Source_Listener;
      DX      : Interfaces.Integer_32;
      DY      : Interfaces.Integer_32;
      DZ      : Interfaces.Integer_32;
      Buttons : Rose.Words.Word);

   Context        : aliased Rose.Server.Server_Context;
   The_Controller : aliased Controller_Object;
   The_Sources    : aliased Source_Listener;

   Have_Listener : Boolean := False;
   Listener_Cap  : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Listener      : Rose.Interfaces.Devices.Event_Listener.Client
     .Event_Listener_Client;
   --  The first listener, which gets every key. A second would see every
   --  key typed, so there is none. A user-target client first invokes
   --  its cap on its first call, at the first key, so opening it in
   --  Add_Listener does not call the listener, which is waiting for the
   --  reply to Add_Listener.

   Have_Pointer_Listener : Boolean := False;
   Pointer_Held_Cap      : Rose.Capabilities.Capability :=
                             Rose.Capabilities.Null_Capability;
   Pointer_Listener      : Rose.Interfaces.Devices.Pointer_Listener.Client
     .Pointer_Listener_Client;
   --  The same for the mouse.

   Invocation_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  For the calls with buffers that the handover makes.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;
   --  Read_State has read the state of the version that this one takes
   --  over from: Create_Server attaches the objects with the identifiers
   --  below, which are the old version's.

   Controller_Id       : Rose.Objects.Capability_Identifier := 0;
   Event_Listener_Id   : Rose.Objects.Capability_Identifier := 0;
   Pointer_Listener_Id : Rose.Objects.Capability_Identifier := 0;

   Listener_Name         : constant String := "keyboard listener";
   Pointer_Listener_Name : constant String := "pointer listener";
   --  The listeners' caps, in the handover's named caps.

   ------------------
   -- Add_Listener --
   ------------------

   overriding procedure Add_Listener
     (Item     : in out Controller_Object;
      Listener : in out
        Rose.Interfaces.Devices.Event_Listener.Event_Listener_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      if not Have_Listener then
         Listener_Cap := Listener.Event_Listener_Cap;
         Rose.Interfaces.Devices.Event_Listener.Client.Open
           (Server.Listener, Listener_Cap);
         Have_Listener := True;
      end if;
   end Add_Listener;

   --------------------------
   -- Add_Pointer_Listener --
   --------------------------

   overriding procedure Add_Pointer_Listener
     (Item     : in out Controller_Object;
      Listener : in out
        Rose.Interfaces.Devices.Pointer_Listener
          .Pointer_Listener_Object'Class)
   is
      pragma Unreferenced (Item);
   begin
      if not Have_Pointer_Listener then
         Pointer_Held_Cap := Listener.Pointer_Listener_Cap;
         Rose.Interfaces.Devices.Pointer_Listener.Client.Open
           (Server.Pointer_Listener, Pointer_Held_Cap);
         Have_Pointer_Listener := True;
      end if;
   end Add_Pointer_Listener;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Controller      : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command's only role is Cap_Set_Service: its own caps are
      --  install caps, in the slots that input.driver and the install
      --  put them in, which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      if Taken_Over then

         --  The source's caps name the listener, which keeps its
         --  identifiers, so the source sends to this version without
         --  being asked again.

         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Context, The_Sources'Access, Event_Listener_Id);
         Rose.Interfaces.Devices.Pointer_Listener.Server.Attach
           (Context, The_Sources'Access, Pointer_Listener_Id);
         Rose.Interfaces.Devices.Input_Controller.Server.Attach
           (Context, The_Controller'Access, Controller_Id);

      else
         Rose.Interfaces.Devices.Event_Listener.Server.Attach
           (Context, The_Sources'Access);
         Rose.Interfaces.Devices.Pointer_Listener.Server.Attach
           (Context, The_Sources'Access);
         Rose.Interfaces.Devices.Input_Controller.Server.Publish
           (Context, The_Controller'Access);

         --  The source only opens these caps here: it calls them at its
         --  first key or movement, by when input is serving them.

         declare
            use Rose.Interfaces.Devices.Input_Controller.Client;
            Source : Input_Controller_Client;
         begin
            Open (Source, Source_Cap);
            Add_Listener (Source, The_Sources);
            Add_Pointer_Listener (Source, The_Sources);
         end;
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Controller :=
        Rose.Interfaces.Devices.Input_Controller.Server.Cap_Of
          (Context, The_Controller);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   ------------------------
   -- Event_Listener_Cap --
   ------------------------

   overriding function Event_Listener_Cap
     (Item : in out Source_Listener)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Event_Listener.Server.Cap_Of
         (Context, Item));

   ----------------------
   -- Event_Source_Cap --
   ----------------------

   overriding function Event_Source_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Input_Controller.Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Devices.Input_Controller.Event_Source_Interface));

   --------------------------
   -- Input_Controller_Cap --
   --------------------------

   overriding function Input_Controller_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Input_Controller.Server.Cap_Of
         (Context, Item));

   --------------
   -- On_Event --
   --------------

   overriding procedure On_Event
     (Item : in out Source_Listener;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin

      --  A key and its modifiers in one word (Rose.Keys.Pack), which the
      --  source's layout made (#1777). A key that comes before there is
      --  a listener is dropped, as ps2 dropped it.

      if Have_Listener then
         Listener.On_Event (Code);
      end if;
   end On_Event;

   ----------------
   -- On_Pointer --
   ----------------

   overriding procedure On_Pointer
     (Item    : in out Source_Listener;
      DX      : Interfaces.Integer_32;
      DY      : Interfaces.Integer_32;
      DZ      : Interfaces.Integer_32;
      Buttons : Rose.Words.Word)
   is
      pragma Unreferenced (Item);
   begin
      if Have_Pointer_Listener then
         Pointer_Listener.On_Pointer (DX, DY, DZ, Buttons);
      end if;
   end On_Pointer;

   --------------------------
   -- Pointer_Listener_Cap --
   --------------------------

   overriding function Pointer_Listener_Cap
     (Item : in out Source_Listener)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Pointer_Listener.Server.Cap_Of
         (Context, Item));

   ------------------------
   -- Pointer_Source_Cap --
   ------------------------

   overriding function Pointer_Source_Cap
     (Item : in out Controller_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Input_Controller.Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Devices.Input_Controller.Pointer_Source_Interface));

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
         raise Rose.Replacement.Bad_State with "input: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Controller_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Event_Listener_Id);
      Rose.Objects.Capability_Identifier'Read
        (Stream, Pointer_Listener_Id);

      Listener_Cap := Named.Cap (Listener_Name);
      if Listener_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Devices.Event_Listener.Client.Open
           (Listener, Listener_Cap);
         Have_Listener := True;
      end if;

      Pointer_Held_Cap := Named.Cap (Pointer_Listener_Name);
      if Pointer_Held_Cap /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Devices.Pointer_Listener.Client.Open
           (Pointer_Listener, Pointer_Held_Cap);
         Have_Pointer_Listener := True;
      end if;

      Taken_Over := True;
   end Read_State;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Input_Controller.Server.Identifier_Of
           (Context, The_Controller'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Event_Listener.Server.Identifier_Of
           (Context, The_Sources'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Rose.Interfaces.Devices.Pointer_Listener.Server.Identifier_Of
           (Context, The_Sources'Access));

      if Have_Listener then
         Named.Add (Listener_Name, Listener_Cap);
      end if;

      if Have_Pointer_Listener then
         Named.Add (Pointer_Listener_Name, Pointer_Held_Cap);
      end if;
   end Write_State;

end Input.Server;
