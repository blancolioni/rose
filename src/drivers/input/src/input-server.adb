with Interfaces;

with Rose.Server;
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

   Context        : Rose.Server.Server_Context;
   The_Controller : aliased Controller_Object;
   The_Sources    : aliased Source_Listener;

   Have_Listener : Boolean := False;
   Listener      : Rose.Interfaces.Devices.Event_Listener.Client
     .Event_Listener_Client;
   --  The first listener, which gets every key. A second would see every
   --  key typed, so there is none. A user-target client first invokes
   --  its cap on its first call, at the first key, so opening it in
   --  Add_Listener does not call the listener, which is waiting for the
   --  reply to Add_Listener.

   Have_Pointer_Listener : Boolean := False;
   Pointer_Listener      : Rose.Interfaces.Devices.Pointer_Listener.Client
     .Pointer_Listener_Client;
   --  The same for the mouse.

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
         Rose.Interfaces.Devices.Event_Listener.Client.Open
           (Server.Listener, Listener.Event_Listener_Cap);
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
         Rose.Interfaces.Devices.Pointer_Listener.Client.Open
           (Server.Pointer_Listener, Listener.Pointer_Listener_Cap);
         Have_Pointer_Listener := True;
      end if;
   end Add_Pointer_Listener;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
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

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Input.Server;
