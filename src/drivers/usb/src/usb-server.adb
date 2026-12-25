with Ada.Text_IO;

with Rose.Invocation;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Usb_Controller.Client;
with Rose.Interfaces.Devices.Usb_Device;
with Rose.Interfaces.Devices.Usb_Device.Client;
with Rose.Interfaces.Devices.Usb_Offers;
with Rose.Interfaces.Devices.Usb_Offers.Client;
with Rose.Interfaces.Devices.Usb_Offers.Server;
with Rose.Interfaces.Devices.Usb_Registry.Server;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;

with Rose.USB.Matching;

package body USB.Server is

   use Rose.USB.Matching;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;

   package Controller_Client renames
     Rose.Interfaces.Devices.Usb_Controller.Client;
   package Device_Client renames Rose.Interfaces.Devices.Usb_Device.Client;
   package Offers_Client renames Rose.Interfaces.Devices.Usb_Offers.Client;
   package Offers_Server renames Rose.Interfaces.Devices.Usb_Offers.Server;
   package Registry_Server renames
     Rose.Interfaces.Devices.Usb_Registry.Server;

   --  One object serves the registry, one for each handler serves its
   --  offers, and one is Restorable.

   type Registry_Object is
     new Registry_Server.Usb_Registry_Interface with null record;

   overriding function Usb_Registry_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability;

   overriding function Add_Controller
     (Item       : in out Registry_Object;
      Controller : in out
        Rose.Interfaces.Devices.Usb_Controller.Usb_Controller_Object'Class)
      return Rose.Capabilities.Capability;

   overriding function Add_Class_Handler
     (Item     : in out Registry_Object;
      Signal   : Rose.Capabilities.Capability;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class;

   overriding function Add_Product_Handler
     (Item    : in out Registry_Object;
      Signal  : Rose.Capabilities.Capability;
      Vendor  : Natural;
      Product : Natural)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class;

   type Offers_Object is
     new Offers_Server.Usb_Offers_Interface with
      record
         Index : Handler_Count := No_Handler;
      end record;

   overriding function Usb_Offers_Cap
     (Item : in out Offers_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Next_Event
     (Item     : in out Offers_Object;
      Kind     : out Natural;
      Key      : out Rose.Words.Word_32;
      Class    : out Natural;
      Subclass : out Natural;
      Protocol : out Natural;
      Vendor   : out Natural;
      Product  : out Natural);

   overriding function Get_Device
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32)
      return Rose.Interfaces.Devices.Usb_Device.Usb_Device_Object'Class;

   overriding procedure Take
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32);

   overriding procedure Decline
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32);

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restorable_Object);

   Max_Controllers : constant := 8;
   --  usb-uhci, usb-ohci and usb-ehci, and room for more

   type Controller_Count is range 0 .. Max_Controllers;
   subtype Controller_Index is Controller_Count range 1 .. Max_Controllers;

   type Controller_Array is
     array (Controller_Index) of Controller_Client.Usb_Controller_Client;
   type Offers_Array is array (Handler_Index) of aliased Offers_Object;
   type Handler_Signal_Array is
     array (Handler_Index) of Rose.Capabilities.Capability;

   Max_Gone : constant := 16;
   type Gone_Keys is array (1 .. Max_Gone) of Rose.Words.Word_32;

   type Gone_Queue is
      record
         Keys  : Gone_Keys := (others => 0);
         First : Positive := 1;
         Count : Natural := 0;
      end record;
   --  The offer keys of the interfaces that a handler knew of that have
   --  gone, oldest first

   type Gone_Array is array (Handler_Index) of Gone_Queue;
   type Device_Array is
     array (Interface_Index) of Rose.Capabilities.Capability;

   Context        : aliased Rose.Server.Server_Context;
   The_Registry   : aliased Registry_Object;
   The_Restorable : aliased Restorable_Object;

   Table : Registry;
   --  The handlers and the interfaces, which Rose.USB.Matching matches

   Controllers      : Controller_Array;
   Controller_Total : Controller_Count := 0;

   Offers  : Offers_Array;
   Signals : Handler_Signal_Array :=
               (others => Rose.Capabilities.Null_Capability);
   Gone_Queues : Gone_Array;
   --  Each handler's offers, the signal cap it was registered with, and
   --  the interfaces it knew of that have gone

   Devices : Device_Array := (others => Rose.Capabilities.Null_Capability);
   --  The USB_Device cap of the interface in each slot of the table

   Changed_Bit : constant := 8;
   --  The signal that the controllers raise when they have changes

   Work_Bit    : constant := 9;
   --  The signal that usb raises itself, from Add_Controller and when it
   --  is restored: it takes the controllers' changes when the signal
   --  comes, once the call has returned

   Work_Signal : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;

   Has_Console : Boolean := False;

   function Add_Handler
     (Signal : Rose.Capabilities.Capability;
      Match  : Rule;
      What   : String)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class;
   --  Register a handler for Match, which What describes on the console,
   --  with Signal, and return its offers. Raise Constraint_Error if the
   --  table of handlers is full, which fails the call, and deletes the
   --  cap it gave.

   function Find_Offer
     (Handler : Handler_Index;
      Key     : Rose.Words.Word_32)
      return Interface_Index;
   --  The interface whose offer key is Key. Raise Constraint_Error, which
   --  fails the call, if there is none.

   function Image (N : Natural) return String;
   --  N without a leading space

   function Image (Value : Rose.Words.Word_32) return String;

   procedure Make_Offers;
   --  Offer each interface that no handler holds or has on offer to the
   --  next handler that matches it, and signal the handler, until there
   --  is no offer to make

   procedure On_Signal;
   --  Take the controllers' changes, and make the offers that they call
   --  for

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Pull_Changes;
   --  Take every controller's changes: keep each interface added, to be
   --  offered, and forget each one removed, signalling the handler that
   --  knew of it

   function Where (Slot : Interface_Index) return String;
   --  "usb: controller C interface K", for the interface in Slot

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, if there is one, and
   --  flush it

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability);
   --  Invoke the signal cap Signal, which never waits

   function Value_Image (Value : Natural) return String;
   --  A value of a rule, for the console: "any" for Any

   -----------------------
   -- Add_Class_Handler --
   -----------------------

   overriding function Add_Class_Handler
     (Item     : in out Registry_Object;
      Signal   : Rose.Capabilities.Capability;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Add_Handler
        (Signal,
         Rule'(Kind     => By_Class,
               Class    => Match_Value (Class),
               Subclass => Match_Value (Subclass),
               Protocol => Match_Value (Protocol),
               others   => <>),
         "class " & Value_Image (Class)
         & " subclass " & Value_Image (Subclass)
         & " protocol " & Value_Image (Protocol));
   end Add_Class_Handler;

   --------------------
   -- Add_Controller --
   --------------------

   overriding function Add_Controller
     (Item       : in out Registry_Object;
      Controller : in out
        Rose.Interfaces.Devices.Usb_Controller.Usb_Controller_Object'Class)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Item);
   begin
      if Controller_Total = Max_Controllers then
         raise Constraint_Error with "usb: too many controllers";
      end if;

      --  The controller is waiting for this call, so it isn't called
      --  until the work signal comes: Open only keeps the cap.

      Controller_Total := Controller_Total + 1;
      Controller_Client.Open
        (Controllers (Controller_Total), Controller.Usb_Controller_Cap);
      Put_Line ("usb: controller " & Image (Natural (Controller_Total))
                & " added");
      Raise_Signal (Work_Signal);
      return Rose.System_Calls.Create_Signal_Cap (Changed_Bit);
   end Add_Controller;

   -----------------
   -- Add_Handler --
   -----------------

   function Add_Handler
     (Signal : Rose.Capabilities.Capability;
      Match  : Rule;
      What   : String)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
   is
      Index : Handler_Count;
   begin
      Add_Handler (Table, Match, Index);
      if Index = No_Handler then
         raise Constraint_Error with "usb: too many handlers";
      end if;

      Signals (Index) := Signal;
      Offers (Index).Index := Index;
      Offers_Server.Attach (Context, Offers (Index)'Access);
      Put_Line ("usb: handler " & Image (Natural (Index)) & ": " & What);

      --  Making the offers only signals: the handler's process is
      --  waiting for this call, and takes them once it has returned.

      Make_Offers;
      return Offers_Client.From_Cap
        (Offers_Server.Cap_Of (Context, Offers (Index)));
   end Add_Handler;

   -------------------------
   -- Add_Product_Handler --
   -------------------------

   overriding function Add_Product_Handler
     (Item    : in out Registry_Object;
      Signal  : Rose.Capabilities.Capability;
      Vendor  : Natural;
      Product : Natural)
      return Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      return Add_Handler
        (Signal,
         Rule'(Kind    => By_Product,
               Vendor  => Match_Value (Vendor),
               Product => Match_Value (Product),
               others  => <>),
         "vendor " & Value_Image (Vendor)
         & " product " & Value_Image (Product));
   end Add_Product_Handler;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
      Has_Console := Open_Console;

      Work_Signal := Rose.System_Calls.Create_Signal_Cap (Work_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Changed_Bit, On_Signal'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Work_Bit, On_Signal'Access);

      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);
      Registry_Server.Publish (Context, The_Registry'Access);
   end Create_Server;

   -------------
   -- Decline --
   -------------

   overriding procedure Decline
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32)
   is
      Slot : constant Interface_Index := Find_Offer (Item.Index, Key);
      Done : Boolean;
   begin
      Rose.USB.Matching.Decline (Table, Slot, Item.Index, Done);
      if not Done then
         raise Constraint_Error with "usb: not on offer to the handler";
      end if;
      Put_Line (Where (Slot) & ": handler " & Image (Natural (Item.Index))
                & " declined it");
      Make_Offers;
   end Decline;

   ----------------
   -- Find_Offer --
   ----------------

   function Find_Offer
     (Handler : Handler_Index;
      Key     : Rose.Words.Word_32)
      return Interface_Index
   is
      pragma Unreferenced (Handler);
      Slot : constant Interface_Count :=
               Rose.USB.Matching.Find_Offer (Table, Key);
   begin
      if Slot = No_Interface then
         raise Constraint_Error with "usb: no such interface";
      end if;
      return Slot;
   end Find_Offer;

   ----------------
   -- Get_Device --
   ----------------

   overriding function Get_Device
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32)
      return Rose.Interfaces.Devices.Usb_Device.Usb_Device_Object'Class
   is
      Slot : constant Interface_Index := Find_Offer (Item.Index, Key);
   begin
      if Holder (Table, Slot) /= Item.Index
        and then Pending_With (Table, Slot) /= Item.Index
      then
         raise Constraint_Error with "usb: not the handler's interface";
      end if;
      return Device_Client.From_Cap (Devices (Slot));
   end Get_Device;

   -----------
   -- Image --
   -----------

   function Image (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   -----------
   -- Image --
   -----------

   function Image (Value : Rose.Words.Word_32) return String is
      S : constant String := Rose.Words.Word_32'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   -----------------
   -- Make_Offers --
   -----------------

   procedure Make_Offers is
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      loop
         Assign (Table, Slot, Handler);
         exit when Slot = No_Interface;
         Put_Line (Where (Slot) & ": offered to handler "
                   & Image (Natural (Handler)));
         Raise_Signal (Signals (Handler));
      end loop;
   end Make_Offers;

   ----------------
   -- Next_Event --
   ----------------

   overriding procedure Next_Event
     (Item     : in out Offers_Object;
      Kind     : out Natural;
      Key      : out Rose.Words.Word_32;
      Class    : out Natural;
      Subclass : out Natural;
      Protocol : out Natural;
      Vendor   : out Natural;
      Product  : out Natural)
   is
      use Rose.Interfaces.Devices.Usb_Offers;
      Queue : Gone_Queue renames Gone_Queues (Item.Index);
      Slot  : Interface_Count;
   begin
      Kind := No_Event;
      Key := 0;
      Class := 0;
      Subclass := 0;
      Protocol := 0;
      Vendor := 0;
      Product := 0;

      if Queue.Count > 0 then
         Kind := Gone;
         Key := Queue.Keys (Queue.First);
         Queue.First := Queue.First mod Max_Gone + 1;
         Queue.Count := Queue.Count - 1;
         return;
      end if;

      Next_Pending (Table, Item.Index, Slot);
      if Slot /= No_Interface then
         declare
            Id : constant Identity := Identity_Of (Table, Slot);
         begin
            Kind := Offered;
            Key := Offer_Key (Table, Slot);
            Class := Id.Class;
            Subclass := Id.Subclass;
            Protocol := Id.Protocol;
            Vendor := Id.Vendor;
            Product := Id.Product;
         end;
      end if;
   end Next_Event;

   ---------------
   -- On_Signal --
   ---------------

   procedure On_Signal is
   begin
      Pull_Changes;
      Make_Offers;
   end On_Signal;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Console_Writer_Cap,
                   Rose.Interfaces.Streams.Writer.Write_Endpoint);
      --  The console's Writer interface gives its Write cap
      --  by binding (#2206).
   begin
      if Write /= Rose.Capabilities.Null_Capability then
         Rose.Standard_Streams.Set (Standard_Output => Write);
         return True;
      else
         return False;
      end if;
   end Open_Console;

   ------------------
   -- Pull_Changes --
   ------------------

   procedure Pull_Changes is
      use Rose.Interfaces.Devices.Usb_Controller;

      procedure Take_Changes (Owner : Controller_Index);
      --  Take Owner's changes, until it has none, or a call to it fails

      ------------------
      -- Take_Changes --
      ------------------

      procedure Take_Changes (Owner : Controller_Index) is
         Where : constant String :=
                   "usb: controller " & Image (Natural (Owner))
                   & " interface ";
         Kind   : Natural;
         Key    : Rose.Words.Word_32;
         Id     : Identity;
         Slot   : Interface_Count;
         Holder : Handler_Count;
         Offer  : Rose.Words.Word_32;
      begin
         loop
            Controllers (Owner).Next_Change
              (Kind, Key, Id.Class, Id.Subclass, Id.Protocol,
               Id.Vendor, Id.Product);
            exit when Kind = No_Change;

            if Kind = Added then
               Add_Interface (Table, Natural (Owner), Key, Id, Slot);
               if Slot = No_Interface then
                  Put_Line (Where & Image (Key) & ": not kept");
               else
                  begin
                     declare
                        Device : Rose.Interfaces.Devices.Usb_Device
                          .Usb_Device_Object'Class :=
                            Controllers (Owner).Get_Device (Key);
                     begin
                        Devices (Slot) := Device.Usb_Device_Cap;
                     end;
                     Put_Line
                       (Where & Image (Key) & ": class "
                        & Image (Id.Class)
                        & " subclass " & Image (Id.Subclass)
                        & " protocol " & Image (Id.Protocol));
                  exception
                     when Rose.Interfaces.Objects.Invocation_Error =>

                        --  It has gone already: its removal comes next.

                        Remove_Interface
                          (Table, Natural (Owner), Key, Slot, Holder);
                  end;
               end if;

            elsif Kind = Removed then
               Slot := Find (Table, Natural (Owner), Key);
               if Slot /= No_Interface then
                  Offer := Offer_Key (Table, Slot);
                  Remove_Interface
                    (Table, Natural (Owner), Key, Slot, Holder);
                  Rose.System_Calls.Delete_Cap (Devices (Slot));
                  Devices (Slot) := Rose.Capabilities.Null_Capability;
                  if Holder = No_Handler then
                     Put_Line (Where & Image (Key) & ": removed");
                  else
                     declare
                        Queue : Gone_Queue renames Gone_Queues (Holder);
                     begin
                        if Queue.Count = Max_Gone then
                           Queue.First := Queue.First mod Max_Gone + 1;
                           Queue.Count := Queue.Count - 1;
                        end if;
                        Queue.Keys
                          ((Queue.First - 1 + Queue.Count) mod Max_Gone
                           + 1) := Offer;
                        Queue.Count := Queue.Count + 1;
                     end;
                     Raise_Signal (Signals (Holder));
                     Put_Line (Where & Image (Key)
                               & ": removed, and handler "
                               & Image (Natural (Holder)) & " signalled");
                  end if;
               end if;
            end if;
         end loop;

      exception

         --  A controller that has gone gives no more changes.

         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end Take_Changes;

   begin
      for Owner in 1 .. Controller_Total loop
         Take_Changes (Owner);
      end loop;
   end Pull_Changes;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      if Has_Console then
         Ada.Text_IO.Put_Line (Text);
         Ada.Text_IO.Flush;
      end if;
   end Put_Line;

   ------------------
   -- Raise_Signal --
   ------------------

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Signal);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Raise_Signal;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin

      --  usb holds no hardware. A restore resets every device, so each
      --  controller reports each interface it had as removed, and each
      --  one it finds as added (ADR 0070, section 5); its signal may
      --  have been raised before the checkpoint and not received, so its
      --  changes are taken now.

      Raise_Signal (Work_Signal);
   end Restored;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------
   -- Take --
   ----------

   overriding procedure Take
     (Item : in out Offers_Object;
      Key  : Rose.Words.Word_32)
   is
      Slot : constant Interface_Index := Find_Offer (Item.Index, Key);
      Done : Boolean;
   begin
      Rose.USB.Matching.Take (Table, Slot, Item.Index, Done);
      if not Done then
         raise Constraint_Error with "usb: not on offer to the handler";
      end if;
      Put_Line (Where (Slot) & ": handler " & Image (Natural (Item.Index))
                & " took it");
   end Take;

   --------------------
   -- Usb_Offers_Cap --
   --------------------

   overriding function Usb_Offers_Cap
     (Item : in out Offers_Object)
      return Rose.Capabilities.Capability
   is (Offers_Server.Cap_Of (Context, Item));

   ----------------------
   -- Usb_Registry_Cap --
   ----------------------

   overriding function Usb_Registry_Cap
     (Item : in out Registry_Object)
      return Rose.Capabilities.Capability
   is (Registry_Server.Cap_Of (Context, Item));

   -----------------
   -- Value_Image --
   -----------------

   function Value_Image (Value : Natural) return String
   is (if Value = Any then "any" else Image (Value));

   -----------
   -- Where --
   -----------

   function Where (Slot : Interface_Index) return String
   is ("usb: controller " & Image (Owner_Of (Table, Slot))
       & " interface " & Image (Key_Of (Table, Slot)));

end USB.Server;
