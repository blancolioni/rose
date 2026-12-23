with Rose.Words;

package Rose.USB.Matching is

   --  usb's table of handlers and interfaces, and the matching of the two
   --  (ADR 0070, section 3, #2012). It does no I/O, so that "make
   --  test-usb-matching" tests it on the host: usb keeps the caps of the
   --  controllers, the handlers' signals and the interfaces by the slots
   --  that this table gives out.
   --
   --  Handlers are kept in the order they registered. An interface is
   --  offered to the handlers that match it, in that order, one at a
   --  time, until one takes it. An offer is left with its handler until
   --  the handler takes it or declines it: only a decline moves it on to
   --  the next handler that matches. One that no handler takes is kept,
   --  and offered to each handler that matches it when it registers.
   --  usb makes no call to make an offer: the handler is signalled, and
   --  takes its offers itself (Devices.USB_Offers).

   pragma Pure (Rose.USB.Matching);

   Any : constant := 65_536;
   --  Matches any value (Devices.USB_Registry.Any)

   type Match_Value is range 0 .. Any;

   type Rule_Kind is (By_Class, By_Product);

   type Rule is
      record
         Kind     : Rule_Kind := By_Class;
         Class    : Match_Value := Any;
         Subclass : Match_Value := Any;
         Protocol : Match_Value := Any;
         --  For By_Class
         Vendor   : Match_Value := Any;
         Product  : Match_Value := Any;
         --  For By_Product
      end record;
   --  What a handler takes

   type Identity is
      record
         Class    : Natural := 0;
         Subclass : Natural := 0;
         Protocol : Natural := 0;
         Vendor   : Natural := 0;
         Product  : Natural := 0;
      end record;
   --  What an interface is: its own class, subclass and protocol, and its
   --  device's vendor and product ids

   function Matches (Item : Rule; Id : Identity) return Boolean;
   --  True if Item takes an interface that is Id

   Max_Handlers   : constant := 32;
   Max_Interfaces : constant := 64;

   type Handler_Count is range 0 .. Max_Handlers;
   subtype Handler_Index is Handler_Count range 1 .. Max_Handlers;
   No_Handler : constant Handler_Count := 0;

   type Interface_Count is range 0 .. Max_Interfaces;
   subtype Interface_Index is Interface_Count range 1 .. Max_Interfaces;
   No_Interface : constant Interface_Count := 0;

   type Registry is private;
   --  Empty at first

   function Handler_Total (Item : Registry) return Handler_Count;
   --  How many handlers have registered. They are 1 to Handler_Total, in
   --  the order they registered.

   procedure Add_Handler
     (Item    : in out Registry;
      Match   : Rule;
      Handler : out Handler_Count);
   --  Register a handler that takes Match. Handler is its index, or
   --  No_Handler if Max_Handlers have registered.

   procedure Add_Interface
     (Item      : in out Registry;
      Owner     : Natural;
      Key       : Rose.Words.Word_32;
      Id        : Identity;
      Slot      : out Interface_Count);
   --  Keep the interface Key of the controller Owner, which is Id, to be
   --  offered. Slot is where it is kept, or No_Interface if the table is
   --  full, or if Owner's Key is kept already.

   procedure Remove_Interface
     (Item   : in out Registry;
      Owner  : Natural;
      Key    : Rose.Words.Word_32;
      Slot   : out Interface_Count;
      Holder : out Handler_Count);
   --  Forget the interface Key of Owner, which has gone, with any offer
   --  of it. Slot is where it was, which is free again, and Holder the
   --  handler that knows of it: the one that took it, or the one that
   --  Next_Pending gave it to, or No_Handler. Slot is No_Interface if
   --  Owner's Key isn't kept.

   function Find
     (Item  : Registry;
      Owner : Natural;
      Key   : Rose.Words.Word_32)
      return Interface_Count;
   --  Where Owner's Key is kept, or No_Interface

   procedure Assign
     (Item    : in out Registry;
      Slot    : out Interface_Count;
      Handler : out Handler_Count);
   --  Make the next offer: the interface reported first that no handler
   --  has taken or has on offer, to the first handler that matches it
   --  and hasn't declined it. Slot and Handler are No_Interface and
   --  No_Handler if there is no offer to make. The offer is the
   --  handler's until it takes or declines it.

   procedure Next_Pending
     (Item    : in out Registry;
      Handler : Handler_Index;
      Slot    : out Interface_Count);
   --  The interface reported first that is on offer to Handler, and
   --  hasn't been given to it by Next_Pending before, or No_Interface.
   --  Each offer is given once: one that the handler neither takes nor
   --  declines stays its own.

   procedure Take
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index;
      Done    : out Boolean);
   --  Handler takes the interface in Slot. Done is False if it isn't on
   --  offer to Handler.

   procedure Decline
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index;
      Done    : out Boolean);
   --  Handler declines the interface in Slot, which Assign then offers
   --  to the handlers after Handler. Done is False if it isn't on offer
   --  to Handler.

   function Pending_With
     (Item : Registry;
      Slot : Interface_Index)
      return Handler_Count;
   --  The handler that the interface in Slot is on offer to, or
   --  No_Handler

   function Offer_Key
     (Item : Registry;
      Slot : Interface_Index)
      return Rose.Words.Word_32;
   --  The key that names the interface in Slot to the handlers: unlike
   --  the slot, and the controller's key, no other interface has it

   function Find_Offer
     (Item : Registry;
      Key  : Rose.Words.Word_32)
      return Interface_Count;
   --  The slot of the interface whose Offer_Key is Key, or No_Interface

   function Holder
     (Item : Registry;
      Slot : Interface_Index)
      return Handler_Count;
   --  The handler that took the interface in Slot, or No_Handler

   function Is_Used
     (Item : Registry;
      Slot : Interface_Index)
      return Boolean;
   --  True if Slot holds an interface

   function Key_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Rose.Words.Word_32;

   function Owner_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Natural;

   function Identity_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Identity;

private

   type Handler_Array is array (Handler_Index) of Rule;

   type Interface_Entry is
      record
         Used     : Boolean := False;
         Owner    : Natural := 0;
         Key      : Rose.Words.Word_32 := 0;
         Id       : Identity;
         Sequence : Natural := 0;
         --  The order the interfaces were reported in
         Tried    : Handler_Count := No_Handler;
         --  The last handler it was offered to, or passed over
         Pending  : Handler_Count := No_Handler;
         --  The handler it is on offer to
         Given    : Boolean := False;
         --  Next_Pending has given the offer to that handler
         Holder   : Handler_Count := No_Handler;
      end record;

   type Interface_Array is array (Interface_Index) of Interface_Entry;

   type Registry is
      record
         Handlers      : Handler_Array;
         Handler_Total : Handler_Count := No_Handler;
         Interfaces    : Interface_Array;
         Next_Sequence : Natural := 0;
      end record;

   function Handler_Total (Item : Registry) return Handler_Count
   is (Item.Handler_Total);

   function Holder
     (Item : Registry;
      Slot : Interface_Index)
      return Handler_Count
   is (Item.Interfaces (Slot).Holder);

   function Is_Used
     (Item : Registry;
      Slot : Interface_Index)
      return Boolean
   is (Item.Interfaces (Slot).Used);

   function Pending_With
     (Item : Registry;
      Slot : Interface_Index)
      return Handler_Count
   is (Item.Interfaces (Slot).Pending);

   function Offer_Key
     (Item : Registry;
      Slot : Interface_Index)
      return Rose.Words.Word_32
   is (Rose.Words.Word_32 (Item.Interfaces (Slot).Sequence + 1));

   function Key_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Rose.Words.Word_32
   is (Item.Interfaces (Slot).Key);

   function Owner_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Natural
   is (Item.Interfaces (Slot).Owner);

   function Identity_Of
     (Item : Registry;
      Slot : Interface_Index)
      return Identity
   is (Item.Interfaces (Slot).Id);

end Rose.USB.Matching;
