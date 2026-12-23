with Ada.Command_Line;
with Ada.Text_IO;

with Rose.USB.Matching;
with Rose.Words;

--  The tests of usb's matching of interfaces to handlers (ADR 0070,
--  section 3, #2012), on the host: the order of the offers, interfaces
--  kept until a handler registers, offers left with their handler until
--  it takes or declines them, wildcards, and interfaces that go.

procedure Test_USB_Matching is

   use Rose.USB.Matching;
   use type Rose.Words.Word_32;

   Failures : Natural := 0;

   procedure Check (Name : String; Passed : Boolean);
   --  Say whether the check called Name passed, and count it if not

   procedure Check_Offer
     (Name     : String;
      Item     : in out Registry;
      Slot     : Interface_Count;
      Handler  : Handler_Count);
   --  Check that the next offer that Assign makes is Slot to Handler

   procedure Decline
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index);
   --  Decline, which must be done

   procedure Take
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index);
   --  Take, which must be done

   function Class_Rule
     (Class, Subclass, Protocol : Match_Value)
      return Rule;
   --  A rule for Class, Subclass and Protocol

   function Product_Rule
     (Vendor, Product : Match_Value)
      return Rule;
   --  A rule for Vendor and Product

   Keyboard : constant Identity :=
                (Class => 3, Subclass => 1, Protocol => 1,
                 Vendor => 16#0627#, Product => 1);
   Mouse    : constant Identity :=
                (Class => 3, Subclass => 1, Protocol => 2,
                 Vendor => 16#0627#, Product => 1);
   Stick    : constant Identity :=
                (Class => 8, Subclass => 6, Protocol => 80,
                 Vendor => 16#46F4#, Product => 1);

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Passed : Boolean) is
   begin
      Ada.Text_IO.Put_Line
        ("usb matching test: " & Name & ": "
         & (if Passed then "ok" else "FAIL"));
      if not Passed then
         Failures := Failures + 1;
      end if;
   end Check;

   -----------------
   -- Check_Offer --
   -----------------

   procedure Check_Offer
     (Name     : String;
      Item     : in out Registry;
      Slot     : Interface_Count;
      Handler  : Handler_Count)
   is
      Found_Slot    : Interface_Count;
      Found_Handler : Handler_Count;
   begin
      Assign (Item, Found_Slot, Found_Handler);
      Check (Name, Found_Slot = Slot and then Found_Handler = Handler);
      if Found_Slot /= Slot or else Found_Handler /= Handler then
         Ada.Text_IO.Put_Line
           ("  found interface" & Found_Slot'Image
            & " to handler" & Found_Handler'Image
            & ", expected interface" & Slot'Image
            & " to handler" & Handler'Image);
      end if;
   end Check_Offer;

   ----------------
   -- Class_Rule --
   ----------------

   function Class_Rule
     (Class, Subclass, Protocol : Match_Value)
      return Rule
   is (Rule'(Kind     => By_Class,
             Class    => Class,
             Subclass => Subclass,
             Protocol => Protocol,
             others   => <>));

   -------------
   -- Decline --
   -------------

   procedure Decline
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index)
   is
      Done : Boolean;
   begin
      Rose.USB.Matching.Decline (Item, Slot, Handler, Done);
      if not Done then
         Check ("decline" & Slot'Image & " by" & Handler'Image, False);
      end if;
   end Decline;

   ------------------
   -- Product_Rule --
   ------------------

   function Product_Rule
     (Vendor, Product : Match_Value)
      return Rule
   is (Rule'(Kind    => By_Product,
             Vendor  => Vendor,
             Product => Product,
             others  => <>));

   ----------
   -- Take --
   ----------

   procedure Take
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index)
   is
      Done : Boolean;
   begin
      Rose.USB.Matching.Take (Item, Slot, Handler, Done);
      if not Done then
         Check ("take" & Slot'Image & " by" & Handler'Image, False);
      end if;
   end Take;

begin

   --  Rules

   Check ("a class rule matches its class",
          Matches (Class_Rule (3, 1, 1), Keyboard));
   Check ("a class rule doesn't match another protocol",
          not Matches (Class_Rule (3, 1, 1), Mouse));
   Check ("Any matches any protocol",
          Matches (Class_Rule (3, 1, Any), Mouse)
          and then Matches (Class_Rule (3, 1, Any), Keyboard)
          and then not Matches (Class_Rule (3, 1, Any), Stick));
   Check ("Any everywhere matches everything",
          Matches (Class_Rule (Any, Any, Any), Stick));
   Check ("a product rule matches its device",
          Matches (Product_Rule (16#46F4#, 1), Stick)
          and then not Matches (Product_Rule (16#46F4#, 1), Mouse));
   Check ("a product rule with Any matches the vendor's devices",
          Matches (Product_Rule (16#0627#, Any), Mouse)
          and then Matches (Product_Rule (16#0627#, Any), Keyboard));

   --  An interface reported before any handler is kept, and offered to a
   --  handler that matches when it registers.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      Add_Interface (Item, 0, 100, Stick, Slot);
      Check ("an interface is kept", Slot = 1);
      Check_Offer ("no offer without a handler", Item,
                   No_Interface, No_Handler);
      Add_Handler (Item, Class_Rule (3, 1, Any), Handler);
      Check_Offer ("no offer to a handler that doesn't match", Item,
                   No_Interface, No_Handler);
      Add_Handler (Item, Class_Rule (8, 6, 80), Handler);
      Check ("handlers are numbered in order", Handler = 2);
      Check_Offer ("an interface is offered to a handler that registers",
                   Item, 1, 2);
      Take (Item, 1, 2);
      Check ("the handler holds what it took", Holder (Item, 1) = 2);
      Check_Offer ("an interface taken is not offered again", Item,
                   No_Interface, No_Handler);
   end;

   --  Handlers are offered an interface in the order they registered,
   --  until one takes it.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      Add_Handler (Item, Class_Rule (3, Any, Any), Handler);
      Add_Handler (Item, Class_Rule (8, Any, Any), Handler);
      Add_Handler (Item, Product_Rule (16#0627#, 1), Handler);
      Add_Handler (Item, Class_Rule (3, 1, 2), Handler);
      Add_Interface (Item, 0, 7, Mouse, Slot);
      Check_Offer ("the first handler that matches is offered first", Item,
                   1, 1);
      Decline (Item, 1, 1);
      Check_Offer ("then the next that matches", Item, 1, 3);
      Decline (Item, 1, 3);
      Check_Offer ("and the next", Item, 1, 4);
      Take (Item, 1, 4);
      Check_Offer ("until one takes it", Item, No_Interface, No_Handler);

      Add_Interface (Item, 0, 8, Keyboard, Slot);
      Check_Offer ("each interface is offered from the first handler",
                   Item, 2, 1);
      Decline (Item, 2, 1);
      Check_Offer ("a declined offer moves on", Item, 2, 3);
      Decline (Item, 2, 3);
      Check_Offer ("an interface that every handler declined is not "
                   & "offered", Item, No_Interface, No_Handler);
      Add_Handler (Item, Class_Rule (3, 1, 1), Handler);
      Check_Offer ("it is offered to a new handler that matches", Item,
                   2, 5);
   end;

   --  The interfaces are offered in the order they were reported, even
   --  in slots freed by others.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      Add_Interface (Item, 0, 1, Keyboard, Slot);
      Add_Interface (Item, 0, 2, Mouse, Slot);
      Remove_Interface (Item, 0, 1, Slot, Handler);
      Check ("an interface that no handler took has no holder",
             Slot = 1 and then Handler = No_Handler);
      Add_Interface (Item, 1, 1, Stick, Slot);
      Check ("a freed slot is used again", Slot = 1);
      Add_Handler (Item, Class_Rule (Any, Any, Any), Handler);
      Check_Offer ("the interface reported first is offered first", Item,
                   2, 1);
      Take (Item, 2, 1);
      Check_Offer ("then the next", Item, 1, 1);
   end;

   --  Keys are the controllers' own, and an interface that goes is
   --  forgotten, with the offers still to make of it.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      Add_Interface (Item, 0, 5, Keyboard, Slot);
      Add_Interface (Item, 1, 5, Stick, Slot);
      Check ("two controllers can use the same key", Slot = 2);
      Add_Interface (Item, 1, 5, Stick, Slot);
      Check ("a controller's key is kept once", Slot = No_Interface);
      Check ("an interface is found by its controller and key",
             Find (Item, 1, 5) = 2 and then Find (Item, 0, 5) = 1
             and then Find (Item, 2, 5) = No_Interface);
      Check ("an interface knows what it is",
             Identity_Of (Item, 2) = Stick and then Key_Of (Item, 2) = 5
             and then Owner_Of (Item, 2) = 1);
      Add_Handler (Item, Class_Rule (3, 1, 1), Handler);
      Add_Handler (Item, Class_Rule (8, 6, 80), Handler);
      Remove_Interface (Item, 0, 5, Slot, Handler);
      Check_Offer ("an interface that has gone is not offered", Item,
                   2, 2);
      Take (Item, 2, 2);
      Remove_Interface (Item, 1, 5, Slot, Handler);
      Check ("removing an interface names its holder",
             Slot = 2 and then Handler = 2);
      Check ("its slot is free", not Is_Used (Item, 2));
      Remove_Interface (Item, 1, 5, Slot, Handler);
      Check ("removing it twice does nothing",
             Slot = No_Interface and then Handler = No_Handler);
   end;

   --  An offer stays with its handler until it takes or declines it,
   --  even when another handler that matches registers meanwhile, and is
   --  given to it once.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
      Done    : Boolean;
   begin
      Add_Handler (Item, Class_Rule (3, 1, Any), Handler);
      Add_Interface (Item, 0, 1, Keyboard, Slot);
      Add_Interface (Item, 0, 2, Mouse, Slot);
      Check_Offer ("the keyboard is offered", Item, 1, 1);
      Check_Offer ("and the mouse", Item, 2, 1);
      Check_Offer ("each once", Item, No_Interface, No_Handler);
      Check ("the offer is the handler's", Pending_With (Item, 1) = 1);
      Next_Pending (Item, 1, Slot);
      Check ("the handler is given the first offer", Slot = 1);
      Add_Handler (Item, Class_Rule (3, Any, Any), Handler);
      Check_Offer ("an offer pending when a handler registers stays", Item,
                   No_Interface, No_Handler);
      Next_Pending (Item, 1, Slot);
      Check ("then the second", Slot = 2);
      Next_Pending (Item, 1, Slot);
      Check ("each offer is given once", Slot = No_Interface);
      Rose.USB.Matching.Take (Item, 1, 2, Done);
      Check ("another handler can't take it", not Done);
      Rose.USB.Matching.Decline (Item, 1, 2, Done);
      Check ("nor decline it", not Done);
      Take (Item, 1, 1);
      Rose.USB.Matching.Take (Item, 1, 1, Done);
      Check ("an interface taken can't be taken again", not Done);
      Decline (Item, 2, 1);
      Check_Offer ("a declined offer goes to the handler that registered "
                   & "meanwhile", Item, 2, 2);
      Next_Pending (Item, 2, Slot);
      Check ("which is given it", Slot = 2);
      Check_Offer ("nothing else to offer", Item, No_Interface, No_Handler);
   end;

   --  Offer keys name one interface each, and an interface that goes
   --  names the handler that knows of it.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
      Key     : Rose.Words.Word_32;
   begin
      Add_Handler (Item, Class_Rule (Any, Any, Any), Handler);
      Add_Interface (Item, 0, 1, Stick, Slot);
      Key := Offer_Key (Item, 1);
      Check ("an offer key finds its interface", Find_Offer (Item, Key) = 1);
      Check_Offer ("the stick is offered", Item, 1, 1);
      Remove_Interface (Item, 0, 1, Slot, Handler);
      Check ("an offer not given yet has no one to tell",
             Handler = No_Handler);
      Add_Interface (Item, 0, 2, Stick, Slot);
      Check ("the slot is used again", Slot = 1);
      Check ("but not the key",
             Find_Offer (Item, Key) = No_Interface
             and then Offer_Key (Item, 1) /= Key);
      Check_Offer ("the new stick is offered", Item, 1, 1);
      Next_Pending (Item, 1, Slot);
      Remove_Interface (Item, 0, 2, Slot, Handler);
      Check ("an offer given names its handler when it goes",
             Handler = 1);
   end;

   --  The tables are bounded.

   declare
      Item    : Registry;
      Slot    : Interface_Count;
      Handler : Handler_Count;
   begin
      for I in 1 .. Max_Handlers loop
         Add_Handler (Item, Class_Rule (9, 0, 0), Handler);
      end loop;
      Add_Handler (Item, Class_Rule (9, 0, 0), Handler);
      Check ("a full table of handlers refuses another",
             Handler = No_Handler
             and then Handler_Total (Item) = Max_Handlers);
      for I in 1 .. Max_Interfaces loop
         Add_Interface (Item, 0, Rose.Words.Word_32 (I), Mouse, Slot);
      end loop;
      Add_Interface (Item, 0, 0, Mouse, Slot);
      Check ("a full table of interfaces refuses another",
             Slot = No_Interface);
      Check_Offer ("nothing matches", Item, No_Interface, No_Handler);
   end;

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("usb matching test: all passed");
   else
      Ada.Text_IO.Put_Line
        ("usb matching test:" & Failures'Image & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_USB_Matching;
