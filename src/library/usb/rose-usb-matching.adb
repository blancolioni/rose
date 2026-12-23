package body Rose.USB.Matching is

   use type Rose.Words.Word_32;

   function Agrees (Pattern : Match_Value; Value : Natural) return Boolean
   is (Pattern = Any or else Natural (Pattern) = Value);
   --  True if Pattern is Any, or Value

   -----------------
   -- Add_Handler --
   -----------------

   procedure Add_Handler
     (Item    : in out Registry;
      Match   : Rule;
      Handler : out Handler_Count)
   is
   begin
      if Item.Handler_Total = Max_Handlers then
         Handler := No_Handler;
         return;
      end if;

      Item.Handler_Total := Item.Handler_Total + 1;
      Item.Handlers (Item.Handler_Total) := Match;
      Handler := Item.Handler_Total;
   end Add_Handler;

   -------------------
   -- Add_Interface --
   -------------------

   procedure Add_Interface
     (Item      : in out Registry;
      Owner     : Natural;
      Key       : Rose.Words.Word_32;
      Id        : Identity;
      Slot      : out Interface_Count)
   is
   begin
      Slot := No_Interface;

      if Find (Item, Owner, Key) /= No_Interface then
         return;
      end if;

      for I in Interface_Index loop
         if not Item.Interfaces (I).Used then
            Item.Interfaces (I) :=
              (Used     => True,
               Owner    => Owner,
               Key      => Key,
               Id       => Id,
               Sequence => Item.Next_Sequence,
               Tried    => No_Handler,
               Pending  => No_Handler,
               Given    => False,
               Holder   => No_Handler);
            Item.Next_Sequence := Item.Next_Sequence + 1;
            Slot := I;
            return;
         end if;
      end loop;
   end Add_Interface;

   ------------
   -- Assign --
   ------------

   procedure Assign
     (Item    : in out Registry;
      Slot    : out Interface_Count;
      Handler : out Handler_Count)
   is
      Oldest : Natural := Natural'Last;
   begin
      Slot := No_Interface;
      Handler := No_Handler;

      for I in Interface_Index loop
         declare
            Current : Interface_Entry renames Item.Interfaces (I);
         begin
            if Current.Used
              and then Current.Holder = No_Handler
              and then Current.Pending = No_Handler
              and then Current.Sequence < Oldest
            then

               --  A handler that doesn't match is passed over for good, so
               --  that the next search starts after it. One registered
               --  later is after them all.

               for H in Current.Tried + 1 .. Item.Handler_Total loop
                  if Matches (Item.Handlers (H), Current.Id) then
                     Slot := I;
                     Handler := H;
                     Oldest := Current.Sequence;
                     exit;
                  end if;
                  Current.Tried := H;
               end loop;
            end if;
         end;
      end loop;

      if Slot /= No_Interface then
         Item.Interfaces (Slot).Pending := Handler;
         Item.Interfaces (Slot).Given := False;
         Item.Interfaces (Slot).Tried := Handler;
      end if;
   end Assign;

   -------------
   -- Decline --
   -------------

   procedure Decline
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index;
      Done    : out Boolean)
   is
      Current : Interface_Entry renames Item.Interfaces (Slot);
   begin
      Done := Current.Used and then Current.Pending = Handler;
      if Done then
         Current.Pending := No_Handler;
         Current.Given := False;
      end if;
   end Decline;

   ----------
   -- Find --
   ----------

   function Find
     (Item  : Registry;
      Owner : Natural;
      Key   : Rose.Words.Word_32)
      return Interface_Count
   is
   begin
      for I in Interface_Index loop
         if Item.Interfaces (I).Used
           and then Item.Interfaces (I).Owner = Owner
           and then Item.Interfaces (I).Key = Key
         then
            return I;
         end if;
      end loop;
      return No_Interface;
   end Find;

   ----------------
   -- Find_Offer --
   ----------------

   function Find_Offer
     (Item : Registry;
      Key  : Rose.Words.Word_32)
      return Interface_Count
   is
   begin
      for I in Interface_Index loop
         if Item.Interfaces (I).Used and then Offer_Key (Item, I) = Key then
            return I;
         end if;
      end loop;
      return No_Interface;
   end Find_Offer;

   -------------
   -- Matches --
   -------------

   function Matches (Item : Rule; Id : Identity) return Boolean is
   begin
      case Item.Kind is
         when By_Class =>
            return Agrees (Item.Class, Id.Class)
              and then Agrees (Item.Subclass, Id.Subclass)
              and then Agrees (Item.Protocol, Id.Protocol);
         when By_Product =>
            return Agrees (Item.Vendor, Id.Vendor)
              and then Agrees (Item.Product, Id.Product);
      end case;
   end Matches;

   ------------------
   -- Next_Pending --
   ------------------

   procedure Next_Pending
     (Item    : in out Registry;
      Handler : Handler_Index;
      Slot    : out Interface_Count)
   is
      Oldest : Natural := Natural'Last;
   begin
      Slot := No_Interface;
      for I in Interface_Index loop
         declare
            Current : Interface_Entry renames Item.Interfaces (I);
         begin
            if Current.Used and then Current.Pending = Handler
              and then not Current.Given
              and then Current.Sequence < Oldest
            then
               Slot := I;
               Oldest := Current.Sequence;
            end if;
         end;
      end loop;

      if Slot /= No_Interface then
         Item.Interfaces (Slot).Given := True;
      end if;
   end Next_Pending;

   ----------------------
   -- Remove_Interface --
   ----------------------

   procedure Remove_Interface
     (Item   : in out Registry;
      Owner  : Natural;
      Key    : Rose.Words.Word_32;
      Slot   : out Interface_Count;
      Holder : out Handler_Count)
   is
   begin
      Slot := Find (Item, Owner, Key);
      Holder := No_Handler;

      if Slot /= No_Interface then
         Holder := Item.Interfaces (Slot).Holder;
         if Holder = No_Handler and then Item.Interfaces (Slot).Given then
            Holder := Item.Interfaces (Slot).Pending;
         end if;
         Item.Interfaces (Slot) := (others => <>);
      end if;
   end Remove_Interface;

   ----------
   -- Take --
   ----------

   procedure Take
     (Item    : in out Registry;
      Slot    : Interface_Index;
      Handler : Handler_Index;
      Done    : out Boolean)
   is
      Current : Interface_Entry renames Item.Interfaces (Slot);
   begin
      Done := Current.Used and then Current.Pending = Handler;
      if Done then
         Current.Holder := Handler;
         Current.Pending := No_Handler;
      end if;
   end Take;

end Rose.USB.Matching;
