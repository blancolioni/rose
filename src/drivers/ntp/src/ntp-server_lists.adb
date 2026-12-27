package body NTP.Server_Lists is

   function Is_Blank (Ch : Character) return Boolean
   is (Ch = ' ' or else Ch = ASCII.HT or else Ch = ASCII.CR);

   function Colon (Item : String) return Natural;
   --  Where Item's colon is, or 0 if it has none.

   procedure Trim
     (Line  : String;
      First : out Positive;
      Last  : out Natural);
   --  The bounds of Line without its comment and the blanks around what
   --  is left; Last < First if nothing is.

   -----------
   -- Colon --
   -----------

   function Colon (Item : String) return Natural is
   begin
      for I in Item'Range loop
         if Item (I) = ':' then
            return I;
         end if;
      end loop;
      return 0;
   end Colon;

   --------------------
   -- First_Bad_Line --
   --------------------

   function First_Bad_Line (Text : String) return Natural is
      Start  : Positive := Text'First;
      Number : Natural := 0;

      function Is_Bad (Line : String) return Boolean;

      ------------
      -- Is_Bad --
      ------------

      function Is_Bad (Line : String) return Boolean is
         First : Positive;
         Last  : Natural;
      begin
         Trim (Line, First, Last);
         return Last >= First and then not Is_Server (Line (First .. Last));
      end Is_Bad;

   begin
      for I in Text'Range loop
         if Text (I) = ASCII.LF then
            Number := Number + 1;
            if Is_Bad (Text (Start .. I - 1)) then
               return Number;
            end if;
            Start := I + 1;
         end if;
      end loop;
      if Start <= Text'Last then
         Number := Number + 1;
         if Is_Bad (Text (Start .. Text'Last)) then
            return Number;
         end if;
      end if;
      return 0;
   end First_Bad_Line;

   ----------
   -- Host --
   ----------

   function Host (Item : String) return String is
      At_Colon : constant Natural := Colon (Item);
   begin
      if At_Colon = 0 then
         return Item;
      else
         return Item (Item'First .. At_Colon - 1);
      end if;
   end Host;

   ---------------
   -- Is_Server --
   ---------------

   function Is_Server (Item : String) return Boolean is
      At_Colon : constant Natural := Colon (Item);
   begin
      if Item'Length = 0
        or else Item'Length > NTP.Polling.Max_Name_Length
        or else (for some Ch of Item => Is_Blank (Ch) or else Ch = '#')
      then
         return False;
      end if;

      if At_Colon = 0 then
         return True;
      end if;

      declare
         Digits_Text : constant String := Item (At_Colon + 1 .. Item'Last);
         Value       : Natural := 0;
      begin
         if At_Colon = Item'First
           or else Digits_Text'Length not in 1 .. 5
           or else (for some Ch of Digits_Text => Ch not in '0' .. '9')
         then
            return False;
         end if;
         for Ch of Digits_Text loop
            Value := Value * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
         end loop;
         return Value in Port_Number;
      end;
   end Is_Server;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Text  : String;
      Names : out NTP.Polling.Name_Array;
      Count : out Natural)
   is
      Start : Positive := Text'First;

      procedure Take_Line (Line : String);
      --  Add Line's server to Names, if it has one and there is room.

      ---------------
      -- Take_Line --
      ---------------

      procedure Take_Line (Line : String) is
         First : Positive;
         Last  : Natural;
      begin
         Trim (Line, First, Last);
         if Last < First
           or else Count = Names'Length
           or else not Is_Server (Line (First .. Last))
         then
            return;
         end if;

         Count := Count + 1;
         Names (Names'First + Count - 1) :=
           NTP.Polling.To_Name (Line (First .. Last));
      end Take_Line;

   begin
      Count := 0;
      for I in Text'Range loop
         if Text (I) = ASCII.LF then
            Take_Line (Text (Start .. I - 1));
            Start := I + 1;
         end if;
      end loop;
      if Start <= Text'Last then
         Take_Line (Text (Start .. Text'Last));
      end if;
   end Parse;

   ----------
   -- Port --
   ----------

   function Port (Item : String) return Port_Number is
      At_Colon : constant Natural := Colon (Item);
      Value    : Natural := 0;
   begin
      if At_Colon = 0 then
         return NTP_Port;
      end if;
      for Ch of Item (At_Colon + 1 .. Item'Last) loop
         Value := Value * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      return Value;
   end Port;

   ----------
   -- Trim --
   ----------

   procedure Trim
     (Line  : String;
      First : out Positive;
      Last  : out Natural)
   is
   begin
      First := Line'First;
      Last := Line'Last;
      for I in Line'Range loop
         if Line (I) = '#' then
            Last := I - 1;
            exit;
         end if;
      end loop;

      while First <= Last and then Is_Blank (Line (First)) loop
         First := First + 1;
      end loop;
      while Last >= First and then Is_Blank (Line (Last)) loop
         Last := Last - 1;
      end loop;
   end Trim;

   -----------------
   -- Whole_Lines --
   -----------------

   function Whole_Lines (Text : String) return String is
   begin
      for I in reverse Text'Range loop
         if Text (I) = ASCII.LF then
            return Text (Text'First .. I);
         end if;
      end loop;
      return "";
   end Whole_Lines;

end NTP.Server_Lists;
