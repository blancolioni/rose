package body NTP.Server_Lists is

   function Is_Blank (Ch : Character) return Boolean
   is (Ch = ' ' or else Ch = ASCII.HT or else Ch = ASCII.CR);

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
      --  Add Line's name to Names, if it has one and there is room.

      ---------------
      -- Take_Line --
      ---------------

      procedure Take_Line (Line : String) is
         First : Positive := Line'First;
         Last  : Natural := Line'Last;
      begin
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

         if Last < First
           or else Last - First + 1 > NTP.Polling.Max_Name_Length
           or else Count = Names'Length
         then
            return;
         end if;

         for I in First .. Last loop
            if Is_Blank (Line (I)) then
               return;
            end if;
         end loop;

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

end NTP.Server_Lists;
