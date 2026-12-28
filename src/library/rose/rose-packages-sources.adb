package body Rose.Packages.Sources is

   use type System.Storage_Elements.Storage_Offset;

   function Is_Lower (Ch : Character) return Boolean
   is (Ch in 'a' .. 'z');

   function Is_Digit (Ch : Character) return Boolean
   is (Ch in '0' .. '9');

   function Hex_Value (Ch : Character) return Natural
   is (case Ch is
          when '0' .. '9' => Character'Pos (Ch) - Character'Pos ('0'),
          when 'a' .. 'f' => Character'Pos (Ch) - Character'Pos ('a') + 10,
          when 'A' .. 'F' => Character'Pos (Ch) - Character'Pos ('A') + 10,
          when others     => 16);
   --  The value of the hexadecimal digit Ch, or 16 if it isn't one

   function Space_Index (Text : String) return Natural;
   --  The index of the first space in Text, or 0

   ---------------
   -- Check_Key --
   ---------------

   function Check_Key (Text : String) return Key_Check is
      Space : constant Natural := Space_Index (Text);
   begin
      if Space = 0 then
         return No_Point;
      elsif not Is_Key_Use (Text (Text'First .. Space - 1)) then
         return Bad_Use;
      elsif Text'Last - Space /= 2 * Point_Length then
         return Bad_Point;
      end if;

      for Ch of Text (Space + 1 .. Text'Last) loop
         if Hex_Value (Ch) > 15 then
            return Bad_Point;
         end if;
      end loop;
      return Valid_Key;
   end Check_Key;

   ----------------
   -- Is_Key_Use --
   ----------------

   function Is_Key_Use (Text : String) return Boolean
   is (Text = "test" or else Text = "release" or else Text = "nightly");

   --------------------
   -- Is_Longest_Age --
   --------------------

   function Is_Longest_Age (Text : String) return Boolean is
   begin
      if Text'Length = 0 or else Text'Length > 5
        or else Text (Text'First) = '0'
      then
         return False;
      end if;

      for Ch of Text loop
         if not Is_Digit (Ch) then
            return False;
         end if;
      end loop;

      return Integer'Value (Text) <= Max_Longest_Age;
   end Is_Longest_Age;

   --------------------
   -- Is_Source_Name --
   --------------------

   function Is_Source_Name (Text : String) return Boolean is
   begin
      if Text'Length = 0 or else Text'Length > Max_Name_Length
        or else not Is_Lower (Text (Text'First))
        or else Text (Text'Last) = '-'
      then
         return False;
      end if;

      for I in Text'Range loop
         if Text (I) = '-' then
            if Text (I - 1) = '-' then
               return False;
            end if;
         elsif not Is_Lower (Text (I)) and then not Is_Digit (Text (I)) then
            return False;
         end if;
      end loop;

      return True;
   end Is_Source_Name;

   ------------
   -- Is_Url --
   ------------

   function Is_Url (Text : String) return Boolean is
      Http  : constant String := "http://";
      Https : constant String := "https://";
      First : Positive;
      Host  : Natural := 0;
   begin
      if Text'Length > Http'Length
        and then Text (Text'First .. Text'First + Http'Length - 1) = Http
      then
         First := Text'First + Http'Length;
      elsif Text'Length > Https'Length
        and then Text (Text'First .. Text'First + Https'Length - 1) = Https
      then
         First := Text'First + Https'Length;
      else
         return False;
      end if;

      for Ch of Text loop
         if Ch <= ' ' or else Ch > '~' then
            return False;
         end if;
      end loop;

      --  The host runs to the first ':' or '/', and must not be empty.

      for I in First .. Text'Last loop
         exit when Text (I) = ':' or else Text (I) = '/';
         if not Is_Lower (Text (I)) and then not Is_Digit (Text (I))
           and then Text (I) not in 'A' .. 'Z' | '.' | '-'
         then
            return False;
         end if;
         Host := Host + 1;
      end loop;

      if Host = 0 then
         return False;
      end if;

      --  A port is digits, up to the path or the end.

      if First + Host <= Text'Last and then Text (First + Host) = ':' then
         declare
            Port_Digits : Natural := 0;
         begin
            for I in First + Host + 1 .. Text'Last loop
               exit when Text (I) = '/';
               if not Is_Digit (Text (I)) then
                  return False;
               end if;
               Port_Digits := Port_Digits + 1;
            end loop;
            if Port_Digits = 0 or else Port_Digits > 5 then
               return False;
            end if;
         end;
      end if;

      return True;
   end Is_Url;

   ---------------
   -- Key_Point --
   ---------------

   function Key_Point (Text : String) return Public_Point is
      Space  : constant Positive := Space_Index (Text);
      Result : Public_Point;
   begin
      for I in Result'Range loop
         declare
            Hi : constant Positive :=
              Space + 1 + 2 * Natural (I - Result'First);
         begin
            Result (I) := System.Storage_Elements.Storage_Element
              (16 * Hex_Value (Text (Hi)) + Hex_Value (Text (Hi + 1)));
         end;
      end loop;
      return Result;
   end Key_Point;

   -------------
   -- Key_Use --
   -------------

   function Key_Use (Text : String) return String
   is (Text (Text'First .. Space_Index (Text) - 1));

   -----------------
   -- Longest_Age --
   -----------------

   function Longest_Age (Text : String) return Positive
   is (Positive'Value (Text));

   -----------------
   -- Space_Index --
   -----------------

   function Space_Index (Text : String) return Natural is
   begin
      for I in Text'Range loop
         if Text (I) = ' ' then
            return I;
         end if;
      end loop;
      return 0;
   end Space_Index;

   ----------
   -- Word --
   ----------

   function Word
     (Order : String;
      Index : Positive)
      return String
   is
      Count : Natural := 0;
      First : Positive := Order'First;
   begin
      for I in Order'Range loop
         if Order (I) /= ' '
           and then (I = Order'First or else Order (I - 1) = ' ')
         then
            Count := Count + 1;
            First := I;
         end if;
         if Count = Index
           and then Order (I) /= ' '
           and then (I = Order'Last or else Order (I + 1) = ' ')
         then
            return Order (First .. I);
         end if;
      end loop;
      return "";
   end Word;

   ----------------
   -- Word_Count --
   ----------------

   function Word_Count (Order : String) return Natural is
      Count : Natural := 0;
   begin
      for I in Order'Range loop
         if Order (I) /= ' '
           and then (I = Order'First or else Order (I - 1) = ' ')
         then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Word_Count;

end Rose.Packages.Sources;
