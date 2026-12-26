package body Rose.X509.Names
  with SPARK_Mode
is

   function Lower (Item : Character) return Character
   is (if Item in 'A' .. 'Z'
       then Character'Val (Character'Pos (Item) + 32)
       else Item);

   function Host_Last (Host : String) return Integer
   is (if Host'Length > 0 and then Host (Host'Last) = '.'
       then Host'Last - 1 else Host'Last)
     with Pre  => Host'Last < Integer'Last,
          Post => (if Host'Length > 0 and then Host (Host'Last) = '.'
                   then Host_Last'Result = Host'Last - 1
                   else Host_Last'Result = Host'Last);
   --  The last character of Host without its one trailing dot.

   function Same_Text
     (Name        : Storage_Array;
      Name_First  : Storage_Offset;
      Host        : String;
      Host_First  : Integer;
      Host_Last   : Integer)
      return Boolean
     with Pre => Name'Last < Rose.DER.Max_Offset
                   and then Name'First > -Rose.DER.Max_Offset
                   and then Name_First >= Name'First
                   and then Host_First >= Host'First
                   and then Host_Last <= Host'Last;
   --  True if the bytes of Name from Name_First to its end are, without
   --  regard to case, the characters Host (Host_First .. Host_Last).

   -------------------
   -- Is_Valid_Host --
   -------------------

   function Is_Valid_Host (Host : String) return Boolean is
      Last         : constant Integer := Host_Last (Host);
      Label_Length : Natural := 0;
      All_Digits   : Boolean := True;
   begin
      if Last < Host'First or else Last - Host'First + 1 > Max_Host_Length
      then
         return False;
      end if;

      for I in Host'First .. Last loop
         pragma Loop_Invariant (Label_Length <= 63);

         if Host (I) = '.' then
            if Label_Length = 0 then
               return False;
            end if;
            Label_Length := 0;
            All_Digits := True;
         elsif Host (I) in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' then
            if Label_Length = 63 then
               return False;
            end if;
            Label_Length := Label_Length + 1;
            if Host (I) not in '0' .. '9' then
               All_Digits := False;
            end if;
         else
            return False;
         end if;
      end loop;

      return Label_Length > 0 and then not All_Digits;
   end Is_Valid_Host;

   ------------------
   -- Matches_Host --
   ------------------

   function Matches_Host
     (Data : Storage_Array;
      Cert : Certificate;
      Host : String)
      return Boolean
   is
      Cursor : Alt_Name_Cursor := First_Alt_Name (Cert);
      Kind   : Alt_Name_Kind;
      Value  : Slice;
      Found  : Boolean;
   begin
      if not Is_Valid_Host (Host) then
         return False;
      end if;

      --  Each name takes at least two bytes of Data, so this many tries
      --  read them all.

      for Try in 1 .. Data'Length / 2 loop
         Next_Alt_Name (Data, Cert, Cursor, Kind, Value, Found);
         exit when not Found;

         if Kind = DNS_Name
           and then Value.First >= Data'First
           and then Value.Last <= Data'Last
           and then Matches_Name (Data (Value.First .. Value.Last), Host)
         then
            return True;
         end if;
      end loop;

      return False;
   end Matches_Host;

   ------------------
   -- Matches_Name --
   ------------------

   function Matches_Name
     (Name : Storage_Array;
      Host : String)
      return Boolean
   is
      Star : constant Storage_Element := Character'Pos ('*');
      Dot  : constant Storage_Element := Character'Pos ('.');
      Last : constant Integer := Host_Last (Host);
   begin
      if not Is_Valid_Host (Host) or else Name'Length = 0 then
         return False;
      end if;

      if Name (Name'First) /= Star then
         for I in Name'Range loop
            if Name (I) = Star then
               return False;
            end if;
         end loop;
         return Same_Text (Name, Name'First, Host, Host'First, Last);
      end if;

      --  A wildcard: *. and then at least two labels, with no other *.

      if Name'Length < 2 or else Name (Name'First + 1) /= Dot then
         return False;
      end if;

      declare
         Dots : Natural := 0;
      begin
         for I in Name'First + 2 .. Name'Last loop
            pragma Loop_Invariant (Dots <= Natural (I - Name'First));
            if Name (I) = Star then
               return False;
            elsif Name (I) = Dot then
               Dots := Dots + 1;
            end if;
         end loop;

         if Dots = 0 then
            return False;
         end if;
      end;

      --  The host's first label stands for the *, and the rest of the host,
      --  its dot included, must be the rest of the name.

      for I in Host'First .. Last loop
         if Host (I) = '.' then
            return I > Host'First
              and then Same_Text (Name, Name'First + 1, Host, I, Last);
         end if;
      end loop;

      return False;
   end Matches_Name;

   ---------------
   -- Same_Text --
   ---------------

   function Same_Text
     (Name        : Storage_Array;
      Name_First  : Storage_Offset;
      Host        : String;
      Host_First  : Integer;
      Host_Last   : Integer)
      return Boolean
   is
   begin
      if Host_Last < Host_First then
         return Name_First > Name'Last;
      elsif Name_First > Name'Last
        or else Name'Last - Name_First
                  /= Storage_Offset (Host_Last - Host_First)
      then
         return False;
      end if;

      for I in 0 .. Host_Last - Host_First loop
         pragma Loop_Invariant
           (Name_First + Storage_Offset (I) <= Name'Last);
         if Name (Name_First + Storage_Offset (I)) >= 128
           or else Lower (Character'Val (Name (Name_First
                                              + Storage_Offset (I))))
                     /= Lower (Host (Host_First + I))
         then
            return False;
         end if;
      end loop;

      return True;
   end Same_Text;

end Rose.X509.Names;
