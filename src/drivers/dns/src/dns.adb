package body DNS is

   ---------------
   -- Normalize --
   ---------------

   procedure Normalize
     (Text  : String;
      Name  : out Name_Text;
      Valid : out Boolean)
   is
      Last  : Natural := Text'Last;
      Label : Natural := 0;
   begin
      Name := (others => <>);
      Valid := False;

      if Text'Length > 0 and then Text (Text'Last) = '.' then
         Last := Text'Last - 1;
      end if;

      if Last < Text'First or else Last - Text'First + 1 > Max_Name_Length
      then
         return;
      end if;

      for I in Text'First .. Last loop
         declare
            Ch : constant Character := Text (I);
         begin
            if Ch = '.' then
               if Label = 0 then
                  return;
               end if;
               Label := 0;
            elsif Ch in 'a' .. 'z' | '0' .. '9' | '-' | '_'
              or else Ch in 'A' .. 'Z'
            then
               Label := Label + 1;
               if Label > Max_Label_Length then
                  return;
               end if;
            else
               return;
            end if;

            Name.Length := Name.Length + 1;
            Name.Text (Name.Length) :=
              (if Ch in 'A' .. 'Z'
               then Character'Val (Character'Pos (Ch) + 32)
               else Ch);
         end;
      end loop;

      if Label = 0 then
         Name := (others => <>);
         return;
      end if;

      Valid := True;
   end Normalize;

end DNS;
