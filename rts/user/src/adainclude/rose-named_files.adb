package body Rose.Named_Files is

   type Provider_Access is access all Named_File_Provider'Class;

   Current : Provider_Access := null;

   ------------------
   -- Has_Provider --
   ------------------

   function Has_Provider return Boolean is
   begin
      return Current /= null;
   end Has_Provider;

   -------------
   -- Is_Full --
   -------------

   function Is_Full (Name : String) return Boolean is
   begin
      return Is_Valid_Name (Name)
        and then Name'Length >= 2
        and then Name (Name'First .. Name'First + 1) = "//";
   end Is_Full;

   -------------
   -- Is_Root --
   -------------

   function Is_Root (Name : String) return Boolean is
   begin
      return Is_Full (Name)
        and then Root_Last (Name) = Without_Slash (Name)'Last;
   end Is_Root;

   -------------------
   -- Is_Valid_Name --
   -------------------

   function Is_Valid_Name (Name : String) return Boolean is
      First : Positive;
   begin
      if Name = "" then
         return False;
      end if;

      for Ch of Name loop
         exit when Ch = '/';
         if Ch = ':' then
            return False;
         end if;
      end loop;

      First := Name'First;
      if Name (First) = '/' then
         if Name'Length < 3
           or else Name (First + 1) /= '/'
           or else Name (First + 2) = '/'
         then
            return False;
         end if;
         First := First + 2;
      end if;

      for I in First .. Name'Last - 1 loop
         if Name (I) = '/' and then Name (I + 1) = '/' then
            return False;
         end if;
      end loop;

      return True;
   end Is_Valid_Name;

   --------------------
   -- Last_Separator --
   --------------------

   function Last_Separator (Name : String) return Natural is
      Text : constant String := Without_Slash (Name);
      Root : constant Natural := Root_Last (Text);
   begin
      for I in reverse Root + 1 .. Text'Last loop
         if Text (I) = '/' then
            return I;
         end if;
      end loop;
      return 0;
   end Last_Separator;

   --------------
   -- Provider --
   --------------

   function Provider return not null access Named_File_Provider'Class is
   begin
      return Current;
   end Provider;

   ---------------
   -- Root_Last --
   ---------------

   function Root_Last (Name : String) return Natural is
   begin
      if Name'Length < 3
        or else Name (Name'First .. Name'First + 1) /= "//"
      then
         return Name'First - 1;
      end if;

      for I in Name'First + 2 .. Name'Last loop
         if Name (I) = '/' then
            return I - 1;
         end if;
      end loop;
      return Name'Last;
   end Root_Last;

   ------------------
   -- Set_Provider --
   ------------------

   procedure Set_Provider
     (Provider : not null access Named_File_Provider'Class)
   is
   begin
      Current := Provider_Access (Provider);
   end Set_Provider;

   -------------------
   -- Without_Slash --
   -------------------

   function Without_Slash (Name : String) return String is
   begin
      if Name'Length > 1
        and then Name (Name'Last) = '/'
        and then not (Name'Length = 2 and then Name = "//")
      then
         return Name (Name'First .. Name'Last - 1);
      end if;
      return Name;
   end Without_Slash;

end Rose.Named_Files;
