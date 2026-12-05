with Rose.Named_Files;

package body Ada.Directories.Hierarchical_File_Names is

   --  Not GNAT's body: Rose's own (ADR 0056, section 7). A full name
   --  starts with "//name", the root it is in, and "//." is the directory
   --  that the command was granted. These functions look at the text
   --  only, and never look a name up.

   package Named renames Rose.Named_Files;

   function Rebase (Text : String) return String;
   --  Text, with a lower bound of 1.

   procedure Check_Name (Name : String);
   --  Raise Name_Error unless Name is a valid name.

   function First_Separator (Name : String) return Natural;
   --  The index of the "/" after Name's first segment, or after its
   --  root, or 0 if there is none.

   ----------------
   -- Check_Name --
   ----------------

   procedure Check_Name (Name : String) is
   begin
      if not Named.Is_Valid_Name (Name) then
         raise Name_Error with "'" & Name & "' is not a valid name";
      end if;
   end Check_Name;

   -------------
   -- Compose --
   -------------

   function Compose
     (Directory      : String := "";
      Relative_Name  : String;
      Extension      : String := "") return String
   is
   begin
      if Directory /= "" then
         Check_Name (Directory);
      end if;

      if not Is_Relative_Name (Relative_Name) then
         raise Name_Error
           with "'" & Relative_Name & "' is not a relative name";
      end if;

      for Ch of Extension loop
         if Ch = '/' then
            raise Name_Error
              with "'" & Extension & "' is not an extension";
         end if;
      end loop;

      declare
         Prefix : constant String :=
           (if Directory = "" then ""
            else Named.Without_Slash (Directory) & "/");
         Suffix : constant String :=
           (if Extension = "" then "" else "." & Extension);
      begin
         return Rebase (Prefix & Relative_Name & Suffix);
      end;
   end Compose;

   ---------------------
   -- First_Separator --
   ---------------------

   function First_Separator (Name : String) return Natural is
   begin
      for I in Named.Root_Last (Name) + 1 .. Name'Last loop
         if Name (I) = '/' then
            return I;
         end if;
      end loop;
      return 0;
   end First_Separator;

   -----------------------
   -- Initial_Directory --
   -----------------------

   function Initial_Directory (Name : String) return String is
   begin
      Check_Name (Name);

      if Named.Is_Full (Name) then
         return Rebase (Name (Name'First .. Named.Root_Last (Name)));
      end if;

      declare
         Separator : constant Natural := First_Separator (Name);
      begin
         if Separator = 0 then
            return Rebase (Name);
         else
            return Rebase (Name (Name'First .. Separator - 1));
         end if;
      end;
   end Initial_Directory;

   -------------------------------
   -- Is_Current_Directory_Name --
   -------------------------------

   function Is_Current_Directory_Name (Name : String) return Boolean is
   begin
      return Name = "." or else Name = "./";
   end Is_Current_Directory_Name;

   ------------------
   -- Is_Full_Name --
   ------------------

   function Is_Full_Name (Name : String) return Boolean is
   begin
      return Named.Is_Full (Name);
   end Is_Full_Name;

   ------------------------------
   -- Is_Parent_Directory_Name --
   ------------------------------

   function Is_Parent_Directory_Name (Name : String) return Boolean is
   begin
      return Name = ".." or else Name = "../";
   end Is_Parent_Directory_Name;

   ----------------------
   -- Is_Relative_Name --
   ----------------------

   function Is_Relative_Name (Name : String) return Boolean is
   begin
      return Named.Is_Valid_Name (Name) and then Name (Name'First) /= '/';
   end Is_Relative_Name;

   ----------------------------
   -- Is_Root_Directory_Name --
   ----------------------------

   function Is_Root_Directory_Name (Name : String) return Boolean is
   begin
      return Named.Is_Root (Name);
   end Is_Root_Directory_Name;

   --------------------
   -- Is_Simple_Name --
   --------------------

   function Is_Simple_Name (Name : String) return Boolean is
   begin
      if not Named.Is_Valid_Name (Name) then
         return False;
      end if;

      for Ch of Name loop
         if Ch = '/' then
            return False;
         end if;
      end loop;
      return True;
   end Is_Simple_Name;

   ------------
   -- Rebase --
   ------------

   function Rebase (Text : String) return String is
      Result : constant String (1 .. Text'Length) := Text;
   begin
      return Result;
   end Rebase;

   -------------------
   -- Relative_Name --
   -------------------

   function Relative_Name (Name : String) return String is
   begin
      Check_Name (Name);

      declare
         Separator : constant Natural := First_Separator (Name);
      begin
         if Separator = 0 or else Separator = Name'Last then
            raise Name_Error
              with "'" & Name & "' has no relative part";
         end if;
         return Rebase (Name (Separator + 1 .. Name'Last));
      end;
   end Relative_Name;

end Ada.Directories.Hierarchical_File_Names;
