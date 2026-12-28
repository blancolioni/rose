with Rose.Packages.Names;

package body Rose.Command_Signatures.Help is

   --------------
   -- Put_Help --
   --------------

   procedure Put_Help (Item : Signature) is
      Name : constant String := Value (Item, Item.Name);

      function Directory_Name (Package_Name : String) return String;
      --  The name of the package's directory in the library: lower case,
      --  with "-" for "." (ADR 0040, section 2).

      function Reaches_Files (Role : Role_Cap_Record) return Boolean
      is (Role.Kind in Package_State_Cap | Package_Library_Cap
                     | Previous_Package_State_Cap
                     | Library_Role_Cap
                     | Current_Directory_Cap | Current_Fixed_Directory_Cap
                     | Current_Writable_Directory_Cap
                     | Named_Directories_Cap);
      --  Whether Role gives the command files: a directory, or the names
      --  of directories.

      function Rank (Role : Role_Cap_Record) return Positive
      is (case Role.Kind is
             when Package_State_Cap | Package_Library_Cap
                | Previous_Package_State_Cap              => 1,
             when Library_Role_Cap                        => 2,
             when others                                  => 3);
      --  Where Role comes in the list of files: the command's own
      --  package's roles first, then the libraries of other packages,
      --  then the current directory and the named directories.

      function Role_Name (Role : Role_Cap_Record) return String;
      --  The role's name as the command's IDL declares it, with its
      --  group, as Files.Package_State.

      function Bound_To (Role : Role_Cap_Record) return String;
      --  What petal binds Role to.

      function Note (Role : Role_Cap_Record) return String
      is (case Role.Kind is
             when Package_State_Cap   => "(read as //state, with //cache)",
             when Package_Library_Cap => "(read as //state)",
             when others              => "");
      --  How the program names what Role gives, if not by the directory:
      --  //state and //cache are names for what the package roles give,
      --  and not roles of their own (ADR 0060, section 6).

      --------------
      -- Bound_To --
      --------------

      function Bound_To (Role : Role_Cap_Record) return String is
         Own_Package : constant String :=
                         Directory_Name (Value (Item, Item.Package_Name));
      begin
         case Role.Kind is
            when Package_State_Cap =>
               return "//home/package-state/" & Own_Package;
            when Package_Library_Cap =>
               return "//library/" & Own_Package;
            when Previous_Package_State_Cap =>

               --  The newest older major's state, which the user has, or
               --  the null directory (ADR 0077, section 9; #2084).

               return "//home/package-state/" & Own_Package
                 & "-<older major>, read-only";
            when Library_Role_Cap =>

               --  A role with a major names that major's directory (ADR
               --  0077, section 9; #2078). Petal falls back to the base
               --  system's directory for the package, without the major,
               --  when the major isn't installed.

               if Role.Major.Last >= Role.Major.First then
                  return "//library/"
                    & Rose.Packages.Names.Directory_Name
                        (Value (Item, Role.Library),
                         Value (Item, Role.Major));
               end if;
               return "//library/"
                 & Directory_Name (Value (Item, Role.Library));
            when Current_Directory_Cap =>
               return "the current directory, read-only";
            when Current_Fixed_Directory_Cap =>
               return "the current directory, fixed";
            when Current_Writable_Directory_Cap =>
               return "the current directory, writable";
            when Named_Directories_Cap =>
               return "the directories in petal's table, read-only";
            when others =>
               return "";
         end case;
      end Bound_To;

      --------------------
      -- Directory_Name --
      --------------------

      function Directory_Name (Package_Name : String) return String is
         Result : String := Package_Name;
      begin
         for Ch of Result loop
            if Ch = '.' then
               Ch := '-';
            elsif Ch in 'A' .. 'Z' then
               Ch := Character'Val (Character'Pos (Ch) + 32);
            end if;
         end loop;
         return Result;
      end Directory_Name;

      ---------------
      -- Role_Name --
      ---------------

      function Role_Name (Role : Role_Cap_Record) return String is
         Member_Name : constant String := Cap_Name (Item, Role.Cap_Index);
      begin
         if Member_Name = "" then
            return Value (Item, Role.Name);
         else
            return Member_Name;
         end if;
      end Role_Name;

   begin
      Put ("Usage: " & Name);
      if (for some I in 1 .. Item.Argument_Count =>
            Item.Arguments (I).Short_Name /= ' ')
      then
         Put (" [OPTION]...");
      end if;
      for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
         if Argument.Short_Name = ' ' and then not Argument.Is_View then
            declare
               Upper : String := Value (Item, Argument.Name);
            begin
               for Ch of Upper loop
                  if Ch in 'a' .. 'z' then
                     Ch := Character'Val (Character'Pos (Ch) - 32);
                  end if;
               end loop;
               if Argument.Of_Type = String_List_Type then
                  Put (" [" & Upper & "]...");
               elsif Argument.Has_Default
                 or else Is_In_Directory (Item, Argument)
               then
                  Put (" [" & Upper & "]");
               else
                  Put (" " & Upper);
               end if;
            end;
         end if;
      end loop;
      Put_Line ("");

      Put_Line (Value (Item, Item.Summary));
      Put_Line ("");

      --  The options. A String_List argument takes the remaining words,
      --  so it is only in the usage line.

      for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
         if Argument.Of_Type /= String_List_Type
           and then not Argument.Is_View
         then
            declare
               Long : String := Value (Item, Argument.Name);
            begin
               for Ch of Long loop
                  if Ch = '_' then
                     Ch := '-';
                  elsif Ch in 'A' .. 'Z' then
                     Ch := Character'Val (Character'Pos (Ch) + 32);
                  end if;
               end loop;
               Put ("  "
                    & (if Argument.Short_Name = ' ' then "    "
                       else "-" & Argument.Short_Name & ", ")
                    & "--"
                    & (if Argument.Of_Type = Boolean_Type then "[no-]" else "")
                    & Long);
               if Argument.Of_Type /= Boolean_Type then
                  Put ("=VALUE");
               end if;
               Put_Line ("");
               Put_Line ("        " & Value (Item, Argument.Help));
            end;
         end if;
      end loop;
      Put_Line ("      --help     display this help and exit");
      Put_Line ("      --version  output version information and exit");

      --  The files the command can reach (#1529): each role that gives a
      --  directory, by its name, and what petal binds it to, so that what
      --  a command reads and keeps shows in its help (ADR 0040, section
      --  1; ADR 0060, section 6; ADR 0062, section 2). The package's own
      --  roles come first, then other packages' library roles, then the
      --  current directory and the named directories, each in the order
      --  the command declares them. A note that doesn't fit on the line
      --  goes on the next one, under the directory.

      if (for some Role of Item.Role_Caps (1 .. Item.Role_Cap_Count) =>
            Reaches_Files (Role))
      then
         declare
            Width : Natural := 0;
         begin
            for Role of Item.Role_Caps (1 .. Item.Role_Cap_Count) loop
               if Reaches_Files (Role) then
                  Width := Natural'Max (Width, Role_Name (Role)'Length);
               end if;
            end loop;

            Put_Line ("");
            Put_Line ("Files:");
            for Group in 1 .. 3 loop
               for Role of Item.Role_Caps (1 .. Item.Role_Cap_Count) loop
                  if Reaches_Files (Role) and then Rank (Role) = Group then
                     declare
                        Role_Text : constant String := Role_Name (Role);
                        Line      : constant String :=
                                      "  " & Role_Text
                                      & (1 .. Width - Role_Text'Length + 2
                                         => ' ')
                                      & Bound_To (Role);
                        Role_Note : constant String := Note (Role);
                     begin
                        if Role_Note = "" then
                           Put_Line (Line);
                        elsif Line'Length + 2 + Role_Note'Length <= 79 then
                           Put_Line (Line & "  " & Role_Note);
                        else
                           Put_Line (Line);
                           Put_Line ((1 .. Width + 4 => ' ') & Role_Note);
                        end if;
                     end;
                  end if;
               end loop;
            end loop;
         end;
      end if;

      if Item.Description.Last >= Item.Description.First then
         Put_Line ("");
         Put_Line (Value (Item, Item.Description));
      end if;

      if Item.Help_Footer.Last >= Item.Help_Footer.First then
         Put_Line ("");
         Put_Line (Value (Item, Item.Help_Footer));
      end if;
   end Put_Help;

   -----------------
   -- Put_Version --
   -----------------

   procedure Put_Version (Item : Signature) is
   begin
      Put_Line (Value (Item, Item.Name)
                & " (" & Value (Item, Item.Title) & ") "
                & Value (Item, Item.Version));
      if Item.Copyright.Last >= Item.Copyright.First then
         Put_Line (Value (Item, Item.Copyright));
      end if;
      if Item.License.Last >= Item.License.First then
         Put_Line (Value (Item, Item.License));
      end if;
      if Item.Authors.Last >= Item.Authors.First then
         Put_Line ("");
         Put_Line ("Written by " & Value (Item, Item.Authors) & ".");
      end if;
   end Put_Version;

end Rose.Command_Signatures.Help;
