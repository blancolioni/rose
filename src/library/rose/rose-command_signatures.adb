package body Rose.Command_Signatures is

   function Lower (Ch : Character) return Character
   is (if Ch in 'A' .. 'Z'
       then Character'Val (Character'Pos (Ch) + 32)
       else Ch);

   --  The number at the start of Text, or zero.

   function First_Word
     (Text  : String;
      Field : Slice)
      return Slice;
   --  The first word of Field, a slice of Text.

   --------------
   -- Cap_Name --
   --------------

   function Cap_Name
     (Item      : Signature;
      Cap_Index : Natural)
      return String
   is
   begin
      for Member of Item.Members (1 .. Item.Member_Count) loop
         if Member.Cap_Index = Cap_Index then
            return Value (Item, Member.Name);
         end if;
      end loop;
      for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
         if Argument.Place = Cap_Place and then Argument.Index = Cap_Index
         then
            return Value (Item, Argument.Name);
         end if;
         if Argument.Has_Interrupt and then Argument.Interrupt_Cap = Cap_Index
         then
            return Value (Item, Argument.Name) & "'Interrupt";
         end if;
      end loop;
      return "";
   end Cap_Name;

   -------------
   -- Carried --
   -------------

   function Carried
     (Item     : Signature;
      Argument : Argument_Record)
      return String
   is (Value (Item, First_Word (Item.Text, Argument.Carries)));

   ----------------
   -- First_Word --
   ----------------

   function First_Word
     (Text  : String;
      Field : Slice)
      return Slice
   is
   begin
      for I in Field.First .. Field.Last loop
         if Text (I) = ' ' then
            return (Field.First, I - 1);
         end if;
      end loop;
      return Field;
   end First_Word;

   function Starts
     (Text   : String;
      Prefix : String)
      return Boolean
   is (Text'Length > Prefix'Length
       and then Text (Text'First .. Text'First + Prefix'Length - 1)
                  = Prefix);


   -----------
   -- Parse --
   -----------

   procedure Parse
     (Text   : String;
      Result : out Signature)
   is
      Line_First : Positive;
      Current    : Natural := 0;
      --  The argument that the argument lines are about.

      Malformed : Boolean := False;
      --  Whether a line can't be read: a number that doesn't fit in a
      --  Natural, or a short name that isn't one character. The metadata
      --  is then refused, since petal and florist read metadata that
      --  nobody has checked (#2340).

      function To_Natural (Text : String) return Natural;
      --  The number that Text starts with, or 0 if it starts with no
      --  digit. One that doesn't fit in a Natural sets Malformed.

      function After
        (Text   : String;
         Prefix : String)
         return Natural
      is (To_Natural (Text (Text'First + Prefix'Length .. Text'Last)));
      --  The number after Prefix in Text, which Starts with it.

      procedure Line (First, Last : Positive);
      --  Take in the line Result.Text (First .. Last).

      ----------
      -- Line --
      ----------

      procedure Line (First, Last : Positive) is
         Space : Natural := 0;
      begin
         for I in First .. Last loop
            if Result.Text (I) = ' ' then
               Space := I;
               exit;
            end if;
         end loop;

         if Space = 0 then
            return;
         end if;

         declare
            Key   : constant String := Result.Text (First .. Space - 1);
            Field : constant Slice := (Space + 1, Last);
            Item  : String renames Result.Text (Space + 1 .. Last);
         begin
            if Key = "rose-command" then
               Result.Valid := Item = "1";
            elsif Key = "name" then
               Result.Name := Field;
            elsif Key = "package" then
               Result.Package_Name := Field;
            elsif Key = "title" then
               Result.Title := Field;
            elsif Key = "version" then
               Result.Version := Field;
            elsif Key = "copyright" then
               Result.Copyright := Field;
            elsif Key = "authors" then
               Result.Authors := Field;
            elsif Key = "license" then
               Result.License := Field;
            elsif Key = "help-footer" then
               Result.Help_Footer := Field;
            elsif Key = "summary" then
               Result.Summary := Field;
            elsif Key = "description" then
               Result.Description := Field;
            elsif Key = "parameter" then
               --  "parameter T", or "parameter T Bound" (idle#142).
               Result.Type_Parameter := First_Word (Result.Text, Field);
               if Result.Type_Parameter.Last < Field.Last then
                  Result.Bound := (Result.Type_Parameter.Last + 2, Field.Last);
               end if;
            elsif Key = "stream" then
               if Result.Stream_Count < Max_Streams then
                  Result.Stream_Count := Result.Stream_Count + 1;
                  declare
                     Stream : Stream_Record renames
                       Result.Streams (Result.Stream_Count);
                     Words  : Natural := 0;
                     Start  : Positive := Field.First;
                  begin
                     Stream := (others => <>);
                     if Starts (Item, "input ") then
                        Stream.Kind := Input_Stream;
                        Stream.Cap_Index := After (Item, "input ");
                     elsif Starts (Item, "output ") then
                        Stream.Kind := Output_Stream;
                        Stream.Cap_Index := After (Item, "output ");
                     elsif Starts (Item, "error ") then
                        Stream.Kind := Error_Stream;
                        Stream.Cap_Index := After (Item, "error ");
                     else
                        Result.Stream_Count := Result.Stream_Count - 1;
                     end if;

                     --  "stream output 0 Core.Files.File_Info 16#...#":
                     --  the third word, if there is one, is the record the
                     --  stream carries (#1216).

                     for I in Field.First .. Field.Last + 1 loop
                        if I > Field.Last or else Result.Text (I) = ' ' then
                           Words := Words + 1;
                           if Words = 3 and then I > Start then
                              Stream.Record_Name := (Start, I - 1);
                           end if;
                           Start := I + 1;
                        end if;
                     end loop;

                     --  "stream output 1 Code_Point" is text (#1724).

                     if Value (Result, Stream.Record_Name) = Code_Point_Name
                     then
                        Stream.Record_Name := (others => <>);
                        Stream.Code_Points := True;
                     end if;
                  end;
               end if;
            elsif Key = "member" then
               --  "member <name> <index>" (ADR 0052).

               if Result.Member_Count < Max_Role_Caps then
                  Result.Member_Count := Result.Member_Count + 1;
                  declare
                     Name : constant Slice := First_Word (Result.Text, Field);
                  begin
                     Result.Members (Result.Member_Count) :=
                       (Name      => Name,
                        Cap_Index =>
                          (if Name.Last + 2 <= Field.Last
                           then To_Natural
                                  (Result.Text (Name.Last + 2 .. Field.Last))
                           else 0));
                  end;
               end if;
            elsif Key = "system" or else Key = "cap" then
               if Result.Role_Cap_Count < Max_Role_Caps then
                  Result.Role_Cap_Count := Result.Role_Cap_Count + 1;
                  declare
                     Role      : Role_Cap_Record renames
                       Result.Role_Caps (Result.Role_Cap_Count);
                     Name_Last : Natural := Field.Last;
                     Number    : Positive := Field.First;
                  begin
                     --  Petal parses each command into the same Signature,
                     --  so the record starts again: a category, optional
                     --  or library left by the last command's role at this
                     --  index would otherwise be this role's (#2082).

                     Role := (others => <>);

                     --  "system <name> <index>", or "cap <role> <interface>
                     --  <index>": the name is the first word, and the index
                     --  the last.

                     for I in Field.First .. Field.Last loop
                        if Result.Text (I) = ' ' then
                           if Name_Last = Field.Last then
                              Name_Last := I - 1;
                           end if;
                           Number := I + 1;
                        end if;
                     end loop;

                     Role.Name := (Field.First, Name_Last);
                     Role.Cap_Index :=
                       To_Natural (Result.Text (Number .. Field.Last));

                     --  A cap line's interface is the words between the
                     --  name and the index (#1038).

                     if Key = "cap" and then Number - 2 >= Name_Last + 2 then
                        Role.Interface_Name := (Name_Last + 2, Number - 2);
                     end if;
                     declare
                        Name : String renames
                          Result.Text (Field.First .. Name_Last);
                     begin
                        Role.Kind :=
                          (if Key = "system" and then Name = "create-endpoint"
                           then Create_Endpoint_Cap
                           elsif Key = "system" and then Name = "delete-cap"
                           then Delete_Cap
                           elsif Key = "system" and then Name = "rescind-cap"
                           then Rescind_Cap
                           elsif Key = "system"
                             and then Name = "handle-signal"
                           then Handle_Signal_Cap
                           elsif Key = "cap" and then Name = "Find_Command"
                           then Find_Command_Cap
                           elsif Key = "cap" and then Name = "Console"
                           then Console_Cap
                           elsif Key = "cap"
                             and then Name = "Clock_Service"
                           then Clock_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Storage_Service"
                           then Storage_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Screen_Service"
                           then Screen_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Create_Signal"
                           then Create_Signal_Cap
                           elsif Key = "cap"
                             and then Name = "Cap_Set_Service"
                           then Cap_Set_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Replace_Process"
                           then Replace_Process_Cap
                           elsif Key = "cap"
                             and then Name = "Timer_Service"
                           then Timer_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Remote_Hosts_Service"
                           then Remote_Hosts_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Status_Service"
                           then Status_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Resolver_Service"
                           then Resolver_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Http_Service"
                           then Http_Service_Cap
                           elsif Key = "cap"
                             and then Name = "System_Statistics_Service"
                           then System_Statistics_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Session_Observer_Service"
                           then Session_Observer_Service_Cap
                           elsif Key = "cap"
                             and then Name = "User_Observer_Service"
                           then User_Observer_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Session_Tracer_Service"
                           then Session_Tracer_Service_Cap
                           elsif Key = "cap"
                             and then Name = "User_Tracer_Service"
                           then User_Tracer_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Window_Service"
                           then Window_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Surface_Service"
                           then Surface_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Interpreter_Service"
                           then Interpreter_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Zone_Service"
                           then Zone_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Zones_Service"
                           then Zones_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Random_Service"
                           then Random_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Installed_Service"
                           then Installed_Service_Cap
                           elsif Key = "cap"
                             and then Name = "User_Packages"
                           then User_Packages_Cap
                           elsif Key = "cap"
                             and then Name = "Sink_Service"
                           then Sink_Service_Cap
                           elsif Key = "cap"
                             and then Name = "Package_State"
                           then Package_State_Cap
                           elsif Key = "cap"
                             and then Name = "Package_Library"
                           then Package_Library_Cap
                           elsif Key = "cap"
                             and then Name = "Previous_Package_State"
                           then Previous_Package_State_Cap
                           elsif Key = "cap"
                             and then Name = "Current_Directory"
                           then Current_Directory_Cap
                           elsif Key = "cap"
                             and then Name = "Current_Fixed_Directory"
                           then Current_Fixed_Directory_Cap
                           elsif Key = "cap"
                             and then Name = "Current_Writable_Directory"
                           then Current_Writable_Directory_Cap
                           elsif Key = "cap"
                             and then Name = "Named_Directories"
                           then Named_Directories_Cap
                           else Other_Role_Cap);
                     end;
                  end;
               end if;
            elsif Key = "category" then
               --  "category <role> <category>": for the role of that name.
               --  The role is named with its group, Time.Clock_Service,
               --  and its member by the last part, Clock_Service (Rose
               --  ADR 0034).

               for I in Field.First .. Field.Last loop
                  if Result.Text (I) = ' ' then
                     declare
                        Start : Positive := Field.First;
                     begin
                        for J in Field.First .. I - 1 loop
                           if Result.Text (J) = '.' then
                              Start := J + 1;
                           end if;
                        end loop;

                        for Role of
                          Result.Role_Caps (1 .. Result.Role_Cap_Count)
                        loop
                           if Result.Text (Role.Name.First .. Role.Name.Last)
                             = Result.Text (Start .. I - 1)
                           then
                              Role.Category := (I + 1, Field.Last);
                           end if;
                        end loop;
                     end;
                     exit;
                  end if;
               end loop;
            elsif Key = "optional" then
               --  "optional <role>", after the role's category line: a
               --  categorised role that the command can run without. The
               --  role is named as in a category line.

               declare
                  Start : Positive := Field.First;
               begin
                  for J in Field.First .. Field.Last loop
                     if Result.Text (J) = '.' then
                        Start := J + 1;
                     end if;
                  end loop;

                  for Role of Result.Role_Caps (1 .. Result.Role_Cap_Count)
                  loop
                     if Result.Text (Role.Name.First .. Role.Name.Last)
                       = Result.Text (Start .. Field.Last)
                     then
                        Role.Optional := True;
                     end if;
                  end loop;
               end;
            elsif Key = "library" then
               --  "library <role> <package>", after the member's cap line:
               --  a library role (ADR 0062), which petal binds to the
               --  package's directory in the library. The role is named as
               --  in a category line. A role that names a major has it
               --  after the package, "library <role> <package> <major>"
               --  (ADR 0077, section 9; idle#185, #2078).

               for I in Field.First .. Field.Last loop
                  if Result.Text (I) = ' ' then
                     declare
                        Start : Positive := Field.First;
                     begin
                        for J in Field.First .. I - 1 loop
                           if Result.Text (J) = '.' then
                              Start := J + 1;
                           end if;
                        end loop;

                        for Role of
                          Result.Role_Caps (1 .. Result.Role_Cap_Count)
                        loop
                           if Result.Text (Role.Name.First .. Role.Name.Last)
                             = Result.Text (Start .. I - 1)
                           then
                              Role.Kind := Library_Role_Cap;
                              Role.Library := (I + 1, Field.Last);
                              Role.Major := (1, 0);
                              for K in I + 1 .. Field.Last loop
                                 if Result.Text (K) = ' ' then
                                    Role.Library := (I + 1, K - 1);
                                    Role.Major := (K + 1, Field.Last);
                                    exit;
                                 end if;
                              end loop;
                           end if;
                        end loop;
                     end;
                     exit;
                  end if;
               end loop;
            elsif Key = "argument" then
               if Result.Argument_Count < Max_Arguments then
                  Result.Argument_Count := Result.Argument_Count + 1;
                  Current := Result.Argument_Count;
                  Result.Arguments (Current) := (Name => Field, others => <>);
               else
                  Current := 0;
               end if;
            elsif Current > 0 then
               declare
                  Argument : Argument_Record renames
                    Result.Arguments (Current);
               begin
                  if Key = "type" then
                     Argument.Of_Type :=
                       (if Item = "Boolean" then Boolean_Type
                        elsif Item = "Natural" then Natural_Type
                        elsif Item = "Positive" then Positive_Type
                        elsif Item = "String_List" then String_List_Type
                        elsif Starts (Item, "interface ")
                        then Interface_Type
                        else String_Type);
                     if Argument.Of_Type = Interface_Type then
                        Argument.Interface_Name :=
                          (Field.First + 10, Field.Last);
                     end if;
                  elsif Key = "mode" then
                     Argument.Mode :=
                       (if Item = "out" then Out_Mode else In_Mode);
                  elsif Key = "carries" then

                     --  "carries Code_Point" is text (#1724).

                     if Value (Result, First_Word (Result.Text, Field))
                       = Code_Point_Name
                     then
                        Argument.Carries := (others => <>);
                        Argument.Carries_Code_Points := True;
                     else
                        Argument.Carries := Field;
                     end if;
                  elsif Key = "field" then
                     Argument.Field_Of := Field;
                  elsif Key = "view" then
                     Argument.Is_View := True;
                  elsif Key = "as-interface" then
                     Argument.As_Interface := Item = "true";
                  elsif Key = "interrupt" then
                     if Starts (Item, "cap ") then
                        Argument.Has_Interrupt := True;
                        Argument.Interrupt_Cap := After (Item, "cap ");
                     end if;
                  elsif Key = "result" then
                     if Starts (Item, "cap ") then
                        Argument.Result_Cap := After (Item, "cap ");
                     end if;
                  elsif Key = "accepts" then

                     --  One of the later interfaces of a list. The
                     --  versioned and transactional lines after it are
                     --  its own (ADR 0012, section 6).

                     if Argument.Accept_Count < Max_Accepts then
                        Argument.Accept_Count := Argument.Accept_Count + 1;
                        Argument.Accepts (Argument.Accept_Count) :=
                          (Interface_Name => Field, Transactional => False);
                     end if;
                  elsif Key = "transactional" then
                     if Argument.Accept_Count > 0 then
                        Argument.Accepts (Argument.Accept_Count)
                          .Transactional := Item = "true";
                     else
                        Argument.Transactional := Item = "true";
                     end if;
                  elsif Key = "selector" then
                     if Starts (Item, "word ") then
                        Argument.Has_Selector := True;
                        Argument.Selector_Word := After (Item, "word ");
                     end if;
                  elsif Key = "place" then
                     if Starts (Item, "word ") then
                        Argument.Place := Word_Place;
                        Argument.Index := After (Item, "word ");
                     elsif Starts (Item, "item ") then
                        Argument.Place := Item_Place;
                        Argument.Index := After (Item, "item ");
                     elsif Starts (Item, "cap ") then
                        Argument.Place := Cap_Place;
                        Argument.Index := After (Item, "cap ");
                     elsif Starts (Item, "list ") then
                        --  list I word W
                        Argument.Place := List_Place;
                        Argument.Index := After (Item, "list ");
                        for I in reverse Item'Range loop
                           if Item (I) = ' ' then
                              Argument.Count_Word :=
                                To_Natural (Item (I + 1 .. Item'Last));
                              exit;
                           end if;
                        end loop;
                     end if;
                  elsif Key = "default" then
                     Argument.Has_Default := True;
                     Argument.Default := Field;
                  elsif Key = "short" then
                     if Item'Length = 1 then
                        Argument.Short_Name := Item (Item'First);
                     else
                        Malformed := True;
                     end if;
                  elsif Key = "short-value" then
                     Argument.Has_Short_Value := True;
                     Argument.Short_Value := Item = "True";
                  elsif Key = "help" then
                     Argument.Help := Field;
                  end if;
               end;
            end if;
         end;
      end Line;

      ----------------
      -- To_Natural --
      ----------------

      function To_Natural (Text : String) return Natural is
         Result : Natural := 0;
      begin
         for Ch of Text loop
            exit when Ch not in '0' .. '9';
            if Result > (Natural'Last - (Character'Pos (Ch) - 48)) / 10 then
               Malformed := True;
               return 0;
            end if;
            Result := Result * 10 + (Character'Pos (Ch) - 48);
         end loop;
         return Result;
      end To_Natural;

   begin
      --  Result can hold the signature of an earlier command, so a field
      --  that this command's metadata leaves out must be cleared.

      Result.Valid := False;
      Result.Type_Parameter := (others => <>);
      Result.Bound := (others => <>);
      Result.Name := (others => <>);
      Result.Package_Name := (others => <>);
      Result.Title := (others => <>);
      Result.Version := (others => <>);
      Result.Copyright := (others => <>);
      Result.Authors := (others => <>);
      Result.License := (others => <>);
      Result.Help_Footer := (others => <>);
      Result.Summary := (others => <>);
      Result.Description := (others => <>);
      Result.Length := Natural'Min (Text'Length, Max_Text);
      Result.Text (1 .. Result.Length) :=
        Text (Text'First .. Text'First + Result.Length - 1);
      Result.Argument_Count := 0;
      Result.Result_Count := 0;
      Result.Stream_Count := 0;
      Result.Role_Cap_Count := 0;
      Result.Member_Count := 0;

      Line_First := 1;
      for I in 1 .. Result.Length loop
         if Result.Text (I) = Character'Val (10) then
            if I > Line_First then
               Line (Line_First, I - 1);
            end if;
            Line_First := I + 1;
         end if;
      end loop;

      --  An out argument is returned, and never given: it moves from
      --  Arguments to Results, or is dropped if it isn't an interface.

      declare
         Kept : Natural := 0;
      begin
         for Index in 1 .. Result.Argument_Count loop
            declare
               Argument : constant Argument_Record :=
                 Result.Arguments (Index);
            begin
               if Argument.Mode = In_Mode then
                  Kept := Kept + 1;
                  Result.Arguments (Kept) := Argument;
               elsif Argument.Of_Type = Interface_Type
                 and then Result.Result_Count < Max_Results
               then
                  Result.Result_Count := Result.Result_Count + 1;
                  Result.Results (Result.Result_Count) :=
                    (Name           => Argument.Name,
                     Interface_Name => Argument.Interface_Name,
                     Cap_Index      => Argument.Result_Cap);
               end if;
            end;
         end loop;
         Result.Argument_Count := Kept;
      end;

      if Malformed then
         Result.Valid := False;
      end if;
   end Parse;

   ---------------
   -- Same_Name --
   ---------------

   function Same_Name
     (Item     : Signature;
      Argument : Argument_Record;
      Name     : String)
      return Boolean
   is
      Argument_Name : String renames
        Item.Text (Argument.Name.First .. Argument.Name.Last);
   begin
      if Name'Length /= Argument_Name'Length then
         return False;
      end if;

      for I in Name'Range loop
         declare
            Left  : constant Character :=
              (if Name (I) = '-' then '_' else Lower (Name (I)));
            Right : constant Character :=
              Lower (Argument_Name (I - Name'First + Argument_Name'First));
         begin
            if Left /= Right then
               return False;
            end if;
         end;
      end loop;
      return True;
   end Same_Name;

   -----------
   -- Value --
   -----------

   function Value
     (Item  : Signature;
      Field : Slice)
      return String
   is
      Result : String (1 .. Field.Last - Field.First + 1);
      Last   : Natural := 0;
      Index  : Positive := Field.First;
   begin
      while Index <= Field.Last loop
         Last := Last + 1;
         if Item.Text (Index) = '\' and then Index < Field.Last then
            Index := Index + 1;
            Result (Last) :=
              (if Item.Text (Index) = 'n' then Character'Val (10)
               else Item.Text (Index));
         else
            Result (Last) := Item.Text (Index);
         end if;
         Index := Index + 1;
      end loop;
      return Result (1 .. Last);
   end Value;

   --------------------
   -- Write_Manifest --
   --------------------

   procedure Write_Manifest
     (Item       : Signature;
      Cap_Count  : Natural;
      Word_Count : Natural;
      Manifest   : in out Rose.Launch_Manifests.Writer)
   is
      use Rose.Launch_Manifests;
      Strings_Written : Boolean := False;

      function Image (Index : Natural) return String;

      procedure Write_Strings;
      --  Name the string arguments, in the order of their items, once.

      -----------
      -- Image --
      -----------

      function Image (Index : Natural) return String is
         Text : constant String := Natural'Image (Index);
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Image;

      -------------------
      -- Write_Strings --
      -------------------

      procedure Write_Strings is
      begin
         if Strings_Written then
            return;
         end if;
         Strings_Written := True;
         for Item_Number in 1 .. Item.Argument_Count loop
            for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
               if Argument.Place = Item_Place
                 and then Argument.Index = Item_Number
               then
                  Add (Manifest, String_Entry, Value (Item, Argument.Name));
               end if;
            end loop;
         end loop;
      end Write_Strings;

   begin
      for Index in 0 .. Cap_Count - 1 loop
         declare
            Name : constant String := Cap_Name (Item, Index);
         begin
            Add (Manifest, Cap_Entry,
                 (if Name = "" then "Unnamed'Cap_" & Image (Index)
                  else Name));
         end;
      end loop;

      --  The words in order. A list's strings come after the others, so
      --  the others are named before the list is.

      for Word in 0 .. Word_Count - 1 loop
         declare
            Found : Boolean := False;
         begin
            for Argument of Item.Arguments (1 .. Item.Argument_Count) loop
               if Argument.Place = Word_Place and then Argument.Index = Word
               then
                  Add (Manifest, Word_Entry, Value (Item, Argument.Name));
                  Found := True;
               elsif Argument.Place = List_Place
                 and then Argument.Count_Word = Word
               then
                  Write_Strings;
                  Add (Manifest, List_Entry, Value (Item, Argument.Name));
                  Found := True;
               elsif Argument.Has_Selector
                 and then Argument.Selector_Word = Word
               then
                  Add (Manifest, Word_Entry,
                       Value (Item, Argument.Name) & "'Selector");
                  Found := True;
               end if;
               exit when Found;
            end loop;

            if not Found then
               Add (Manifest, Word_Entry, "Unnamed'Word_" & Image (Word));
            end if;
         end;
      end loop;

      Write_Strings;
   end Write_Manifest;

end Rose.Command_Signatures;
