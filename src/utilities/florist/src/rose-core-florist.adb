with Ada.Characters.Handling;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with System.Storage_Elements;

with DCF.Streams;
with Zip_Trees;

with Rose.Capabilities;
with Rose.Command_Line;
with Rose.Command_Signatures;
with Rose.Find_Elf_Section;
with Rose.Packages.Manifests;
with Rose.Packages.Versions;

with Rose.Interfaces.Streams.Releasable_Reader.Client;

procedure Rose.Core.Florist
  (System_Packages_Service : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   Action                  : String;
   Name                    : String := "";
   Archive                 : in out
     Rose.Interfaces.Files.File.File_Object'Class;
   Yes                     : Boolean := False;
   Input                   : in out
     Rose.Interfaces.Streams.Reader.Reader_Object'Class)
is

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type Zip_Trees.Node_Id;

   package Manifests renames Rose.Packages.Manifests;
   package Versions renames Rose.Packages.Versions;
   package Signatures renames Rose.Command_Signatures;
   use type Signatures.Argument_Mode;

   type Bytes_Access is access Ada.Streams.Stream_Element_Array;
   type Signature_Access is access Signatures.Signature;
   type Array_Stream_Access is access all DCF.Streams.Array_Zipstream;
   --  Bytes_Access is declared here, deeper than DCF.Streams, so the
   --  stream over the archive's bytes is allocated with a type at the
   --  same level, and lives until florist ends.

   Read_Size : constant := 8192;

   type Installed_Record is
      record
         Name    : Unbounded_String;
         Major   : Unbounded_String;
         Version : Unbounded_String;
      end record;

   type Installed_Array is array (Positive range <>) of Installed_Record;

   procedure Fail (Message : String)
     with No_Return;
   --  Fail the command with Message, which the shell shows.

   procedure Install;
   --  florist install --archive ARCHIVE.

   function Installed return Installed_Array;
   --  The packages that the system's layer has, in its order.

   procedure List;
   --  florist list.

   function Lower (Text : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Needed_By (Package_Name, Major : String) return String;
   --  The packages that need Package_Name in Major, as "A 1, B 2", or ""
   --  if none do.

   procedure Remove;
   --  florist remove NAME[@MAJOR].

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   -------------
   -- Install --
   -------------

   procedure Install is

      Archive_Bytes : Bytes_Access;
      Stream        : DCF.Streams.Zipstream_Class_Access;
      Tree          : Zip_Trees.Zip_Tree;

      function Answer_Is_Yes return Boolean;
      --  Ask whether to install, and read a line from Input: True if it
      --  starts with y or Y.

      function Entry_Bytes (Path : String) return Bytes_Access;
      --  The bytes of the archive's entry Path, such as bin/kilo, or null
      --  if it has none.

      function Entry_Text (Path : String) return String;
      --  The archive's entry Path, as text, or "" if it has none.

      procedure Read_Archive;
      --  Read Archive into Archive_Bytes, and load Tree from them.

      procedure Show_Command (Command : String);
      --  Write what the command Command can reach: its arguments, its
      --  roles and the categories of its categorised roles, from the
      --  metadata in its executable, and its caps file, if it has one.

      -------------------
      -- Answer_Is_Yes --
      -------------------

      function Answer_Is_Yes return Boolean is
         Buffer : Ada.Streams.Stream_Element_Array (1 .. 64);
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         Ada.Text_IO.Put ("Install it? [y/N] ");
         Ada.Text_IO.Flush;
         if Input.Reader_Cap = Rose.Capabilities.Null_Capability then
            return False;
         end if;
         Input.Read (Buffer, Last);
         Ada.Text_IO.New_Line;
         for I in Buffer'First .. Last loop
            declare
               Ch : constant Character :=
                 Character'Val (Natural (Buffer (I)));
            begin
               if Ch = 'y' or else Ch = 'Y' then
                  return True;
               elsif Ch /= ' ' then
                  return False;
               end if;
            end;
         end loop;
         return False;
      end Answer_Is_Yes;

      -----------------
      -- Entry_Bytes --
      -----------------

      function Entry_Bytes (Path : String) return Bytes_Access is
         Node  : Zip_Trees.Node_Id := Zip_Trees.Root;
         First : Positive := Path'First;
      begin
         for I in Path'Range loop
            if Path (I) = '/' or else I = Path'Last then
               declare
                  Part : constant String :=
                    Path (First .. (if Path (I) = '/' then I - 1 else I));
               begin
                  if Node = Zip_Trees.No_Node
                    or else not Tree.Is_Directory (Node)
                  then
                     return null;
                  end if;
                  Node := Tree.Find (Node, Part);
               end;
               First := I + 1;
            end if;
         end loop;

         if Node = Zip_Trees.No_Node or else Tree.Is_Directory (Node) then
            return null;
         end if;

         declare
            Size   : constant Ada.Streams.Stream_Element_Offset :=
              Ada.Streams.Stream_Element_Offset (Tree.Size (Node));
            Bytes  : constant Bytes_Access :=
              new Ada.Streams.Stream_Element_Array (1 .. Size);
            Next   : Ada.Streams.Stream_Element_Offset := 1;
            Last   : Ada.Streams.Stream_Element_Offset;
            Reader : Zip_Trees.File_Reader;
         begin
            Reader.Open (Tree, Node);
            while Next <= Size loop
               Reader.Read (Bytes (Next .. Size), Last);
               exit when Last < Next;
               Next := Last + 1;
            end loop;
            Reader.Close;
            if Next <= Size then
               Fail ("the archive's " & Path & " ends early");
            end if;
            return Bytes;
         end;
      end Entry_Bytes;

      ----------------
      -- Entry_Text --
      ----------------

      function Entry_Text (Path : String) return String is
         Bytes : constant Bytes_Access := Entry_Bytes (Path);
      begin
         if Bytes = null then
            return "";
         end if;
         return Text : String (1 .. Natural (Bytes'Length)) do
            for I in Text'Range loop
               Text (I) := Character'Val
                 (Natural (Bytes (Bytes'First
                    + Ada.Streams.Stream_Element_Offset (I - 1))));
            end loop;
         end return;
      end Entry_Text;

      ------------------
      -- Read_Archive --
      ------------------

      procedure Read_Archive is
         Size   : constant Ada.Streams.Stream_Element_Offset :=
           Ada.Streams.Stream_Element_Offset (Archive.Size);
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := Archive.Open_Reader;
         Next   : Ada.Streams.Stream_Element_Offset := 1;
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         Archive_Bytes := new Ada.Streams.Stream_Element_Array (1 .. Size);
         while Next <= Size loop
            Reader.Read
              (Archive_Bytes
                 (Next .. Ada.Streams.Stream_Element_Offset'Min
                    (Size, Next + Read_Size - 1)),
               Last);
            exit when Last < Next;
            Next := Last + 1;
         end loop;
         Rose.Interfaces.Streams.Releasable_Reader.Client.Close
           (Rose.Interfaces.Streams.Releasable_Reader.Client
              .Releasable_Reader_Client (Reader));
         if Next <= Size then
            Fail ("the archive ends early");
         end if;

         declare
            Array_Stream : constant Array_Stream_Access :=
              new DCF.Streams.Array_Zipstream (Archive_Bytes);
         begin
            Stream := Array_Stream.all'Unchecked_Access;
         end;
         begin
            Tree.Load (Stream);
         exception
            when Zip_Trees.Not_A_Tree =>
               Fail ("the archive isn't a zip archive");
         end;
      end Read_Archive;

      ------------------
      -- Show_Command --
      ------------------

      procedure Show_Command (Command : String) is
         use System.Storage_Elements;

         Image : constant Bytes_Access := Entry_Bytes ("bin/" & Command);

         procedure Read
           (Offset : Storage_Count;
            Data   : out Storage_Array;
            Valid  : out Boolean);
         --  Data from Image, starting at Offset.

         ----------
         -- Read --
         ----------

         procedure Read
           (Offset : Storage_Count;
            Data   : out Storage_Array;
            Valid  : out Boolean)
         is
            First : constant Ada.Streams.Stream_Element_Offset :=
              Image'First + Ada.Streams.Stream_Element_Offset (Offset);
         begin
            Data := [others => 0];
            if Offset > Storage_Count (Image'Length)
              or else Data'Length > Image'Last - First + 1
            then
               Valid := False;
               return;
            end if;
            for I in Data'Range loop
               Data (I) := Storage_Element
                 (Image (First + Ada.Streams.Stream_Element_Offset
                           (I - Data'First)));
            end loop;
            Valid := True;
         end Read;

         procedure Find is new Rose.Find_Elf_Section (Read);

         Offset : Storage_Count;
         Length : Storage_Count;
         Found  : Boolean;
      begin
         if Image = null then
            Fail ("the archive has no bin/" & Command);
         end if;

         Find (".rose_command", Offset, Length, Found);
         if not Found
           or else Offset + Length > Storage_Count (Image'Length)
         then
            Ada.Text_IO.Put_Line
              ("  command " & Command & ": no signature in its executable");
            return;
         end if;

         declare
            Count : constant Natural :=
              Natural'Min (Natural (Length), Signatures.Max_Text);
            Text  : String (1 .. Count);
            Item  : constant Signature_Access := new Signatures.Signature;
         begin
            for I in Text'Range loop
               Text (I) := Character'Val
                 (Natural (Image (Image'First
                    + Ada.Streams.Stream_Element_Offset (Offset)
                    + Ada.Streams.Stream_Element_Offset (I - 1))));
            end loop;
            Signatures.Parse (Text, Item.all);
            if not Item.Valid then
               Ada.Text_IO.Put_Line
                 ("  command " & Command & ": its signature can't be read");
               return;
            end if;

            Ada.Text_IO.Put_Line
              ("  command " & Command & ": "
               & Signatures.Value (Item.all, Item.Summary));

            for I in 1 .. Item.Argument_Count loop
               declare
                  A : Signatures.Argument_Record renames Item.Arguments (I);
                  Type_Name : constant String :=
                    (case A.Of_Type is
                        when Signatures.Boolean_Type     => "Boolean",
                        when Signatures.Natural_Type     => "Natural",
                        when Signatures.Positive_Type    => "Positive",
                        when Signatures.String_Type      => "String",
                        when Signatures.String_List_Type => "String_List",
                        when Signatures.Interface_Type   =>
                          Signatures.Value (Item.all, A.Interface_Name));
               begin
                  if not A.Is_View then
                     Ada.Text_IO.Put_Line
                       ("    argument "
                        & Signatures.Value (Item.all, A.Name) & " : "
                        & (if A.Mode = Signatures.Out_Mode
                           then "out " else "")
                        & Type_Name
                        & (if A.Has_Default
                           then " := " & Signatures.Value (Item.all, A.Default)
                           else ""));
                  end if;
               end;
            end loop;

            for I in 1 .. Item.Role_Cap_Count loop
               declare
                  R : Signatures.Role_Cap_Record renames Item.Role_Caps (I);
               begin
                  Ada.Text_IO.Put_Line
                    ("    role " & Signatures.Value (Item.all, R.Name)
                     & (if R.Optional then ", optional" else "")
                     & (if Signatures.Is_Categorised (R)
                        then ", category "
                        & Signatures.Value (Item.all, R.Category)
                        else ""));
               end;
            end loop;
         end;

         declare
            Caps : constant String :=
              Entry_Text ("bin/" & Command & ".caps");
            First : Positive := Caps'First;
         begin
            for I in Caps'Range loop
               if Caps (I) = ASCII.LF then
                  if I > First then
                     Ada.Text_IO.Put_Line
                       ("    installed " & Caps (First .. I - 1));
                  end if;
                  First := I + 1;
               end if;
            end loop;
         end;
      end Show_Command;

   begin
      if Archive.File_Cap = Rose.Capabilities.Null_Capability then
         if Name /= "" then
            Fail ("give the archive with --archive: florist install "
                  & "--archive " & Name
                  & " (installing by name comes with #2085)");
         end if;
         Fail ("no archive: give it with --archive PATH");
      end if;

      Read_Archive;

      declare
         Text     : constant String := Entry_Text ("manifest");
         Manifest : constant Manifests.Manifest :=
           Manifests.To_Manifest (Text);
      begin
         if Text = "" then
            Fail ("the archive has no manifest: it isn't a package");
         elsif not Manifests.Is_Valid (Manifest) then
            Fail ("the archive's manifest can't be read: "
                  & Manifests.Problem_Kind'Image
                    (Manifests.Problem (Manifest))
                  & " at line"
                  & Natural'Image (Manifests.Problem_Line (Manifest)));
         end if;

         declare
            Package_Name : constant String :=
              Manifests.Package_Name (Manifest);
            Version      : constant String := Manifests.Version (Manifest);
            Major        : constant String := Versions.Major_Of (Version);
            Have         : constant Installed_Array := Installed;
            Missing      : Unbounded_String;
         begin
            Ada.Text_IO.Put_Line
              (Package_Name & " " & Version & ", major " & Major
               & ", for " & Manifests.Target (Manifest));

            for H of Have loop
               if To_String (H.Name) = Package_Name
                 and then To_String (H.Major) = Major
               then
                  Ada.Text_IO.Put_Line
                    ("  replaces " & To_String (H.Version));
               end if;
            end loop;

            for N in 1 .. Manifests.Needs_Count (Manifest) loop
               declare
                  Need_Name    : constant String :=
                    Manifests.Needs_Package (Manifest, N);
                  Need_Major   : constant String :=
                    Manifests.Needs_Major (Manifest, N);
                  Need_Version : constant String :=
                    Manifests.Needs_Version (Manifest, N);
                  Met          : Boolean := False;
               begin
                  for H of Have loop
                     if To_String (H.Name) = Need_Name
                       and then To_String (H.Major) = Need_Major
                       and then Versions.Is_Version (To_String (H.Version))
                       and then not Versions.Earlier
                         (To_String (H.Version), Need_Version)
                     then
                        Met := True;
                        Ada.Text_IO.Put_Line
                          ("  needs " & Need_Name & " " & Need_Major
                           & ", at least " & Need_Version
                           & ": " & To_String (H.Version)
                           & " is installed");
                     end if;
                  end loop;
                  if not Met then
                     if Missing /= Null_Unbounded_String then
                        Append (Missing, "; ");
                     end if;
                     Append
                       (Missing,
                        Need_Name & " " & Need_Major & ", at least "
                        & Need_Version);
                  end if;
               end;
            end loop;

            if Missing /= Null_Unbounded_String then
               Fail (Package_Name & " needs what isn't installed: "
                     & To_String (Missing));
            end if;

            for C in 1 .. Manifests.Command_Count (Manifest) loop
               Show_Command (Manifests.Command_Name (Manifest, C));
            end loop;

            if not Yes and then not Answer_Is_Yes then
               Fail (Package_Name & " " & Version & " was not installed");
            end if;

            begin
               System_Packages_Service.Install (Archive);
            exception
               when E : others =>
                  Fail ("the packages server refused "
                        & Package_Name & " " & Version & ": "
                        & Ada.Exceptions.Exception_Message (E));
            end;

            Ada.Text_IO.Put_Line
              ("installed " & Package_Name & " " & Version);
         end;
      end;
   end Install;

   ---------------
   -- Installed --
   ---------------

   function Installed return Installed_Array is

      function From (Position : Positive) return Installed_Array;
      --  The packages from Position on.

      ----------
      -- From --
      ----------

      function From (Position : Positive) return Installed_Array is
         Line : constant String :=
           System_Packages_Service.Installed_At (Position);
         First_Space  : Natural := 0;
         Second_Space : Natural := 0;
      begin
         if Line = "" then
            return [];
         end if;
         for I in Line'Range loop
            if Line (I) = ' ' then
               if First_Space = 0 then
                  First_Space := I;
               elsif Second_Space = 0 then
                  Second_Space := I;
               end if;
            end if;
         end loop;
         if Second_Space = 0 then
            return From (Position + 1);
         end if;
         return Installed_Record'
           (Name    => To_Unbounded_String
                         (Line (Line'First .. First_Space - 1)),
            Major   => To_Unbounded_String
                         (Line (First_Space + 1 .. Second_Space - 1)),
            Version => To_Unbounded_String
                         (Line (Second_Space + 1 .. Line'Last)))
           & From (Position + 1);
      end From;

   begin
      return From (1);
   end Installed;

   ----------
   -- List --
   ----------

   procedure List is
      Have : constant Installed_Array := Installed;
   begin
      if Have'Length = 0 then
         Ada.Text_IO.Put_Line ("no packages are installed");
         return;
      end if;

      for H of Have loop
         declare
            Needers : constant String :=
              Needed_By (To_String (H.Name), To_String (H.Major));
         begin
            Ada.Text_IO.Put_Line
              (To_String (H.Name) & " " & To_String (H.Major) & " "
               & To_String (H.Version)
               & (if Needers = ""
                  then ", nothing needs it"
                  else ", needed by " & Needers));
         end;
      end loop;
   end List;

   ---------------
   -- Needed_By --
   ---------------

   function Needed_By (Package_Name, Major : String) return String is
      Wanted   : constant String :=
                   " " & Lower (Package_Name) & " " & Lower (Major);
      Result   : Unbounded_String;
      Position : Positive := 1;
   begin
      loop
         declare
            Need  : constant String :=
                      System_Packages_Service.Need_At (Position);
            Space : Natural := 0;
            Count : Natural := 0;
         begin
            exit when Need = "";

            --  "<name> <major> <needed name> <needed major>": the
            --  needer is the text before the second space.

            for I in Need'Range loop
               if Need (I) = ' ' then
                  Count := Count + 1;
                  if Count = 2 then
                     Space := I;
                     exit;
                  end if;
               end if;
            end loop;

            if Space > 0
              and then Lower (Need (Space .. Need'Last)) = Wanted
            then
               if Result /= Null_Unbounded_String then
                  Append (Result, ", ");
               end if;
               Append (Result, Need (Need'First .. Space - 1));
            end if;
         end;
         Position := Position + 1;
      end loop;
      return To_String (Result);
   end Needed_By;

   ------------
   -- Remove --
   ------------

   procedure Remove is
      At_Sign  : Natural := 0;
   begin
      if Name = "" then
         Fail ("remove needs a package's name, as florist remove kilo");
      end if;

      for I in Name'Range loop
         if Name (I) = '@' then
            At_Sign := I;
         end if;
      end loop;

      declare
         Wanted       : constant String :=
           Lower (if At_Sign = 0 then Name
                  else Name (Name'First .. At_Sign - 1));
         Wanted_Major : constant String :=
           (if At_Sign = 0 then "" else Name (At_Sign + 1 .. Name'Last));
         Have         : constant Installed_Array := Installed;
         Matches      : Unbounded_String;
         Majors       : Unbounded_String;
         Match_Name   : Unbounded_String;
         Match_Major  : Unbounded_String;
         Names        : Natural := 0;
         Count        : Natural := 0;

         function Last_Part (Full : String) return String;
         --  The part of Full after its last dot.

         ---------------
         -- Last_Part --
         ---------------

         function Last_Part (Full : String) return String is
         begin
            for I in reverse Full'Range loop
               if Full (I) = '.' then
                  return Full (I + 1 .. Full'Last);
               end if;
            end loop;
            return Full;
         end Last_Part;

      begin
         for H of Have loop
            declare
               Full : constant String := To_String (H.Name);
            begin
               if (Lower (Full) = Wanted
                   or else Lower (Last_Part (Full)) = Wanted)
                 and then (Wanted_Major = ""
                           or else To_String (H.Major) = Wanted_Major)
               then
                  if Full /= To_String (Match_Name) then
                     Names := Names + 1;
                     if Matches /= Null_Unbounded_String then
                        Append (Matches, ", ");
                     end if;
                     Append (Matches, Full);
                  end if;
                  if Majors /= Null_Unbounded_String then
                     Append (Majors, ", ");
                  end if;
                  Append (Majors, To_String (H.Major));
                  Match_Name := H.Name;
                  Match_Major := H.Major;
                  Count := Count + 1;
               end if;
            end;
         end loop;

         if Count = 0 then
            Fail ("no package " & Name & " is installed");
         elsif Names > 1 then
            Fail (Name & " could be " & To_String (Matches)
                  & ": name one in full");
         elsif Count > 1 then
            Fail (To_String (Match_Name) & " has majors "
                  & To_String (Majors) & " installed: name one, as "
                  & Name & "@" & To_String (Match_Major));
         end if;

         declare
            Package_Name : constant String := To_String (Match_Name);
            Major        : constant String := To_String (Match_Major);
            Needers      : constant String :=
              Needed_By (Package_Name, Major);
         begin
            if Needers /= "" then
               Fail (Package_Name & " " & Major & " is needed by "
                     & Needers & ", so it isn't removed");
            end if;

            begin
               System_Packages_Service.Remove (Package_Name, Major);
            exception
               when E : others =>
                  Fail ("the packages server refused to remove "
                        & Package_Name & " " & Major & ": "
                        & Ada.Exceptions.Exception_Message (E));
            end;

            Ada.Text_IO.Put_Line ("removed " & Package_Name & " " & Major);
         end;
      end;
   end Remove;

begin
   if System_Packages_Service.Maintenance_Cap
     = Rose.Capabilities.Null_Capability
   then
      Fail ("no packages to work on: run it as sudo packages florist "
            & "for the system's packages (each user's own packages come "
            & "with #2083)");
   end if;

   if Action = "install" then
      Install;
   elsif Action = "remove" then
      Remove;
   elsif Action = "list" then
      List;
   else
      Fail ("unknown action " & Action & ": install, remove or list");
   end if;
end Rose.Core.Florist;
