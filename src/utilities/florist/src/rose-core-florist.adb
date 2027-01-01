with Ada.Characters.Handling;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;

with System.Storage_Elements;

with DCF.Streams;
with Zip_Trees;

with Florist_Build;

with Rose.Capabilities;
with Rose.Clock.Calendar;
with Rose.Command_Line;
with Rose.Command_Signatures;
with Rose.Configuration;
with Rose.Crypto.SHA_256;
with Rose.Find_Elf_Section;
with Rose.Interface_Level;
with Rose.Packages.Choices;
with Rose.Packages.Index_Checks;
with Rose.Packages.Indexes;
with Rose.Packages.Manifests;
with Rose.Packages.Requests;
with Rose.Packages.Signatures;
with Rose.Packages.Sources;
with Rose.Packages.Versions;
with Rose.Paths;

with Rose.Interfaces.Files.Scheme;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Releasable_Reader.Client;

procedure Rose.Core.Florist
  (System_Packages_Service : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   User_Packages           : in out
     Rose.Interfaces.Packages.Maintenance.Maintenance_Object'Class;
   Installed_Service       : in out
     Rose.Interfaces.Packages.Installed.Installed_Object'Class;
   Package_State           : in out
     Rose.Interfaces.Files.Writable_Directory.Writable_Directory_Object'Class;
   Package_Library         : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Http_Service            : in out
     Rose.Interfaces.Network.Http.Http_Object'Class;
   Remote_Hosts_Service    : in out
     Rose.Interfaces.Network.Remote_Hosts.Remote_Hosts_Object'Class;
   Resolver_Service        : in out
     Rose.Interfaces.Network.Resolver.Resolver_Object'Class;
   Clock_Service           : in out
     Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Action                  : String;
   Names                   : Rose.Command_Line.String_List;
   Archive                 : in out
     Rose.Interfaces.Files.File.File_Object'Class;
   Yes                     : Boolean := False;
   Input                   : in out
     Rose.Interfaces.Streams.Reader.Reader_Object'Class)
is

   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Rose.Clock
   --  (#1455).

   use Ada.Strings.Unbounded;
   use type Ada.Streams.Stream_Element_Offset;
   use type System.Storage_Elements.Storage_Array;
   use type System.Storage_Elements.Storage_Offset;
   use type Rose.Capabilities.Capability;
   use type Zip_Trees.Node_Id;
   use type Zip_Trees.Size_Type;

   For_User : constant Boolean :=
     System_Packages_Service.Maintenance_Cap
       = Rose.Capabilities.Null_Capability
     and then User_Packages.Maintenance_Cap
       /= Rose.Capabilities.Null_Capability;
   --  Florist works on the user's own packages, which the session gives
   --  as Packages.User_Packages (ADR 0077, section 3; #2083), unless it
   --  runs under sudo packages, which gives it the system's. The
   --  system's are then seen through Packages.Installed_Service.

   Name : constant String :=
     (if Rose.Command_Line.Length (Names) = 0 then ""
      else Rose.Command_Line.Element (Names, 1));
   --  The package that the action names, or "" if it names none: every
   --  action but florist search takes at most one, and florist search
   --  takes Names as its words (#2423).

   package Choices renames Rose.Packages.Choices;
   package Index_Checks renames Rose.Packages.Index_Checks;
   package Indexes renames Rose.Packages.Indexes;
   package Manifests renames Rose.Packages.Manifests;
   package Package_Signatures renames Rose.Packages.Signatures;
   package Sources renames Rose.Packages.Sources;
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

   Max_Download : constant := 64 * 1024 * 1024;
   --  The most bytes that florist holds of one thing: what it reads from
   --  a URL, an index or an archive, and an entry of an archive, whose
   --  size the archive claims before anything has checked it (#2340).

   System_Sources : constant String := "florist/settings/sources";
   --  The system's sources, in the package's library: the build
   --  installs them in //library/rose/core (ADR 0077, section 7;
   --  #2389).

   User_Sources : constant String := "settings/florist/sources";
   --  The user's own, in the package state, where a package's
   --  settings are overridden (ADR 0042, section 7).

   Max_Sources : constant := 16;
   Max_Keys    : constant := 8;
   --  The most sources that florist installs from, and the most keys of
   --  one source that it verifies an index with.

   type Source_Record is
      record
         Name        : Unbounded_String;
         Url         : Unbounded_String;
         Owner       : Unbounded_String;
         Keys        : Package_Signatures.Trusted_Key_Array (1 .. Max_Keys);
         Key_Count   : Natural := 0;
         Longest_Age : Natural := 0;
         Candidates  : Boolean := False;
      end record;
   --  A well-formed source: its name, its url, whose it is, "system" or
   --  "user", its keys, its longest age in days, or 0 if it gives none,
   --  and whether florist may choose its release candidates when a
   --  version isn't named (#2085).

   type Source_Array is array (1 .. Max_Sources) of Source_Record;

   Found       : Source_Array;
   Found_Count : Natural := 0;
   --  The sources that Read_Sources found, in the order that florist
   --  reads them.

   type Installed_Record is
      record
         Name    : Unbounded_String;
         Major   : Unbounded_String;
         Version : Unbounded_String;
         Everyone : Boolean := False;
      end record;
   --  An installed major. Everyone is True if it is the system's, and
   --  False if it is the user's own: under sudo packages, florist sees
   --  only the system's.

   type Installed_Array is array (Positive range <>) of Installed_Record;

   function Answer_Is_Yes (Question : String) return Boolean;
   --  Ask Question, and read a line from Input: True if it starts with y
   --  or Y.

   procedure Check_Needs;
   --  Write each need of the user's own packages that neither the user's
   --  packages nor the system's meet, with the two ways out: installing
   --  what is needed, or removing what needs it (#2086). The system's
   --  layer can't see the user's, so the system can remove a major that a
   --  user's package needs, or take it below the version that it needs.

   function Choose_Installed
     (Wanted       : String;
      Wanted_Major : String)
      return Installed_Record;
   --  The package of the layer that florist works on that Wanted names,
   --  in full, as Editor.Kilo, or by the last part of its name, as kilo,
   --  in any case, in Wanted_Major unless it is "". Fails, saying why, if
   --  none is installed, if Wanted could be two packages, or if two of its
   --  majors are and Wanted_Major is "".

   procedure Describe
     (From     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Manifest : out Unbounded_String);
   --  Check that From is a package's archive, write what it is, the
   --  version that it replaces, and what each of its commands can reach,
   --  and return its manifest's text.

   procedure Fail (Message : String)
     with No_Return;
   --  Fail the command with Message, which the shell shows.

   function Field
     (Line   : String;
      Number : Positive)
      return String;
   --  Field Number of Line, whose fields single spaces separate, or "" if
   --  it has fewer.

   procedure Hold;
   --  florist hold NAME@VERSION: hold NAME's major at VERSION, which is
   --  the version installed (ADR 0077, section 9; #2086).

   procedure Install
     (From : in out Rose.Interfaces.Files.File.File_Object'Class);
   --  florist install --archive ARCHIVE: install the package whose
   --  archive is From, if what it needs is installed.

   procedure Install_From_Sources;
   --  florist install [SOURCE:]NAME[@MAJOR|@VERSION]: choose a version in
   --  the sources' indexes (ADR 0077, sections 7, 9 and 10; #2390,
   --  #2085), and the versions of what it needs that isn't installed,
   --  or is installed at a version below the one needed, download their
   --  archives into the cache, and install them, what is needed first.
   --  florist update [NAME[@MAJOR]]: the same, for the newest version of
   --  each installed major of NAME, or of every package (ADR 0077,
   --  section 6; #2086). florist search [WORD...]: list the packages in
   --  the sources' indexes that every WORD matches (#2423).

   procedure Install_Package
     (From         : in out Rose.Interfaces.Files.File.File_Object'Class;
      Package_Name : String;
      Version      : String;
      Replacing    : String := "");
   --  Hand From to the packages server, which checks it again: to install
   --  it if Replacing is "", and to update the major from the version
   --  Replacing if not.

   function Installed return Installed_Array;
   --  The packages of the layer that florist works on, in its order, and
   --  then, for the user's, the system's.

   function Installed_Line
     (Position : Positive;
      Everyone : Boolean)
      return String;
   --  The Installed_At (Position) of the system's layer if Everyone, and of
   --  the user's if not: "" if the layer has fewer, or florist hasn't it.

   function Installed_Version
     (Package_Name : String;
      Major        : String)
      return String;
   --  The version of Package_Name's Major that is installed, or "".

   function Is_Held (Package_Name, Major : String) return Boolean;
   --  Whether the layer that florist works on holds Package_Name's Major.

   function Last_Part (Full : String) return String;
   --  The part of Full after its last dot.

   procedure List;
   --  florist list.

   function Lowest_Needed (Package_Name, Major : String) return String;
   --  The latest of the lowest versions of Package_Name's Major that the
   --  packages of the layer that florist works on need, or "" if none
   --  needs it, or the server recorded none.

   function Lower (Text : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Need_Line
     (Position : Positive;
      Everyone : Boolean)
      return String;
   --  The Need_At (Position) of the system's layer if Everyone, and of the
   --  user's if not, as Installed_Line.

   function Needed_By
     (Package_Name, Major : String;
      Everywhere          : Boolean := False)
      return String;
   --  The packages of the layer that florist works on that need
   --  Package_Name in Major, as "A 1, B 2", or "" if none do. If
   --  Everywhere and it is the user's, the system's that need it too.

   procedure Read_Sources (Show : Boolean);
   --  Read the system's sources, then the user's, into Found. If Show,
   --  write each one, as florist sources does. A source that isn't well
   --  formed is named and skipped either way.

   procedure Remove;
   --  florist remove NAME[@MAJOR].

   procedure Unhold;
   --  florist unhold NAME@MAJOR: end the hold on NAME's Major (#2086).

   function Whose (Package_Name, Major : String) return String;
   --  " for everyone" if florist works on the user's packages and the
   --  major that it finds of Package_Name is the system's, or "".

   -------------------
   -- Answer_Is_Yes --
   -------------------

   function Answer_Is_Yes (Question : String) return Boolean is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 64);
      Last   : Ada.Streams.Stream_Element_Offset;
   begin
      Ada.Text_IO.Put (Question & " [y/N] ");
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
   -- Check_Needs --
   -----------------

   procedure Check_Needs is
      Position : Positive := 1;
   begin
      if Installed_Service.Installed_Cap = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      loop
         declare
            Line         : constant String :=
              Need_Line (Position, Everyone => False);
            Needer       : constant String := Field (Line, 1);
            Needer_Major : constant String := Field (Line, 2);
            Need_Name    : constant String := Field (Line, 3);
            Need_Major   : constant String := Field (Line, 4);
            Lowest       : constant String := Field (Line, 5);
         begin
            exit when Line = "";
            declare
               Have    : constant String :=
                 Installed_Version (Need_Name, Need_Major);
               Too_Low : constant Boolean :=
                 Have /= ""
                 and then Versions.Is_Version (Have)
                 and then Versions.Is_Version (Lowest)
                 and then Versions.Earlier (Have, Lowest);
               Owner   : constant String := Whose (Need_Name, Need_Major);
            begin
               if Have = "" or else Too_Low then
                  Ada.Text_IO.Put_Line
                    (Needer & " " & Needer_Major & " needs " & Need_Name
                     & " " & Need_Major
                     & (if Lowest = "" then "" else ", at least " & Lowest)
                     & (if Have = "" then ", which isn't installed"
                        else ", and " & Have & " is installed" & Owner));
                  Ada.Text_IO.Put_Line
                    ("  "
                     & (if Have = ""
                        then "florist install " & Need_Name & "@"
                             & Need_Major & " installs it for you"
                        elsif Owner = ""
                        then "florist update " & Need_Name & " updates it"
                        else "sudo packages florist update " & Need_Name
                             & " updates it for everyone")
                     & ", or florist remove " & Needer & "@" & Needer_Major
                     & " removes what needs it");
               end if;
            end;
         end;
         Position := Position + 1;
      end loop;
   end Check_Needs;

   ----------------------
   -- Choose_Installed --
   ----------------------

   function Choose_Installed
     (Wanted       : String;
      Wanted_Major : String)
      return Installed_Record
   is
      Lower_Wanted : constant String := Lower (Wanted);
      Matches      : Unbounded_String;
      Majors       : Unbounded_String;
      Match        : Installed_Record;
      Names        : Natural := 0;
      Count        : Natural := 0;
      System_Match : Boolean := False;
      --  Whether Wanted names one of the system's packages, which florist
      --  changes only under sudo packages.
      Has_Full     : constant Boolean :=
        (for some H of Installed => Lower (To_String (H.Name)) = Lower_Wanted);
      --  A package named in full wins over the last part of another's
      --  (#2341).
   begin
      for H of Installed loop
         declare
            Full  : constant String := To_String (H.Name);
            Named : constant Boolean :=
              Lower (Full) = Lower_Wanted
              or else (not Has_Full
                       and then Lower (Last_Part (Full)) = Lower_Wanted);
         begin
            if For_User and then H.Everyone then
               System_Match := System_Match or else Named;
            elsif Named
              and then (Wanted_Major = ""
                        or else To_String (H.Major) = Wanted_Major)
            then
               if Full /= To_String (Match.Name) then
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
               Match := H;
               Count := Count + 1;
            end if;
         end;
      end loop;

      if Count = 0 and then System_Match then
         Fail (Name & " is installed for everyone: sudo packages florist "
               & Action & " " & Name
               & (if Action = "remove" then " removes it"
                  elsif Action = "hold" then " holds it"
                  else " ends its hold"));
      elsif Count = 0 then
         Fail ("no package " & Name & " is installed");
      elsif Names > 1 then
         Fail (Name & " could be " & To_String (Matches)
               & ": name one in full");
      elsif Count > 1 then
         Fail (To_String (Match.Name) & " has majors "
               & To_String (Majors) & " installed: name one, as "
               & Name & "@" & To_String (Match.Major));
      end if;
      return Match;
   end Choose_Installed;

   --------------
   -- Describe --
   --------------

   procedure Describe
     (From     : in out Rose.Interfaces.Files.File.File_Object'Class;
      Manifest : out Unbounded_String)
   is

      Archive_Bytes : Bytes_Access;
      Stream        : DCF.Streams.Zipstream_Class_Access;
      Tree          : Zip_Trees.Zip_Tree;

      function Entry_Bytes (Path : String) return Bytes_Access;
      --  The bytes of the archive's entry Path, such as bin/kilo, or null
      --  if it has none.

      function Entry_Text (Path : String) return String;
      --  The archive's entry Path, as text, or "" if it has none.

      procedure Read_Archive;
      --  Read From into Archive_Bytes, and load Tree from them.

      procedure Show_Command (Command : String);
      --  Write what the command Command can reach: its arguments, its
      --  roles and the categories of its categorised roles, from the
      --  metadata in its executable, and its caps file, if it has one.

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
         elsif Tree.Size (Node) > Max_Download then
            Fail ("the archive's " & Path & " is larger than"
                  & Max_Download'Image & " bytes");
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
            begin
               Reader.Open (Tree, Node);
               while Next <= Size loop
                  Reader.Read (Bytes (Next .. Size), Last);
                  exit when Last < Next;
                  Next := Last + 1;
               end loop;
               Reader.Close;
            exception
               when E : Zip_Trees.Unreadable_File | Zip_Trees.Damaged_File =>
                  Fail ("the archive's " & Path & " can't be read: "
                        & Ada.Exceptions.Exception_Message (E));
            end;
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
           Ada.Streams.Stream_Element_Offset (From.Size);
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := From.Open_Reader;
         Next   : Ada.Streams.Stream_Element_Offset := 1;
         Last   : Ada.Streams.Stream_Element_Offset;
      begin
         if Size > Max_Download then
            Fail ("the archive is larger than" & Max_Download'Image
                  & " bytes");
         end if;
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
           or else Offset > Storage_Count (Image'Length)
           or else Length > Storage_Count (Image'Length) - Offset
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
      Read_Archive;

      declare
         Text : constant String := Entry_Text ("manifest");
         Item : constant Manifests.Manifest := Manifests.To_Manifest (Text);
      begin
         if Text = "" then
            Fail ("the archive has no manifest: it isn't a package");
         elsif not Manifests.Is_Valid (Item) then
            Fail ("the archive's manifest can't be read: "
                  & Manifests.Problem_Kind'Image (Manifests.Problem (Item))
                  & " at line"
                  & Natural'Image (Manifests.Problem_Line (Item)));
         end if;

         declare
            Package_Name : constant String := Manifests.Package_Name (Item);
            Version      : constant String := Manifests.Version (Item);
            Major        : constant String := Versions.Major_Of (Version);
            Have         : constant String :=
              Installed_Version (Package_Name, Major);
         begin
            Ada.Text_IO.Put_Line
              (Package_Name & " " & Version & ", major " & Major
               & ", for " & Manifests.Target (Item));
            if Have /= "" and then Whose (Package_Name, Major) /= "" then
               Ada.Text_IO.Put_Line
                 ("  is found in place of the system's " & Have
                  & ", for you alone");
            elsif Have /= "" then
               Ada.Text_IO.Put_Line ("  replaces " & Have);
            end if;

            for C in 1 .. Manifests.Command_Count (Item) loop
               Show_Command (Manifests.Command_Name (Item, C));
            end loop;
         end;

         Manifest := To_Unbounded_String (Text);
      end;
   end Describe;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   -----------
   -- Field --
   -----------

   function Field
     (Line   : String;
      Number : Positive)
      return String
   is
      First : Positive := Line'First;
      Count : Positive := 1;
   begin
      for I in Line'Range loop
         if Line (I) = ' ' then
            if Count = Number then
               return Line (First .. I - 1);
            end if;
            Count := Count + 1;
            First := I + 1;
         end if;
      end loop;
      return (if Count = Number then Line (First .. Line'Last) else "");
   end Field;

   ----------
   -- Hold --
   ----------

   procedure Hold is
      At_Sign : Natural := 0;
   begin
      for I in Name'Range loop
         if Name (I) = '@' then
            At_Sign := I;
         end if;
      end loop;

      if At_Sign = 0
        or else not Versions.Is_Version (Name (At_Sign + 1 .. Name'Last))
      then
         Fail ("hold needs a package and the version installed, as "
               & "florist hold leander@1.5.1");
      end if;

      declare
         Wanted       : constant String := Name (Name'First .. At_Sign - 1);
         Version      : constant String := Name (At_Sign + 1 .. Name'Last);
         Major        : constant String := Versions.Major_Of (Version);
         Match        : constant Installed_Record :=
           Choose_Installed (Wanted, Major);
         Package_Name : constant String := To_String (Match.Name);
         Have         : constant String := To_String (Match.Version);
      begin

         --  A hold keeps the version that is installed: holding another
         --  would be an update or an install as well (#2086).

         if Have /= Version then
            Fail (Package_Name & " " & Major & " is at " & Have
                  & ": a hold keeps the version installed, as florist "
                  & "hold " & Wanted & "@" & Have);
         end if;

         begin
            if For_User then
               User_Packages.Hold (Package_Name, Major);
            else
               System_Packages_Service.Hold (Package_Name, Major);
            end if;
         exception
            when E : others =>
               Fail ("the packages server refused to hold "
                     & Package_Name & " " & Major & ": "
                     & Ada.Exceptions.Exception_Message (E));
         end;

         Ada.Text_IO.Put_Line
           ("held " & Package_Name & " " & Major & " at " & Version);
      end;
   end Hold;

   -------------
   -- Install --
   -------------

   procedure Install
     (From : in out Rose.Interfaces.Files.File.File_Object'Class)
   is
      Text    : Unbounded_String;
      Missing : Unbounded_String;
   begin
      Describe (From, Text);

      declare
         Item         : constant Manifests.Manifest :=
           Manifests.To_Manifest (To_String (Text));
         Package_Name : constant String := Manifests.Package_Name (Item);
         Version      : constant String := Manifests.Version (Item);
      begin
         for N in 1 .. Manifests.Needs_Count (Item) loop
            declare
               Need_Name    : constant String :=
                 Manifests.Needs_Package (Item, N);
               Need_Major   : constant String :=
                 Manifests.Needs_Major (Item, N);
               Need_Version : constant String :=
                 Manifests.Needs_Version (Item, N);
               Have         : constant String :=
                 Installed_Version (Need_Name, Need_Major);
            begin
               if Have /= ""
                 and then Versions.Is_Version (Have)
                 and then not Versions.Earlier (Have, Need_Version)
               then
                  Ada.Text_IO.Put_Line
                    ("  needs " & Need_Name & " " & Need_Major
                     & ", at least " & Need_Version
                     & ": " & Have & " is installed");
               else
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

         if not Yes and then not Answer_Is_Yes ("Install it?") then
            Fail (Package_Name & " " & Version & " was not installed");
         end if;

         Install_Package (From, Package_Name, Version);
      end;
   end Install;

   --------------------------
   -- Install_From_Sources --
   --------------------------

   procedure Install_From_Sources is

      package Requests renames Rose.Packages.Requests;
      use type Requests.Wanted_Kind;

      Is_Asked      : constant Boolean :=
        Action /= "search" and then Requests.Is_Request (Name);
      Wanted_Source : constant String :=
        (if Is_Asked and then Requests.Has_Source (Name)
         then Requests.Source (Name) else "");
      Wanted_Name   : constant String :=
        (if Is_Asked then Requests.Name (Name) else "");
      Wanted        : constant Requests.Wanted_Kind :=
        (if Is_Asked then Requests.Wanted (Name) else Requests.Newest_Major);
      What          : constant String :=
        (if not Is_Asked then Name
         else Wanted_Name
           & (case Wanted is
                 when Requests.Newest_Major => "",
                 when Requests.One_Major    =>
                   " major " & Requests.Major (Name),
                 when Requests.One_Version  =>
                   " " & Requests.Version (Name)));
      --  What florist install was asked for, as florist says it.

      type Index_Access is access Indexes.Index;

      Read_Indexes : array (1 .. Max_Sources) of Index_Access;
      Unreadable   : array (1 .. Max_Sources) of Boolean :=
        [others => False];
      --  Each source's index, once it has been read, and whether it
      --  couldn't be.

      Max_Choices : constant := 32;
      --  The most packages that one florist install installs.

      type Choice_Record is
         record
            Source   : Positive := 1;
            Position : Positive := 1;
            Name     : Unbounded_String;
            Version  : Unbounded_String;
            Major    : Unbounded_String;
            Manifest : Unbounded_String;
            Cache    : Unbounded_String;
            Placed   : Boolean := False;
            Replacing : Unbounded_String;
         end record;
      --  A version that florist will install: where it is in which
      --  source's index, the package, its version and major, its
      --  manifest's text and its archive's name in //cache, once it has
      --  been downloaded, whether it has a place in the order of
      --  installing, and the version of its major that it replaces, or
      --  "" if none is installed.

      Chosen       : array (1 .. Max_Choices) of Choice_Record;
      Chosen_Count : Natural := 0;
      --  The version that was asked for first, then what it needs that
      --  isn't installed, and what that needs, in the order chosen.

      function Image (Value : Natural) return String;
      --  Value in decimal, with no space before it.

      function Series return String;
      --  The running series, whose index florist reads.

      Target : constant String := Florist_Build.Target;
      --  The target that florist was built for, whose index it reads.

      function Base_Url (Source : Source_Record) return String;
      --  Where Source's files for this series and target are: its url,
      --  then SERIES/TARGET/.

      function Cache_File
        (Name : String)
         return Rose.Interfaces.Files.File.File_Object'Class;
      --  The file Name in //cache, to hand to the packages server.

      procedure Check_Record
        (Source     : Source_Record;
         Item       : Indexes.Index;
         Cache_Name : String;
         Digest     : Rose.Crypto.SHA_256.Digest);
      --  Check Item, Source's index, whose SHA-256 is Digest, against the
      --  record of the highest index read from Source, and advance it:
      --  the packages server keeps the system's sources' records, and
      --  checks the copy in //cache under Cache_Name; a user's own are in
      --  //state/florist/sources. Fails if Item is older than the record,
      --  or has its sequence number and other bytes.

      function Fetch (Url : String) return Bytes_Access;
      --  What Url reads as, over http. Fails if it can't be read.

      function Hash
        (Bytes : Ada.Streams.Stream_Element_Array)
         return Rose.Crypto.SHA_256.Digest;

      procedure Add_Choice
        (Source   : Positive;
         Position : Positive);
      --  Choose the version at Position in the index of Found (Source).

      procedure Choose_Asked (Source : Positive);
      --  Choose the version that florist install was asked for from
      --  Found (Source), if its index has one, or say why it hasn't.
      --  Fails if the name could be two packages, or the version named
      --  is withdrawn.

      procedure Choose_Needs (Choice : Positive);
      --  Choose a version of each package that Chosen (Choice) needs, in
      --  the major that it names, unless one is chosen already, or one
      --  that is installed is at least the version that it needs: the
      --  newest that isn't withdrawn, from the first source that has one
      --  that is at least that version (ADR 0077, sections 9 and 10). An
      --  older version that is installed is updated (#2086). Fails if no
      --  source has one, or if the older version is held, or is the
      --  system's and florist works on the user's packages.

      procedure Choose_Update (Have : Installed_Record);
      --  Choose the version that florist update replaces Have with: the
      --  newest that isn't withdrawn in Have's major, from the first
      --  source that has the package, if it is newer than Have's version,
      --  or older and Have's version is withdrawn, and what needs the
      --  major allows it (ADR 0077, sections 6 and 9; #2086). Say why
      --  if none is chosen, that Have's version is withdrawn, and that a
      --  newer major is there to install.

      procedure Choose_Updates;
      --  Choose an update of each installed major of the layer that
      --  florist works on, of the package that florist update names, or
      --  of every package. Fails if it names none.

      procedure Download (Choice : in out Choice_Record);
      --  Download Choice's archive into the cache, check it against the
      --  index's hash, and write what it is.

      function Index_Of (Source : Positive) return Index_Access;
      --  The index of Found (Source), read once, or null if it can't be:
      --  the source is then named and skipped, unless florist install
      --  named it, which fails.

      procedure Say_Withdrawn
        (Item         : Indexes.Index;
         Package_Name : String;
         Major        : String;
         After        : Natural);
      --  Write each withdrawn version of Package_Name in Item, in Major
      --  unless it is "", that comes after the version at After, or every
      --  one if After is 0, with its reason and what replaces it.

      procedure Search;
      --  florist search [WORD...]: write each package in the sources'
      --  indexes that every WORD matches, one line each, sorted by name
      --  (ADR 0077, section 7; #2423). Fails if no source can be read.

      function Read_File (Path : String) return String;
      --  The bytes of the file Path, as text.

      function Read_Index
        (Source     : Source_Record;
         Cache_Name : String)
         return Indexes.Index;
      --  Read Source's index for this series and target into the cache,
      --  as Cache_Name.index and Cache_Name.signature, verify it, check
      --  its age and its sequence number, and return it.

      procedure Say_Going_Back (Current, Version : String);
      --  Warn that the state that Current converted is refused by
      --  Version, the older version that florist installs in its place
      --  (ADR 0077, section 9).

      function Text_Of (Bytes : Ada.Streams.Stream_Element_Array)
                        return String;

      procedure Write_File
        (Path  : String;
         Bytes : Ada.Streams.Stream_Element_Array);
      --  Make the file Path, with Bytes. Fails if it can't be written.

      ----------------
      -- Add_Choice --
      ----------------

      procedure Add_Choice
        (Source   : Positive;
         Position : Positive)
      is
         Item    : Indexes.Index renames Read_Indexes (Source).all;
         Version : constant String := Indexes.Version (Item, Position);
      begin
         if Chosen_Count = Max_Choices then
            Fail ("more than" & Natural'Image (Max_Choices)
                  & " packages would be installed");
         end if;
         Chosen_Count := Chosen_Count + 1;
         Chosen (Chosen_Count) :=
           (Source   => Source,
            Position => Position,
            Name     => To_Unbounded_String
                          (Indexes.Package_Name (Item, Position)),
            Version  => To_Unbounded_String (Version),
            Major    => To_Unbounded_String (Versions.Major_Of (Version)),
            others   => <>);
      end Add_Choice;

      --------------
      -- Base_Url --
      --------------

      function Base_Url (Source : Source_Record) return String is
         Url : constant String := To_String (Source.Url);
      begin
         return Url & (if Url (Url'Last) = '/' then "" else "/")
           & Series & "/" & Target & "/";
      end Base_Url;

      ----------------
      -- Cache_File --
      ----------------

      function Cache_File
        (Name : String)
         return Rose.Interfaces.Files.File.File_Object'Class
      is
         Where : Rose.Paths.Location;
      begin
         Rose.Paths.Find ("//cache/" & Name, Where);
         declare
            Directory : constant not null access
              Rose.Interfaces.Files.Directory.Directory_Object'Class :=
                Rose.Paths.Directory (Where);
            Index     : constant Natural :=
              Directory.Find_Entry (Rose.Paths.Entry_Name (Where));
         begin
            if Index = 0 then
               Rose.Paths.Release (Where);
               Fail ("//cache/" & Name & " isn't there");
            end if;
            return File : constant Rose.Interfaces.Files.File
              .File_Object'Class := Directory.Get_Ordinary_File (Index)
            do
               Rose.Paths.Release (Where);
            end return;
         end;
      end Cache_File;

      ------------------
      -- Check_Record --
      ------------------

      procedure Check_Record
        (Source     : Source_Record;
         Item       : Indexes.Index;
         Cache_Name : String;
         Digest     : Rose.Crypto.SHA_256.Digest)
      is
         Name     : constant String := To_String (Source.Name);
         Sequence : constant String := Indexes.Sequence (Item);
      begin
         if To_String (Source.Owner) = "system" then
            declare
               Index_File     : Rose.Interfaces.Files.File
                 .File_Object'Class := Cache_File (Cache_Name & ".index");
               Signature_File : Rose.Interfaces.Files.File
                 .File_Object'Class :=
                   Cache_File (Cache_Name & ".signature");
            begin
               if For_User then
                  User_Packages.Check_Index (Index_File, Signature_File);
               else
                  System_Packages_Service.Check_Index
                    (Index_File, Signature_File);
               end if;
            exception
               when E : others =>
                  Fail ("the packages server refused the index of "
                        & Name & ": "
                        & Ada.Exceptions.Exception_Message (E));
            end;
            return;
         end if;

         declare
            Directory : constant String := "//state/florist/sources/" & Name;
            Path      : constant String :=
              Directory & "/" & Series & "-" & Target;
            Recorded  : constant String :=
              (if Ada.Directories.Exists (Path) then Read_File (Path)
               else "");
         begin
            if Recorded /= "" and then not Index_Checks.Is_Record (Recorded)
            then
               Fail (Path & " isn't the record of an index: delete it to "
                     & "start again");
            end if;

            case Index_Checks.Check_Sequence (Recorded, Sequence, Digest) is
               when Index_Checks.First_Index | Index_Checks.Newer_Index =>
                  declare
                     Text  : constant String :=
                       Index_Checks.Record_Text (Sequence, Digest);
                     Bytes : Ada.Streams.Stream_Element_Array
                       (1 .. Text'Length);
                  begin
                     for I in Bytes'Range loop
                        Bytes (I) := Character'Pos
                          (Text (Text'First + Natural (I) - 1));
                     end loop;
                     begin
                        Ada.Directories.Create_Path (Directory);
                     exception
                        when E : others =>
                           Fail ("can't make " & Directory & ": "
                                 & Ada.Exceptions.Exception_Message (E));
                     end;
                     Write_File (Path, Bytes);
                  end;
               when Index_Checks.Same_Index =>
                  null;
               when Index_Checks.Older_Index =>
                  Fail ("an older index of " & Name & ": sequence "
                        & Sequence & ", and "
                        & Index_Checks.Record_Sequence (Recorded)
                        & " has been read");
               when Index_Checks.Changed_Index =>
                  Fail (Name & "'s index " & Sequence
                        & " has changed since it was read");
            end case;
         end;
      end Check_Record;

      ------------------
      -- Choose_Asked --
      ------------------

      procedure Choose_Asked (Source : Positive) is
         Item        : Indexes.Index renames Read_Indexes (Source).all;
         Source_Name : constant String := To_String (Found (Source).Name);
         Candidates  : constant Boolean := Found (Source).Candidates;
         Full        : Unbounded_String;
         Has_Full    : constant Boolean :=
           (for some I in 1 .. Indexes.Version_Count (Item) =>
              Requests.Is_Full_Name
                (Wanted_Name, Indexes.Package_Name (Item, I)));
         --  A package named in full wins over the last part of another's
         --  (#2341).
      begin
         for I in 1 .. Indexes.Version_Count (Item) loop
            if (if Has_Full
                then Requests.Is_Full_Name
                  (Wanted_Name, Indexes.Package_Name (Item, I))
                else Requests.Is_Named
                  (Wanted_Name, Indexes.Package_Name (Item, I)))
            then
               if Full /= Null_Unbounded_String
                 and then To_String (Full) /= Indexes.Package_Name (Item, I)
               then
                  Fail (Wanted_Name & " could be " & To_String (Full)
                        & " or " & Indexes.Package_Name (Item, I)
                        & ": name one in full");
               end if;
               Full := To_Unbounded_String (Indexes.Package_Name (Item, I));
            end if;
         end loop;

         if Full = Null_Unbounded_String then
            Ada.Text_IO.Put_Line
              ("  " & Source_Name & " doesn't have " & What);
            return;
         end if;

         declare
            Package_Name : constant String := To_String (Full);
            Position     : Natural := 0;
         begin
            case Wanted is
               when Requests.One_Version =>
                  Position :=
                    Indexes.Find (Item, Package_Name, Requests.Version (Name));
                  if Position = 0 then
                     Ada.Text_IO.Put_Line
                       ("  " & Source_Name & " doesn't have " & What);
                     return;
                  elsif Indexes.Is_Withdrawn (Item, Position) then
                     Fail (Package_Name & " "
                           & Indexes.Version (Item, Position)
                           & " was withdrawn: "
                           & Indexes.Reason (Item, Position)
                           & (if Indexes.Replacement (Item, Position) = ""
                              then ""
                              else "; "
                              & Indexes.Replacement (Item, Position)
                              & " replaces it"));
                  end if;

               when Requests.One_Major =>
                  Position :=
                    Choices.Newest
                      (Item, Package_Name, Requests.Major (Name), Candidates);
                  Say_Withdrawn
                    (Item, Package_Name, Requests.Major (Name), Position);

               when Requests.Newest_Major =>
                  declare
                     Major : constant String :=
                       Choices.Newest_Major (Item, Package_Name, Candidates);
                  begin
                     if Major /= "" then
                        Position :=
                          Choices.Newest
                            (Item, Package_Name, Major, Candidates);
                     end if;
                  end;
                  Say_Withdrawn (Item, Package_Name, "", Position);
            end case;

            if Position = 0 then
               Ada.Text_IO.Put_Line
                 ("  " & Source_Name & " has no version of " & What
                  & " to choose");
               return;
            end if;

            Add_Choice (Source, Position);
         end;
      end Choose_Asked;

      ------------------
      -- Choose_Needs --
      ------------------

      procedure Choose_Needs (Choice : Positive) is
         Item   : constant Manifests.Manifest :=
           Manifests.To_Manifest (To_String (Chosen (Choice).Manifest));
         Needer : constant String :=
           To_String (Chosen (Choice).Name) & " "
           & To_String (Chosen (Choice).Version);
      begin
         for N in 1 .. Manifests.Needs_Count (Item) loop
            declare
               Need_Name    : constant String :=
                 Manifests.Needs_Package (Item, N);
               Need_Major   : constant String :=
                 Manifests.Needs_Major (Item, N);
               Need_Version : constant String :=
                 Manifests.Needs_Version (Item, N);
               Need         : constant String :=
                 Need_Name & " " & Need_Major & ", at least " & Need_Version;
               Have         : constant String :=
                 Installed_Version (Need_Name, Need_Major);
               Already      : Natural := 0;
            begin
               for C in 1 .. Chosen_Count loop
                  if To_String (Chosen (C).Name) = Need_Name
                    and then To_String (Chosen (C).Major) = Need_Major
                  then
                     Already := C;
                  end if;
               end loop;

               if Already /= 0 then
                  declare
                     Version : constant String :=
                       To_String (Chosen (Already).Version);
                  begin
                     if Versions.Earlier (Version, Need_Version) then
                        Fail (Needer & " needs " & Need & ", and "
                              & Version & " is chosen");
                     end if;
                     Ada.Text_IO.Put_Line
                       ("  needs " & Need & ": " & Version & " is chosen");
                  end;

               elsif Have /= ""
                 and then Versions.Is_Version (Have)
                 and then not Versions.Earlier (Have, Need_Version)
               then
                  Ada.Text_IO.Put_Line
                    ("  needs " & Need & ": " & Have & " is installed");

               else
                  declare
                     At_Source   : Natural := 0;
                     At_Position : Natural := 0;
                  begin
                     for S in 1 .. Found_Count loop
                        declare
                           Index : constant Index_Access := Index_Of (S);
                        begin
                           if Index /= null then
                              declare
                                 Position : constant Natural :=
                                   Choices.Newest
                                     (Index.all, Need_Name, Need_Major,
                                      Found (S).Candidates);
                              begin
                                 if Position /= 0
                                   and then not Versions.Earlier
                                     (Indexes.Version (Index.all, Position),
                                      Need_Version)
                                 then
                                    At_Source := S;
                                    At_Position := Position;
                                 end if;
                              end;
                           end if;
                        end;
                        exit when At_Source /= 0;
                     end loop;

                     if At_Source = 0 then
                        Fail (Needer & " needs " & Need
                              & ", and no source has it");
                     elsif Have /= ""
                       and then Whose (Need_Name, Need_Major) /= ""
                     then
                        Fail (Needer & " needs " & Need & ", and " & Have
                              & " is installed for everyone: sudo "
                              & "packages florist update " & Need_Name
                              & " updates it");
                     elsif Have /= ""
                       and then Is_Held (Need_Name, Need_Major)
                     then
                        Fail (Needer & " needs " & Need & ", and "
                              & Need_Name & " " & Need_Major
                              & " is held at " & Have & ": florist unhold "
                              & Need_Name & "@" & Need_Major
                              & " ends the hold");
                     end if;

                     Add_Choice (At_Source, At_Position);
                     Chosen (Chosen_Count).Replacing :=
                       To_Unbounded_String (Have);
                     Ada.Text_IO.Put_Line
                       ("  needs " & Need & ": "
                        & To_String (Chosen (Chosen_Count).Version)
                        & " from " & To_String (Found (At_Source).Name)
                        & (if Have = "" then ""
                           else ", in place of " & Have));
                  end;
               end if;
            end;
         end loop;
      end Choose_Needs;

      -------------------
      -- Choose_Update --
      -------------------

      procedure Choose_Update (Have : Installed_Record) is
         Package_Name : constant String := To_String (Have.Name);
         Major        : constant String := To_String (Have.Major);
         Current      : constant String := To_String (Have.Version);
         Source       : Natural := 0;
      begin

         --  The first source whose index has the package.

         for S in 1 .. Found_Count loop
            declare
               Index : constant Index_Access := Index_Of (S);
            begin
               if Index /= null then
                  for I in 1 .. Indexes.Version_Count (Index.all) loop
                     if Indexes.Package_Name (Index.all, I) = Package_Name
                     then
                        Source := S;
                     end if;
                  end loop;
               end if;
            end;
            exit when Source /= 0;
         end loop;

         if Source = 0 then
            Ada.Text_IO.Put_Line ("  no source has " & Package_Name);
            return;
         end if;

         declare
            Item         : Indexes.Index renames Read_Indexes (Source).all;
            Source_Name  : constant String :=
              To_String (Found (Source).Name);
            Candidates   : constant Boolean := Found (Source).Candidates;
            Current_At   : constant Natural :=
              Indexes.Find (Item, Package_Name, Current);
            Withdrawn    : constant Boolean :=
              Current_At /= 0
              and then Indexes.Is_Withdrawn (Item, Current_At);
            Newest_Major : constant String :=
              Choices.Newest_Major (Item, Package_Name, Candidates);
            Position     : constant Natural :=
              Choices.Newest (Item, Package_Name, Major, Candidates);
         begin
            if Withdrawn then
               Ada.Text_IO.Put_Line
                 ("  " & Package_Name & " " & Current & " is withdrawn: "
                  & Indexes.Reason (Item, Current_At)
                  & (if Indexes.Replacement (Item, Current_At) = ""
                     then ""
                     else "; " & Indexes.Replacement (Item, Current_At)
                     & " replaces it"));
            end if;

            --  A new major is never an update (ADR 0077, section 6).

            if Newest_Major /= ""
              and then Versions.Is_Major (Major)
              and then Versions.Major_Less (Major, Newest_Major)
              and then Installed_Version (Package_Name, Newest_Major) = ""
            then
               Ada.Text_IO.Put_Line
                 ("  " & Package_Name & " major " & Newest_Major
                  & " is newer: florist install " & Package_Name & "@"
                  & Newest_Major & " installs it beside major " & Major);
            end if;

            if Is_Held (Package_Name, Major) then
               Ada.Text_IO.Put_Line
                 ("  " & Package_Name & " " & Major & " is held at "
                  & Current & ": florist unhold " & Package_Name & "@"
                  & Major & " lets it update");
               return;
            elsif Position = 0 then
               Ada.Text_IO.Put_Line
                 ("  " & Source_Name & " has no version of "
                  & Package_Name & " " & Major & " to choose");
               return;
            end if;

            declare
               Version : constant String :=
                 Indexes.Version (Item, Position);
               Lowest  : constant String :=
                 Lowest_Needed (Package_Name, Major);
            begin
               if Version = Current then
                  Ada.Text_IO.Put_Line
                    ("  " & Package_Name & " " & Major & " " & Current
                     & " is the newest");
                  return;
               elsif Versions.Is_Version (Current)
                 and then Versions.Earlier (Version, Current)
               then

                  --  Only a withdrawn version goes back, and only as far
                  --  as what needs it allows (ADR 0077, section 9).

                  if not Withdrawn then
                     Ada.Text_IO.Put_Line
                       ("  " & Package_Name & " " & Current
                        & " is newer than " & Source_Name & "'s newest, "
                        & Version);
                     return;
                  elsif Lowest /= ""
                    and then Versions.Earlier (Version, Lowest)
                  then
                     Ada.Text_IO.Put_Line
                       ("  " & Package_Name & " " & Current & " stays: "
                        & Version & " is below " & Lowest
                        & ", which what needs it needs");
                     return;
                  end if;
                  Say_Going_Back (Current, Version);
               end if;

               Add_Choice (Source, Position);
               Chosen (Chosen_Count).Replacing :=
                 To_Unbounded_String (Current);
               Ada.Text_IO.Put_Line
                 ("chose " & Package_Name & " " & Version & " from "
                  & Source_Name & ", in place of " & Current);
            end;
         end;
      end Choose_Update;

      --------------------
      -- Choose_Updates --
      --------------------

      procedure Choose_Updates is
         At_Sign      : Natural := 0;
         Matched      : Natural := 0;
         System_Match : Boolean := False;
      begin
         for I in Name'Range loop
            if Name (I) = '@' then
               At_Sign := I;
            end if;
         end loop;

         declare
            Wanted_Text  : constant String :=
              Lower (if At_Sign = 0 then Name
                     else Name (Name'First .. At_Sign - 1));
            Wanted_Major : constant String :=
              (if At_Sign = 0 then "" else Name (At_Sign + 1 .. Name'Last));
            Has_Full     : constant Boolean :=
              Wanted_Text /= ""
              and then (for some H of Installed =>
                          Lower (To_String (H.Name)) = Wanted_Text);
            --  A package named in full wins over the last part of
            --  another's (#2341).
         begin
            for H of Installed loop
               declare
                  Full  : constant String := To_String (H.Name);
                  Named : constant Boolean :=
                    Wanted_Text = ""
                    or else Lower (Full) = Wanted_Text
                    or else (not Has_Full
                             and then Lower (Last_Part (Full))
                               = Wanted_Text);
               begin

                  --  The system's, when florist works on the user's.

                  if H.Everyone = For_User then
                     System_Match :=
                       System_Match or else (Wanted_Text /= "" and then Named);
                  elsif Named
                    and then (Wanted_Major = ""
                              or else To_String (H.Major) = Wanted_Major)
                  then
                     Matched := Matched + 1;
                     Choose_Update (H);
                  end if;
               end;
            end loop;
         end;

         if Name /= "" and then Matched = 0 then
            if System_Match then
               Fail (Name & " is installed for everyone: sudo packages "
                     & "florist update " & Name & " updates it");
            else
               Fail ("no package " & Name & " is installed");
            end if;
         end if;
      end Choose_Updates;

      --------------
      -- Download --
      --------------

      procedure Download (Choice : in out Choice_Record) is
         Source       : Source_Record renames Found (Choice.Source);
         Item         : Indexes.Index renames
           Read_Indexes (Choice.Source).all;
         Package_Name : constant String := To_String (Choice.Name);
         Version      : constant String := To_String (Choice.Version);
         Archive_Name : constant String :=
           Indexes.Archive (Item, Choice.Position);
         Cache_Name   : constant String :=
           To_String (Source.Name) & "-" & Archive_Name;
         Bytes        : constant Bytes_Access :=
           Fetch (Base_Url (Source) & Archive_Name);
      begin
         if Hash (Bytes.all) /= Indexes.Archive_Hash (Item, Choice.Position)
         then
            Fail ("the archive of " & Package_Name & " " & Version
                  & " isn't the one that the index of "
                  & To_String (Source.Name) & " names: its hash differs");
         end if;
         Write_File ("//cache/" & Cache_Name, Bytes.all);
         Choice.Cache := To_Unbounded_String (Cache_Name);

         declare
            Archive_File : Rose.Interfaces.Files.File.File_Object'Class :=
              Cache_File (Cache_Name);
         begin
            Describe (Archive_File, Choice.Manifest);
         end;

         declare
            Item : constant Manifests.Manifest :=
              Manifests.To_Manifest (To_String (Choice.Manifest));
         begin
            if Manifests.Package_Name (Item) /= Package_Name
              or else Manifests.Version (Item) /= Version
            then
               Fail ("the archive of " & Package_Name & " " & Version
                     & " is " & Manifests.Package_Name (Item) & " "
                     & Manifests.Version (Item));
            end if;
         end;
      end Download;

      -----------
      -- Fetch --
      -----------

      function Fetch (Url : String) return Bytes_Access is

         procedure Free is
           new Ada.Unchecked_Deallocation
             (Ada.Streams.Stream_Element_Array, Bytes_Access);

         Buffer : Bytes_Access :=
           new Ada.Streams.Stream_Element_Array (1 .. Read_Size);
         Count  : Ada.Streams.Stream_Element_Offset := 0;

      begin
         declare
            Scheme   : Rose.Interfaces.Files.Scheme.Scheme_Object'Class :=
              Http_Service.Get_Scheme
                (Remote_Hosts_Service, Resolver_Service);
            Readable : Rose.Interfaces.Streams.Readable
              .Readable_Object'Class := Scheme.Get_Readable (Url);
            Reader   : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := Readable.Open_Reader;
            Last     : Ada.Streams.Stream_Element_Offset;
         begin
            loop
               if Count = Buffer'Last then
                  if Buffer'Length >= Max_Download then
                     Reader.Release;
                     Fail (Url & " is longer than" & Max_Download'Image
                           & " bytes");
                  end if;
                  declare
                     Larger : constant Bytes_Access :=
                       new Ada.Streams.Stream_Element_Array
                         (1 .. 2 * Buffer'Length);
                  begin
                     Larger (1 .. Count) := Buffer.all;
                     Free (Buffer);
                     Buffer := Larger;
                  end;
               end if;
               Reader.Read
                 (Buffer (Count + 1 .. Ada.Streams.Stream_Element_Offset'Min
                            (Buffer'Last, Count + Read_Size)),
                  Last);
               exit when Last <= Count;
               Count := Last;
            end loop;
            Reader.Release;
         end;

         return Result : constant Bytes_Access :=
           new Ada.Streams.Stream_Element_Array'(Buffer (1 .. Count))
         do
            Free (Buffer);
         end return;
      exception
         when E : Rose.Interfaces.Objects.Invocation_Error
            | Constraint_Error =>
            Fail ("can't read " & Url & ": "
                  & Ada.Exceptions.Exception_Message (E));
      end Fetch;

      ----------
      -- Hash --
      ----------

      function Hash
        (Bytes : Ada.Streams.Stream_Element_Array)
         return Rose.Crypto.SHA_256.Digest
      is
         State  : Rose.Crypto.SHA_256.Context;
         Result : Rose.Crypto.SHA_256.Digest;
         Next   : Ada.Streams.Stream_Element_Offset := Bytes'First;
      begin
         Rose.Crypto.SHA_256.Initialize (State);
         while Next <= Bytes'Last loop
            declare
               Last  : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset'Min
                   (Bytes'Last, Next + Read_Size - 1);
               Chunk : System.Storage_Elements.Storage_Array
                 (1 .. System.Storage_Elements.Storage_Offset
                         (Last - Next + 1));
            begin
               for I in Chunk'Range loop
                  Chunk (I) := System.Storage_Elements.Storage_Element
                    (Bytes (Next + Ada.Streams.Stream_Element_Offset
                              (I - 1)));
               end loop;
               Rose.Crypto.SHA_256.Update (State, Chunk);
               Next := Last + 1;
            end;
         end loop;
         Rose.Crypto.SHA_256.Finish (State, Result);
         return Result;
      end Hash;

      -----------
      -- Image --
      -----------

      function Image (Value : Natural) return String is
         Text : constant String := Natural'Image (Value);
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Image;

      --------------
      -- Index_Of --
      --------------

      function Index_Of (Source : Positive) return Index_Access is
         Source_Name : constant String := To_String (Found (Source).Name);
      begin
         if Read_Indexes (Source) = null and then not Unreadable (Source) then
            begin
               Read_Indexes (Source) :=
                 new Indexes.Index'
                   (Read_Index
                      (Found (Source),
                       Source_Name & "-" & Series & "-" & Target));
            exception
               when E : Rose.Command_Line.Command_Failed =>
                  if Source_Name = Wanted_Source then
                     raise;
                  end if;
                  Unreadable (Source) := True;
                  Ada.Text_IO.Put_Line
                    ("skipped the source " & Source_Name & ": "
                     & Ada.Exceptions.Exception_Message (E));
            end;
         end if;
         return Read_Indexes (Source);
      end Index_Of;

      ---------------
      -- Read_File --
      ---------------

      function Read_File (Path : String) return String is
         File : Ada.Streams.Stream_IO.File_Type;
      begin
         Ada.Streams.Stream_IO.Open
           (File, Ada.Streams.Stream_IO.In_File, Path);
         declare
            Text : String (1 .. Natural (Ada.Streams.Stream_IO.Size (File)));
         begin
            String'Read (Ada.Streams.Stream_IO.Stream (File), Text);
            Ada.Streams.Stream_IO.Close (File);
            return Text;
         end;
      exception
         when E : others =>
            Fail ("can't read " & Path & ": "
                  & Ada.Exceptions.Exception_Message (E));
      end Read_File;

      ----------------
      -- Read_Index --
      ----------------

      function Read_Index
        (Source     : Source_Record;
         Cache_Name : String)
         return Indexes.Index
      is
         use type Package_Signatures.Check_Result;

         Name            : constant String := To_String (Source.Name);
         Base            : constant String := Base_Url (Source);
         Text_Bytes      : constant Bytes_Access := Fetch (Base & "index");
         Signature_Bytes : constant Bytes_Access :=
           Fetch (Base & "index.signature");
         Item            : constant Indexes.Index :=
           Indexes.To_Index (Text_Of (Text_Bytes.all));
      begin
         if not Indexes.Is_Valid (Item) then
            Fail ("the index of " & Name & " can't be read: "
                  & Indexes.Problem_Kind'Image (Indexes.Problem (Item))
                  & " at line"
                  & Natural'Image (Indexes.Problem_Line (Item)));
         elsif Indexes.Source (Item) /= Name then
            Fail ("the index of " & Name & " is of the source "
                  & Indexes.Source (Item));
         elsif Indexes.Series (Item) /= Series then
            Fail ("the index of " & Name & " is for series "
                  & Indexes.Series (Item) & ", not " & Series);
         elsif Indexes.Target (Item) /= Target then
            Fail ("the index of " & Name & " is for "
                  & Indexes.Target (Item) & ", not " & Target);
         end if;

         declare
            Signature : System.Storage_Elements.Storage_Array
              (1 .. System.Storage_Elements.Storage_Offset
                      (Signature_Bytes'Length));
         begin
            for I in Signature'Range loop
               Signature (I) := System.Storage_Elements.Storage_Element
                 (Signature_Bytes (Signature_Bytes'First
                    + Ada.Streams.Stream_Element_Offset (I - 1)));
            end loop;
            if Indexes.Check_Signature
              (Item, Signature, Source.Keys (1 .. Source.Key_Count))
              /= Package_Signatures.Verified
            then
               Fail ("the index of " & Name
                     & " isn't signed by one of its keys");
            end if;
         end;

         Ada.Text_IO.Put_Line
           (Name & ": index " & Indexes.Sequence (Item) & ", published "
            & Indexes.Published (Item));

         if Source.Longest_Age > 0 then
            if Rose.Clock.Realtime_Is_Trusted then
               declare
                  Now : constant Rose.Clock.Calendar.Date_Time :=
                    Rose.Clock.Calendar.To_Date_Time (Rose.Clock.Realtime);
               begin
                  if Index_Checks.Is_Too_Old
                    (Indexes.Published (Item),
                     Index_Checks.Time_Text
                       (Now.Year, Now.Month, Now.Day,
                        Now.Hour, Now.Minute, Now.Second),
                     Source.Longest_Age)
                  then
                     Fail ("the index of " & Name & " is older than its "
                           & "longest age," & Natural'Image
                             (Source.Longest_Age)
                           & " days");
                  end if;
               end;
            else
               Ada.Text_IO.Put_Line
                 ("  the clock isn't trusted, so the index's age can't "
                  & "be checked");
            end if;
         end if;

         Write_File ("//cache/" & Cache_Name & ".index", Text_Bytes.all);
         Write_File ("//cache/" & Cache_Name & ".signature",
                     Signature_Bytes.all);
         Check_Record (Source, Item, Cache_Name, Hash (Text_Bytes.all));
         return Item;
      end Read_Index;

      --------------------
      -- Say_Going_Back --
      --------------------

      procedure Say_Going_Back (Current, Version : String) is
      begin
         Ada.Text_IO.Put_Line
           ("  going back from " & Current & " to " & Version & ": if "
            & Current & " has converted your state, " & Version
            & " refuses it: wait for the version that fixes " & Current);
      end Say_Going_Back;

      -------------------
      -- Say_Withdrawn --
      -------------------

      procedure Say_Withdrawn
        (Item         : Indexes.Index;
         Package_Name : String;
         Major        : String;
         After        : Natural)
      is
      begin
         for I in After + 1 .. Indexes.Version_Count (Item) loop
            if Indexes.Package_Name (Item, I) = Package_Name
              and then (Major = ""
                        or else Versions.Major_Of (Indexes.Version (Item, I))
                                  = Major)
              and then Indexes.Is_Withdrawn (Item, I)
            then
               Ada.Text_IO.Put_Line
                 ("  " & Package_Name & " " & Indexes.Version (Item, I)
                  & " is withdrawn: " & Indexes.Reason (Item, I)
                  & (if Indexes.Replacement (Item, I) = "" then ""
                     else "; " & Indexes.Replacement (Item, I)
                     & " replaces it"));
            end if;
         end loop;
      end Say_Withdrawn;

      ------------
      -- Search --
      ------------

      procedure Search is

         type Result_Record is
            record
               Key    : Unbounded_String;
               Source : Positive := 1;
               Line   : Unbounded_String;
            end record;
         --  A package that matches: its name in lower case, which sorts
         --  it, the source that it is in, and the line that says what it
         --  is.

         function "<" (Left, Right : Result_Record) return Boolean
         is (Left.Key < Right.Key
             or else (Left.Key = Right.Key
                      and then Left.Source < Right.Source));

         package Result_Vectors is
           new Ada.Containers.Vectors (Positive, Result_Record);
         package Result_Sorting is new Result_Vectors.Generic_Sorting;

         Have       : constant Installed_Array := Installed;
         Results    : Result_Vectors.Vector;
         Read_Count : Natural := 0;

         function Installed_Majors (Package_Name : String) return String;
         --  The majors of Package_Name that are installed, as "1, 2", or
         --  "" if none is.

         function Matches
           (Item         : Indexes.Index;
            Package_Name : String)
            return Boolean;
         --  Whether every word matches Package_Name in Item: a part of
         --  its name or of its summary, or one of its keywords.

         ----------------------
         -- Installed_Majors --
         ----------------------

         function Installed_Majors (Package_Name : String) return String is
            Majors : Unbounded_String;
         begin
            for H of Have loop
               if Lower (To_String (H.Name)) = Lower (Package_Name) then
                  if Majors /= Null_Unbounded_String then
                     Append (Majors, ", ");
                  end if;
                  Append (Majors, H.Major);
               end if;
            end loop;
            return To_String (Majors);
         end Installed_Majors;

         -------------
         -- Matches --
         -------------

         function Matches
           (Item         : Indexes.Index;
            Package_Name : String)
            return Boolean
         is
            Summary : constant String := Indexes.About (Item, Package_Name);
         begin
            for W in 1 .. Rose.Command_Line.Length (Names) loop
               declare
                  Word       : constant String :=
                    Rose.Command_Line.Element (Names, W);
                  Found_Word : Boolean :=
                    Requests.Is_Part (Word, Package_Name)
                    or else Requests.Is_Part (Word, Summary);
               begin
                  for K in 1 .. Indexes.Keyword_Count (Item, Package_Name)
                  loop
                     exit when Found_Word;
                     Found_Word :=
                       Requests.Is_Keyword
                         (Word, Indexes.Keyword (Item, Package_Name, K));
                  end loop;
                  if not Found_Word then
                     return False;
                  end if;
               end;
            end loop;
            return True;
         end Matches;

      begin
         for S in 1 .. Found_Count loop
            declare
               Item : constant Index_Access := Index_Of (S);
            begin
               if Item /= null then
                  Read_Count := Read_Count + 1;
                  for V in 1 .. Indexes.Version_Count (Item.all) loop
                     declare
                        Package_Name : constant String :=
                          Indexes.Package_Name (Item.all, V);
                     begin
                        if (V = 1
                            or else Indexes.Package_Name (Item.all, V - 1)
                                      /= Package_Name)
                          and then Matches (Item.all, Package_Name)
                        then
                           declare
                              Major    : constant String :=
                                Choices.Newest_Major
                                  (Item.all, Package_Name,
                                   Found (S).Candidates);
                              Position : constant Natural :=
                                (if Major = "" then 0
                                 else Choices.Newest
                                   (Item.all, Package_Name, Major,
                                    Found (S).Candidates));
                              Summary  : constant String :=
                                Indexes.About (Item.all, Package_Name);
                              Majors   : constant String :=
                                Installed_Majors (Package_Name);
                              Result   : constant Result_Record :=
                                (Key    => To_Unbounded_String
                                             (Lower (Package_Name)),
                                 Source => S,
                                 Line   => To_Unbounded_String
                                   ((if Found_Count > 1
                                     then To_String (Found (S).Name) & ":"
                                     else "")
                                    & Package_Name & " "
                                    & (if Position = 0
                                       then "(no version to install)"
                                       else Indexes.Version
                                         (Item.all, Position))
                                    & (if Summary = "" then ""
                                       else "  " & Summary)
                                    & (if Majors = "" then ""
                                       else "  (installed: " & Majors
                                       & ")")));
                           begin
                              Results.Append (Result);
                           end;
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end loop;

         if Read_Count = 0 then
            Fail ("no source could be read");
         end if;

         Result_Sorting.Sort (Results);

         if Results.Is_Empty then
            declare
               Words : Unbounded_String;
            begin
               for W in 1 .. Rose.Command_Line.Length (Names) loop
                  Append (Words, " " & Rose.Command_Line.Element (Names, W));
               end loop;
               Ada.Text_IO.Put_Line
                 (if Words = Null_Unbounded_String
                  then "no packages in the sources"
                  else "no package matches" & To_String (Words));
            end;
         end if;

         for Result of Results loop
            Ada.Text_IO.Put_Line (To_String (Result.Line));
         end loop;
      end Search;

      ------------
      -- Series --
      ------------

      function Series return String is
      begin
         return Image (Rose.Interface_Level.Series_Major) & "."
           & Image (Rose.Interface_Level.Series_Minor);
      end Series;

      -------------
      -- Text_Of --
      -------------

      function Text_Of (Bytes : Ada.Streams.Stream_Element_Array)
                        return String
      is
      begin
         return Text : String (1 .. Natural (Bytes'Length)) do
            for I in Text'Range loop
               Text (I) := Character'Val
                 (Natural (Bytes (Bytes'First
                    + Ada.Streams.Stream_Element_Offset (I - 1))));
            end loop;
         end return;
      end Text_Of;

      ----------------
      -- Write_File --
      ----------------

      procedure Write_File
        (Path  : String;
         Bytes : Ada.Streams.Stream_Element_Array)
      is
         File : Ada.Streams.Stream_IO.File_Type;
      begin
         Ada.Streams.Stream_IO.Create
           (File, Ada.Streams.Stream_IO.Out_File, Path);
         Ada.Streams.Stream_IO.Write (File, Bytes);
         Ada.Streams.Stream_IO.Close (File);
      exception
         when E : others =>
            Fail ("can't write " & Path & ": "
                  & Ada.Exceptions.Exception_Message (E));
      end Write_File;

   begin
      if Action = "search" then
         Read_Sources (Show => False);
         if Found_Count = 0 then
            Fail ("no sources: florist searches only the sources' "
                  & "indexes");
         end if;
         Search;
         return;
      end if;

      if Action = "update" then
         Read_Sources (Show => False);
         if Found_Count = 0 then
            Fail ("no sources: florist updates packages only from their "
                  & "sources");
         end if;
         Choose_Updates;
         if Chosen_Count = 0 then
            Ada.Text_IO.Put_Line ("nothing to update");
            return;
         end if;
      else
         if not Is_Asked then
            Fail (Name & " isn't a package, as leander, leander@1, "
                  & "leander@1.6.0 or rose:leander");
         end if;

         Read_Sources (Show => False);
         if Found_Count = 0 then
            Fail ("no sources: florist installs packages only from "
                  & "archives, with --archive");
         end if;

         --  The version asked for, from the first source that has one.

         declare
            Tried : Natural := 0;
         begin
            for S in 1 .. Found_Count loop
               exit when Chosen_Count > 0;
               if Wanted_Source = ""
                 or else To_String (Found (S).Name) = Wanted_Source
               then
                  Tried := Tried + 1;
                  if Index_Of (S) /= null then
                     Choose_Asked (S);
                  end if;
               end if;
            end loop;

            if Wanted_Source /= "" and then Tried = 0 then
               Fail ("no source is named " & Wanted_Source
                     & ": florist sources lists them");
            elsif Chosen_Count = 0 then
               Fail ("no source has " & What);
            end if;
         end;

         declare
            Package_Name : constant String := To_String (Chosen (1).Name);
            Version      : constant String := To_String (Chosen (1).Version);
            Major        : constant String := To_String (Chosen (1).Major);
            Have         : constant String :=
              Installed_Version (Package_Name, Major);
         begin
            Ada.Text_IO.Put_Line
              ("chose " & Package_Name & " " & Version & " from "
               & To_String (Found (Chosen (1).Source).Name));

            --  A major that is installed is updated, to an older version
            --  only when it is named (ADR 0077, section 6; #2086).

            if Have = Version then
               Fail (Package_Name & " " & Version & " is installed already"
                     & Whose (Package_Name, Major));
            elsif Have /= "" then
               if Whose (Package_Name, Major) /= "" then
                  Fail (Package_Name & " " & Have & " is installed for "
                        & "everyone: sudo packages florist install " & Name
                        & " replaces it");
               elsif Is_Held (Package_Name, Major) then
                  Fail (Package_Name & " " & Major & " is held at " & Have
                        & ": florist unhold " & Package_Name & "@" & Major
                        & " ends the hold");
               end if;
               Chosen (1).Replacing := To_Unbounded_String (Have);
               if Versions.Is_Version (Have)
                 and then Versions.Earlier (Version, Have)
               then
                  Say_Going_Back (Have, Version);
               else
                  Ada.Text_IO.Put_Line ("  in place of " & Have);
               end if;
            end if;
         end;
      end if;

      --  What each chosen version needs, which may choose more.

      declare
         Next : Positive := 1;
      begin
         while Next <= Chosen_Count loop
            Download (Chosen (Next));
            Choose_Needs (Next);
            Next := Next + 1;
         end loop;
      end;

      --  The order of installing: each version after what it needs.

      declare
         Order        : array (1 .. Max_Choices) of Positive;
         Placed_Count : Natural := 0;
         Progress     : Boolean;

         function Needs_Placed (Choice : Positive) return Boolean;
         --  Whether each chosen version that Chosen (Choice) needs has
         --  its place already.

         procedure Place (Choice : Positive);

         ------------------
         -- Needs_Placed --
         ------------------

         function Needs_Placed (Choice : Positive) return Boolean is
            Item : constant Manifests.Manifest :=
              Manifests.To_Manifest (To_String (Chosen (Choice).Manifest));
         begin
            for N in 1 .. Manifests.Needs_Count (Item) loop
               for C in 1 .. Chosen_Count loop
                  if To_String (Chosen (C).Name)
                       = Manifests.Needs_Package (Item, N)
                    and then To_String (Chosen (C).Major)
                               = Manifests.Needs_Major (Item, N)
                    and then not Chosen (C).Placed
                  then
                     return False;
                  end if;
               end loop;
            end loop;
            return True;
         end Needs_Placed;

         -----------
         -- Place --
         -----------

         procedure Place (Choice : Positive) is
         begin
            Chosen (Choice).Placed := True;
            Placed_Count := Placed_Count + 1;
            Order (Placed_Count) := Choice;
         end Place;

      begin
         while Placed_Count < Chosen_Count loop
            Progress := False;
            for C in 1 .. Chosen_Count loop
               if not Chosen (C).Placed and then Needs_Placed (C) then
                  Place (C);
                  Progress := True;
               end if;
            end loop;

            --  Packages that need each other: the packages server
            --  decides.

            if not Progress then
               for C in 1 .. Chosen_Count loop
                  if not Chosen (C).Placed then
                     Place (C);
                  end if;
               end loop;
            end if;
         end loop;

         if Chosen_Count > 1 then
            Ada.Text_IO.Put_Line ("florist installs, in this order:");
            for P in 1 .. Placed_Count loop
               Ada.Text_IO.Put_Line
                 ("  " & To_String (Chosen (Order (P)).Name) & " "
                  & To_String (Chosen (Order (P)).Version));
            end loop;
         end if;

         if not Yes
           and then not Answer_Is_Yes
             (if Chosen_Count > 1 then "Install them?"
              elsif Chosen (1).Replacing = Null_Unbounded_String
              then "Install it?"
              else "Update it?")
         then
            Fail (if Chosen_Count > 1 then "nothing was installed"
                  else To_String (Chosen (1).Name) & " "
                       & To_String (Chosen (1).Version) & " was not "
                       & (if Chosen (1).Replacing = Null_Unbounded_String
                          then "installed" else "updated"));
         end if;

         for P in 1 .. Placed_Count loop
            declare
               Choice       : Choice_Record renames Chosen (Order (P));
               Archive_File : Rose.Interfaces.Files.File.File_Object'Class :=
                 Cache_File (To_String (Choice.Cache));
            begin
               Install_Package
                 (Archive_File, To_String (Choice.Name),
                  To_String (Choice.Version), To_String (Choice.Replacing));
            end;
         end loop;
      end;
   end Install_From_Sources;

   ---------------------
   -- Install_Package --
   ---------------------

   procedure Install_Package
     (From         : in out Rose.Interfaces.Files.File.File_Object'Class;
      Package_Name : String;
      Version      : String;
      Replacing    : String := "")
   is
   begin
      begin
         if Replacing = "" and then For_User then
            User_Packages.Install (From);
         elsif Replacing = "" then
            System_Packages_Service.Install (From);
         elsif For_User then
            User_Packages.Update (From);
         else
            System_Packages_Service.Update (From);
         end if;
      exception
         when E : others =>
            Fail ("the packages server refused "
                  & Package_Name & " " & Version & ": "
                  & Ada.Exceptions.Exception_Message (E));
      end;

      if Replacing = "" then
         Ada.Text_IO.Put_Line ("installed " & Package_Name & " " & Version);
      else
         Ada.Text_IO.Put_Line
           ("updated " & Package_Name & " " & Replacing & " to " & Version);
      end if;
   end Install_Package;

   ---------------
   -- Installed --
   ---------------

   function Installed return Installed_Array is

      function From
        (Position : Positive;
         Everyone : Boolean)
         return Installed_Array;
      --  The packages from Position on, of the system's layer if Everyone,
      --  and of the user's if not.

      ----------
      -- From --
      ----------

      function From
        (Position : Positive;
         Everyone : Boolean)
         return Installed_Array
      is
         Line : constant String := Installed_Line (Position, Everyone);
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
            return From (Position + 1, Everyone);
         end if;
         return Installed_Record'
           (Name    => To_Unbounded_String
                         (Line (Line'First .. First_Space - 1)),
            Major   => To_Unbounded_String
                         (Line (First_Space + 1 .. Second_Space - 1)),
            Version => To_Unbounded_String
                         (Line (Second_Space + 1 .. Line'Last)),
            Everyone => Everyone)
           & From (Position + 1, Everyone);
      end From;

   begin

      --  The user's own come first, so that a user's copy of one of the
      --  system's majors is the one found, as petal finds it.

      if For_User then
         return From (1, Everyone => False) & From (1, Everyone => True);
      else
         return From (1, Everyone => True);
      end if;
   end Installed;

   --------------------
   -- Installed_Line --
   --------------------

   function Installed_Line
     (Position : Positive;
      Everyone : Boolean)
      return String
   is
   begin
      if not Everyone then
         return User_Packages.Installed_At (Position);
      elsif not For_User then
         return System_Packages_Service.Installed_At (Position);
      elsif Installed_Service.Installed_Cap
        = Rose.Capabilities.Null_Capability
      then
         return "";
      else
         return Installed_Service.Installed_At (Position);
      end if;
   end Installed_Line;

   -----------------------
   -- Installed_Version --
   -----------------------

   function Installed_Version
     (Package_Name : String;
      Major        : String)
      return String
   is
   begin
      for H of Installed loop
         if To_String (H.Name) = Package_Name
           and then To_String (H.Major) = Major
         then
            return To_String (H.Version);
         end if;
      end loop;
      return "";
   end Installed_Version;

   -------------
   -- Is_Held --
   -------------

   function Is_Held (Package_Name, Major : String) return Boolean is
   begin
      if For_User then
         return User_Packages.Is_Held (Package_Name, Major);
      else
         return System_Packages_Service.Is_Held (Package_Name, Major);
      end if;
   exception
      when others =>
         return False;
   end Is_Held;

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

   ----------
   -- List --
   ----------

   procedure List is
      Have : constant Installed_Array := Installed;

      function Archive_Gone (Package_Name, Major : String) return Boolean;
      --  Whether the user has deleted the archive of the user's own
      --  package Package_Name in Major from home/packages.

      ------------------
      -- Archive_Gone --
      ------------------

      function Archive_Gone (Package_Name, Major : String) return Boolean is
      begin
         return User_Packages.Archive_Deleted (Package_Name, Major);
      exception
         when others =>
            return False;
      end Archive_Gone;

   begin
      if Have'Length = 0 then
         Ada.Text_IO.Put_Line ("no packages are installed");
         return;
      end if;

      for H of Have loop
         declare
            Package_Name : constant String := To_String (H.Name);
            Major        : constant String := To_String (H.Major);
            Needers      : constant String :=
              Needed_By (Package_Name, Major, Everywhere => H.Everyone);
            Owner        : constant String :=
              (if not For_User then ""
               elsif H.Everyone then ", the system's"
               else ", yours");
            Held         : constant Boolean :=
              H.Everyone /= For_User and then Is_Held (Package_Name, Major);
            --  Florist sees the holds of the layer that it works on.
         begin
            Ada.Text_IO.Put_Line
              (Package_Name & " " & Major & " " & To_String (H.Version)
               & Owner & (if Held then ", held" else "")
               & (if Needers = ""
                  then ", nothing needs it"
                  else ", needed by " & Needers));
            if For_User and then not H.Everyone
              and then Archive_Gone (Package_Name, Major)
            then
               Ada.Text_IO.Put_Line
                 ("  its archive was deleted from home/packages: "
                  & "florist remove " & Package_Name & "@" & Major
                  & " removes it");
            end if;
         end;
      end loop;
   end List;

   -------------------
   -- Lowest_Needed --
   -------------------

   function Lowest_Needed (Package_Name, Major : String) return String is
      Result   : Unbounded_String;
      Position : Positive := 1;
   begin
      loop
         declare
            Line   : constant String :=
              Need_Line (Position, Everyone => not For_User);
            Lowest : constant String := Field (Line, 5);
         begin
            exit when Line = "";
            if Field (Line, 3) = Package_Name
              and then Field (Line, 4) = Major
              and then Versions.Is_Version (Lowest)
              and then (Result = Null_Unbounded_String
                        or else Versions.Earlier
                          (To_String (Result), Lowest))
            then
               Result := To_Unbounded_String (Lowest);
            end if;
         end;
         Position := Position + 1;
      end loop;
      return To_String (Result);
   end Lowest_Needed;

   ---------------
   -- Needed_By --
   ---------------

   function Need_Line
     (Position : Positive;
      Everyone : Boolean)
      return String
   is
   begin
      if not Everyone then
         return User_Packages.Need_At (Position);
      elsif not For_User then
         return System_Packages_Service.Need_At (Position);
      elsif Installed_Service.Installed_Cap
        = Rose.Capabilities.Null_Capability
      then
         return "";
      else
         return Installed_Service.Need_At (Position);
      end if;
   end Need_Line;

   ---------------
   -- Needed_By --
   ---------------

   function Needed_By
     (Package_Name, Major : String;
      Everywhere          : Boolean := False)
      return String
   is
      Wanted : constant String :=
                 " " & Lower (Package_Name) & " " & Lower (Major);
      Result : Unbounded_String;

      procedure Scan (Everyone : Boolean);
      --  Add the needers of the system's layer if Everyone, and of the
      --  user's if not.

      ----------
      -- Scan --
      ----------

      procedure Scan (Everyone : Boolean) is
         Position : Positive := 1;
      begin
         loop
            declare
               Need  : constant String := Need_Line (Position, Everyone);
               Space : Natural := 0;
               Last  : Natural := Need'Last;
               Count : Natural := 0;
            begin
               exit when Need = "";

               --  "<name> <major> <needed name> <needed major> <lowest
               --  version>": the needer is the text before the second
               --  space, and what it needs is between that and the
               --  fourth, or the end if an older server left out the
               --  lowest version (#2086).

               for I in Need'Range loop
                  if Need (I) = ' ' then
                     Count := Count + 1;
                     if Count = 2 then
                        Space := I;
                     elsif Count = 4 then
                        Last := I - 1;
                        exit;
                     end if;
                  end if;
               end loop;

               if Space > 0
                 and then Lower (Need (Space .. Last)) = Wanted
               then
                  if Result /= Null_Unbounded_String then
                     Append (Result, ", ");
                  end if;
                  Append (Result, Need (Need'First .. Space - 1));
               end if;
            end;
            Position := Position + 1;
         end loop;
      end Scan;

   begin
      Scan (Everyone => not For_User);
      if For_User and then Everywhere then
         Scan (Everyone => True);
      end if;
      return To_String (Result);
   end Needed_By;

   ------------------
   -- Read_Sources --
   ------------------

   procedure Read_Sources (Show : Boolean) is

      Max_Entries : constant := 32;
      --  The most sources, and the most keys of one source, that a layer
      --  is read for: florist reads a few, not a mirror list.

      type Name_Array is array (1 .. Max_Entries) of Unbounded_String;

      System_Names : Name_Array;
      System_Count : Natural := 0;
      --  The system's sources that were shown, which a user's can't have
      --  the names of.

      Shown_Count  : Natural := 0;

      function Hex (Digest : Rose.Crypto.SHA_256.Digest) return String;
      --  The first eight bytes of Digest, in hexadecimal: a key's id, as
      --  check-package and make-package show it.

      procedure List_Layer
        (Tree  : Rose.Capabilities.Capability;
         Path  : String;
         Owner : String);
      --  Read the sources at Path in Tree, the system's or the user's
      --  layer, as Owner says.

      function Use_Of (Text : String) return Package_Signatures.Key_Use;
      --  The use of a key, from the word that its text starts with.

      ---------
      -- Hex --
      ---------

      function Hex (Digest : Rose.Crypto.SHA_256.Digest) return String is
         Hex_Digits : constant String := "0123456789abcdef";
         Result     : String (1 .. 16);
      begin
         for I in 0 .. 7 loop
            declare
               Byte : constant Natural :=
                 Natural (Digest (Digest'First
                          + System.Storage_Elements.Storage_Offset (I)));
            begin
               Result (2 * I + 1) := Hex_Digits (Byte / 16 + 1);
               Result (2 * I + 2) := Hex_Digits (Byte mod 16 + 1);
            end;
         end loop;
         return Result;
      end Hex;

      ----------------
      -- List_Layer --
      ----------------

      procedure List_Layer
        (Tree  : Rose.Capabilities.Capability;
         Path  : String;
         Owner : String)
      is
         Settings : Rose.Configuration.Settings :=
           Rose.Configuration.Open (Tree);
         Entries  : Name_Array;
         Count    : Natural := 0;
         Listed   : array (1 .. Max_Entries) of Boolean :=
           [others => False];

         procedure Add_Entry (Name : String);
         --  Add Name, an entry of Path, to Entries, unless it is order.

         function Entry_Index (Name : String) return Natural;
         --  The index of Name in Entries, or 0.

         procedure List_Source (Name : String);
         --  Write the source Name, or say why it is skipped.

         procedure Skip (Name, Why : String);
         --  Say that the source Name is skipped, and Why.

         ---------------
         -- Add_Entry --
         ---------------

         procedure Add_Entry (Name : String) is
         begin
            if Name /= "order" and then Count < Max_Entries then
               Count := Count + 1;
               Entries (Count) := To_Unbounded_String (Name);
            end if;
         end Add_Entry;

         -----------------
         -- Entry_Index --
         -----------------

         function Entry_Index (Name : String) return Natural is
         begin
            for I in 1 .. Count loop
               if To_String (Entries (I)) = Name then
                  return I;
               end if;
            end loop;
            return 0;
         end Entry_Index;

         -----------------
         -- List_Source --
         -----------------

         procedure List_Source (Name : String) is
            Base     : constant String := Path & "/" & Name;
            Url      : constant String :=
              Rose.Configuration.Get_String (Settings, Base & "/url", "");
            Keys     : Name_Array;
            Key_Count : Natural := 0;
            Lines    : Unbounded_String;
            Problem  : Unbounded_String;
            Source_Keys : Package_Signatures.Trusted_Key_Array
              (1 .. Max_Keys);
            Source_Key_Count : Natural := 0;
            Age_Days : Natural := 0;
            Candidates : Boolean := False;

            procedure Add_Key (Key : String);
            --  Add the key Key to Keys, in order of its name.

            procedure Add_Line (Line : String);
            --  Add Line to what is written for the source.

            -------------
            -- Add_Key --
            -------------

            procedure Add_Key (Key : String) is
               Position : Positive := Key_Count + 1;
            begin
               if Key_Count = Max_Entries then
                  return;
               end if;
               while Position > 1
                 and then To_String (Keys (Position - 1)) > Key
               loop
                  Keys (Position) := Keys (Position - 1);
                  Position := Position - 1;
               end loop;
               Keys (Position) := To_Unbounded_String (Key);
               Key_Count := Key_Count + 1;
            end Add_Key;

            --------------
            -- Add_Line --
            --------------

            procedure Add_Line (Line : String) is
            begin
               Append (Lines, "  " & Line & Character'Val (10));
            end Add_Line;

         begin
            if Url = "" then
               Problem := To_Unbounded_String ("it has no url");
            elsif not Sources.Is_Url (Url) then
               Problem := To_Unbounded_String
                 ("its url isn't an http one: " & Url);
            end if;

            Rose.Configuration.Iterate_Children
              (Settings, Base & "/keys", Add_Key'Access);

            for K in 1 .. Key_Count loop
               declare
                  Key  : constant String := To_String (Keys (K));
                  Text : constant String :=
                    (if Sources.Is_Source_Name (Key)
                     then Rose.Configuration.Get_String
                       (Settings, Base & "/keys/" & Key, "")
                     else "");
               begin
                  if not Sources.Is_Source_Name (Key) then
                     Problem := To_Unbounded_String
                       ("its key " & Key & " has a name that isn't one "
                        & "of letters, digits and dashes");
                  else
                     case Sources.Check_Key (Text) is
                        when Sources.Valid_Key =>
                           Add_Line
                             ("key " & Key & ": " & Sources.Key_Use (Text)
                              & ", id "
                              & Hex (Package_Signatures.Key_Id
                                (Sources.Key_Point (Text))));
                           if Source_Key_Count < Max_Keys then
                              Source_Key_Count := Source_Key_Count + 1;
                              Source_Keys (Source_Key_Count) :=
                                (Point  => Sources.Key_Point (Text),
                                 Use_As => Use_Of (Sources.Key_Use (Text)));
                           end if;
                        when Sources.No_Point | Sources.Bad_Use =>
                           Problem := To_Unbounded_String
                             ("its key " & Key & " doesn't start with "
                              & "test, release or nightly");
                        when Sources.Bad_Point =>
                           Problem := To_Unbounded_String
                             ("its key " & Key & " isn't a use and 128 "
                              & "hexadecimal digits");
                     end case;
                  end if;
               end;
            end loop;

            if Key_Count = 0 and then Problem = Null_Unbounded_String then
               Problem := To_Unbounded_String ("it has no keys");
            end if;

            if Rose.Configuration.Has (Settings, Base & "/longest-age") then
               declare
                  Age : constant String :=
                    Rose.Configuration.Get_String
                      (Settings, Base & "/longest-age");
               begin
                  if Sources.Is_Longest_Age (Age) then
                     Add_Line ("longest age: " & Age
                               & (if Age = "1" then " day" else " days"));
                     Age_Days := Sources.Longest_Age (Age);
                  else
                     Problem := To_Unbounded_String
                       ("its longest-age isn't a number of days: " & Age);
                  end if;
               end;
            end if;

            if Rose.Configuration.Has (Settings, Base & "/candidates") then
               declare
                  Text : constant String :=
                    Rose.Configuration.Get_String
                      (Settings, Base & "/candidates");
               begin
                  if Sources.Is_Candidates (Text) then
                     Candidates := Text = "offer";
                     if Candidates then
                        Add_Line ("release candidates: offered");
                     end if;
                  else
                     Problem := To_Unbounded_String
                       ("its candidates isn't offer or never: " & Text);
                  end if;
               end;
            end if;

            if Problem /= Null_Unbounded_String then
               Skip (Name, To_String (Problem));
               return;
            end if;

            if Show then
               Ada.Text_IO.Put_Line
                 (Name & "  " & Url & "  (" & Owner & ")");
               Ada.Text_IO.Put (To_String (Lines));
            end if;
            Shown_Count := Shown_Count + 1;
            if Found_Count < Max_Sources then
               Found_Count := Found_Count + 1;
               Found (Found_Count) :=
                 (Name        => To_Unbounded_String (Name),
                  Url         => To_Unbounded_String (Url),
                  Owner       => To_Unbounded_String (Owner),
                  Keys        => Source_Keys,
                  Key_Count   => Source_Key_Count,
                  Longest_Age => Age_Days,
                  Candidates  => Candidates);
            end if;
            if Owner = "system" and then System_Count < Max_Entries then
               System_Count := System_Count + 1;
               System_Names (System_Count) := To_Unbounded_String (Name);
            end if;
         exception
            when E : others =>
               Skip (Name, "it can't be read: "
                     & Ada.Exceptions.Exception_Message (E));
         end List_Source;

         ----------
         -- Skip --
         ----------

         procedure Skip (Name, Why : String) is
         begin
            Ada.Text_IO.Put_Line
              ("skipped the " & Owner & " source " & Name & ": " & Why);
         end Skip;

      begin
         if Rose.Configuration.Layer_Count (Settings) = 0 then
            return;
         end if;

         Rose.Configuration.Iterate_Children
           (Settings, Path, Add_Entry'Access);

         declare
            Order : constant String :=
              Rose.Configuration.Get_String (Settings, Path & "/order", "");
         begin
            for W in 1 .. Sources.Word_Count (Order) loop
               declare
                  Name  : constant String := Sources.Word (Order, W);
                  Index : constant Natural :=
                    (if Sources.Is_Source_Name (Name)
                     then Entry_Index (Name) else 0);
               begin
                  if not Sources.Is_Source_Name (Name) then
                     Skip (Name, "it isn't a source's name");
                  elsif Index = 0 then
                     Skip (Name, "it is in sources/order, but has no entry");
                  elsif Listed (Index) then
                     Skip (Name, "it is in sources/order twice");
                  else
                     Listed (Index) := True;
                     if Owner /= "system"
                       and then (for some I in 1 .. System_Count
                                 => To_String (System_Names (I)) = Name)
                     then
                        Skip (Name, "a system source has that name");
                     else
                        List_Source (Name);
                     end if;
                  end if;
               end;
            end loop;
         end;

         for I in 1 .. Count loop
            if not Listed (I) then
               Skip (To_String (Entries (I)), "it isn't in sources/order");
            end if;
         end loop;

         Rose.Configuration.Close (Settings);
      exception
         when E : others =>
            Rose.Configuration.Close (Settings);
            Ada.Text_IO.Put_Line
              ("skipped the " & Owner & " sources: they can't be read: "
               & Ada.Exceptions.Exception_Message (E));
      end List_Layer;

      ------------
      -- Use_Of --
      ------------

      function Use_Of (Text : String) return Package_Signatures.Key_Use is
      begin
         if Text = "release" then
            return Package_Signatures.Release_Key;
         elsif Text = "nightly" then
            return Package_Signatures.Nightly_Key;
         else
            return Package_Signatures.Test_Key;
         end if;
      end Use_Of;

   begin
      if Package_Library.Directory_Cap
        /= Rose.Capabilities.Null_Capability
      then
         List_Layer (Package_Library.Tree_Cap, System_Sources, "system");
      end if;
      if Package_State.Writable_Directory_Cap
        /= Rose.Capabilities.Null_Capability
      then
         List_Layer (Package_State.Tree_Cap, User_Sources, "user");
      end if;

      if Show and then Shown_Count = 0 then
         Ada.Text_IO.Put_Line
           ("no sources: florist installs packages only from archives, "
            & "with --archive");
      end if;
   end Read_Sources;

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
         Match        : constant Installed_Record :=
           Choose_Installed
             ((if At_Sign = 0 then Name
               else Name (Name'First .. At_Sign - 1)),
              (if At_Sign = 0 then ""
               else Name (At_Sign + 1 .. Name'Last)));
         Package_Name : constant String := To_String (Match.Name);
         Major        : constant String := To_String (Match.Major);
         Needers      : constant String := Needed_By (Package_Name, Major);
      begin
         if Needers /= "" then
            Fail (Package_Name & " " & Major & " is needed by "
                  & Needers & ", so it isn't removed");
         end if;

         begin
            if For_User then
               User_Packages.Remove (Package_Name, Major);
            else
               System_Packages_Service.Remove (Package_Name, Major);
            end if;
         exception
            when E : others =>
               Fail ("the packages server refused to remove "
                     & Package_Name & " " & Major & ": "
                     & Ada.Exceptions.Exception_Message (E));
         end;

         Ada.Text_IO.Put_Line ("removed " & Package_Name & " " & Major);
      end;
   end Remove;

   ------------
   -- Unhold --
   ------------

   procedure Unhold is
      At_Sign : Natural := 0;
   begin
      for I in Name'Range loop
         if Name (I) = '@' then
            At_Sign := I;
         end if;
      end loop;

      if At_Sign = 0
        or else not Versions.Is_Major (Name (At_Sign + 1 .. Name'Last))
      then
         Fail ("unhold needs a package and its major, as florist unhold "
               & "leander@1");
      end if;

      declare
         Major        : constant String := Name (At_Sign + 1 .. Name'Last);
         Match        : constant Installed_Record :=
           Choose_Installed (Name (Name'First .. At_Sign - 1), Major);
         Package_Name : constant String := To_String (Match.Name);
      begin
         begin
            if For_User then
               User_Packages.Unhold (Package_Name, Major);
            else
               System_Packages_Service.Unhold (Package_Name, Major);
            end if;
         exception
            when E : others =>
               Fail ("the packages server refused to end the hold on "
                     & Package_Name & " " & Major & ": "
                     & Ada.Exceptions.Exception_Message (E));
         end;

         Ada.Text_IO.Put_Line
           ("ended the hold on " & Package_Name & " " & Major);
      end;
   end Unhold;

   -----------
   -- Whose --
   -----------

   function Whose (Package_Name, Major : String) return String is
   begin
      if For_User then
         for H of Installed loop
            if To_String (H.Name) = Package_Name
              and then To_String (H.Major) = Major
            then
               return (if H.Everyone then " for everyone" else "");
            end if;
         end loop;
      end if;
      return "";
   end Whose;

begin
   if Action /= "search" and then Rose.Command_Line.Length (Names) > 1 then
      Fail ("florist " & Action & " takes one package, not"
            & Natural'Image (Rose.Command_Line.Length (Names)));
   end if;

   if Action = "sources" then
      Read_Sources (Show => True);
      return;
   end if;

   if System_Packages_Service.Maintenance_Cap
     = Rose.Capabilities.Null_Capability
     and then not For_User
   then
      Fail ("no packages to work on: the session gave none of your own, "
            & "and sudo packages florist gives the system's");
   end if;

   if For_User then
      Check_Needs;
   end if;

   if Action = "install" then
      if Archive.File_Cap /= Rose.Capabilities.Null_Capability then
         Install (Archive);
      elsif Name /= "" then
         Install_From_Sources;
      else
         Fail ("give a package to install, as florist install "
               & "leander, or an archive, with --archive PATH");
      end if;
   elsif Action = "update" then
      Install_From_Sources;
   elsif Action = "hold" then
      Hold;
   elsif Action = "unhold" then
      Unhold;
   elsif Action = "remove" then
      Remove;
   elsif Action = "list" then
      List;
   elsif Action = "search" then
      Install_From_Sources;
   else
      Fail ("unknown action " & Action
            & ": install, update, hold, unhold, remove, list, search or "
            & "sources");
   end if;
end Rose.Core.Florist;
