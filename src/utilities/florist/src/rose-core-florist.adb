with Ada.Characters.Handling;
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
   Name                    : String := "";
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
      end record;
   --  A well-formed source: its name, its url, whose it is, "system" or
   --  "user", its keys, and its longest age in days, or 0 if it gives
   --  none.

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
      end record;

   type Installed_Array is array (Positive range <>) of Installed_Record;

   procedure Fail (Message : String)
     with No_Return;
   --  Fail the command with Message, which the shell shows.

   procedure Install
     (From : in out Rose.Interfaces.Files.File.File_Object'Class);
   --  Install the package whose archive is From: florist install
   --  --archive ARCHIVE, and the archive that florist install NAME
   --  downloads.

   procedure Install_By_Name;
   --  florist install [SOURCE:]NAME@VERSION: find the version in the
   --  sources' indexes, download its archive into the cache, and install
   --  it (ADR 0077, section 7; #2390).

   function Installed return Installed_Array;
   --  The packages that the system's layer has, in its order.

   procedure List;
   --  florist list.


   function Lower (Text : String) return String
     renames Ada.Characters.Handling.To_Lower;

   function Needed_By (Package_Name, Major : String) return String;
   --  The packages that need Package_Name in Major, as "A 1, B 2", or ""
   --  if none do.

   procedure Read_Sources (Show : Boolean);
   --  Read the system's sources, then the user's, into Found. If Show,
   --  write each one, as florist sources does. A source that isn't well
   --  formed is named and skipped either way.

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

   procedure Install
     (From : in out Rose.Interfaces.Files.File.File_Object'Class)
   is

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
      --  Read From into Archive_Bytes, and load Tree from them.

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
           Ada.Streams.Stream_Element_Offset (From.Size);
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := From.Open_Reader;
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
               System_Packages_Service.Install (From);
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

   ---------------------
   -- Install_By_Name --
   ---------------------

   procedure Install_By_Name is

      package Requests renames Rose.Packages.Requests;
      use type Requests.Wanted_Kind;

      Max_Download : constant := 64 * 1024 * 1024;
      --  The most bytes that florist reads from a URL, an index or an
      --  archive.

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

      procedure Install_From
        (Source   : Source_Record;
         Item     : Indexes.Index;
         Position : Positive);
      --  Download the archive of the version at Position in Item,
      --  Source's index, into the cache, check it against the index's
      --  hash, and install it.

      function Read_File (Path : String) return String;
      --  The bytes of the file Path, as text.

      function Read_Index
        (Source     : Source_Record;
         Cache_Name : String)
         return Indexes.Index;
      --  Read Source's index for this series and target into the cache,
      --  as Cache_Name.index and Cache_Name.signature, verify it, check
      --  its age and its sequence number, and return it.

      function Text_Of (Bytes : Ada.Streams.Stream_Element_Array)
                        return String;

      procedure Write_File
        (Path  : String;
         Bytes : Ada.Streams.Stream_Element_Array);
      --  Make the file Path, with Bytes. Fails if it can't be written.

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
               System_Packages_Service.Check_Index
                 (Index_File, Signature_File);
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

      ------------------
      -- Install_From --
      ------------------

      procedure Install_From
        (Source   : Source_Record;
         Item     : Indexes.Index;
         Position : Positive)
      is
         Package_Name : constant String :=
           Indexes.Package_Name (Item, Position);
         Version      : constant String := Indexes.Version (Item, Position);
         Archive_Name : constant String := Indexes.Archive (Item, Position);
         Cache_Name   : constant String :=
           To_String (Source.Name) & "-" & Archive_Name;
      begin
         if Indexes.Is_Withdrawn (Item, Position) then
            Fail (Package_Name & " " & Version & " was withdrawn: "
                  & Indexes.Reason (Item, Position)
                  & (if Indexes.Replacement (Item, Position) = ""
                     then ""
                     else "; " & Indexes.Replacement (Item, Position)
                     & " replaces it"));
         end if;

         declare
            Bytes : constant Bytes_Access :=
              Fetch (Base_Url (Source) & Archive_Name);
         begin
            if Hash (Bytes.all) /= Indexes.Archive_Hash (Item, Position) then
               Fail ("the archive of " & Package_Name & " " & Version
                     & " isn't the one that the index of "
                     & To_String (Source.Name) & " names: its hash differs");
            end if;
            Write_File ("//cache/" & Cache_Name, Bytes.all);
         end;

         declare
            Archive_File : Rose.Interfaces.Files.File.File_Object'Class :=
              Cache_File (Cache_Name);
         begin
            Install (Archive_File);
         end;
      end Install_From;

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
      if not Requests.Is_Request (Name) then
         Fail (Name & " isn't a package and a version, as leander@1.6.0 "
               & "or rose:leander@1.6.0");
      elsif Requests.Wanted (Name) /= Requests.One_Version then
         Fail ("name a version, as " & Requests.Name (Name)
               & "@1.0.0: choosing one comes with #2085");
      end if;

      Read_Sources (Show => False);

      declare
         Wanted_Source  : constant String :=
           (if Requests.Has_Source (Name) then Requests.Source (Name)
            else "");
         Wanted_Name    : constant String := Requests.Name (Name);
         Wanted_Version : constant String := Requests.Version (Name);
         Tried          : Natural := 0;
         Final          : Boolean := False;
         --  Set once a version is chosen: what fails after that ends
         --  florist, rather than skipping the source.
      begin
         for S in 1 .. Found_Count loop
            declare
               Source      : Source_Record renames Found (S);
               Source_Name : constant String := To_String (Source.Name);
            begin
               if Wanted_Source = "" or else Source_Name = Wanted_Source then
                  Tried := Tried + 1;
                  declare
                     Item     : constant Indexes.Index :=
                       Read_Index
                         (Source, Source_Name & "-" & Series & "-" & Target);
                     Position : Natural := 0;
                  begin
                     for I in 1 .. Indexes.Version_Count (Item) loop
                        if Requests.Is_Named
                          (Wanted_Name, Indexes.Package_Name (Item, I))
                          and then Indexes.Version (Item, I) = Wanted_Version
                        then
                           if Position /= 0
                             and then Indexes.Package_Name (Item, Position)
                                        /= Indexes.Package_Name (Item, I)
                           then
                              Final := True;
                              Fail (Wanted_Name & " could be "
                                    & Indexes.Package_Name (Item, Position)
                                    & " or " & Indexes.Package_Name (Item, I)
                                    & ": name one in full");
                           end if;
                           Position := I;
                        end if;
                     end loop;

                     if Position /= 0 then
                        Final := True;
                        Install_From (Source, Item, Position);
                        return;
                     end if;

                     Ada.Text_IO.Put_Line
                       ("  " & Source_Name & " doesn't have " & Wanted_Name
                        & " " & Wanted_Version);
                  end;
               end if;
            exception
               when E : Rose.Command_Line.Command_Failed =>
                  if Final or else Wanted_Source /= "" then
                     raise;
                  end if;
                  Ada.Text_IO.Put_Line
                    ("skipped the source " & Source_Name & ": "
                     & Ada.Exceptions.Exception_Message (E));
            end;
         end loop;

         if Wanted_Source /= "" and then Tried = 0 then
            Fail ("no source is named " & Wanted_Source
                  & ": florist sources lists them");
         elsif Found_Count = 0 then
            Fail ("no sources: florist installs packages only from "
                  & "archives, with --archive");
         end if;
         Fail ("no source has " & Wanted_Name & " " & Wanted_Version);
      end;
   end Install_By_Name;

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
                  Longest_Age => Age_Days);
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
   if Action = "sources" then
      Read_Sources (Show => True);
      return;
   end if;

   if System_Packages_Service.Maintenance_Cap
     = Rose.Capabilities.Null_Capability
   then
      Fail ("no packages to work on: run it as sudo packages florist "
            & "for the system's packages (each user's own packages come "
            & "with #2083)");
   end if;

   if Action = "install" then
      if Archive.File_Cap /= Rose.Capabilities.Null_Capability then
         Install (Archive);
      elsif Name /= "" then
         Install_By_Name;
      else
         Fail ("give a version to install, as florist install "
               & "leander@1.6.0, or an archive, with --archive PATH");
      end if;
   elsif Action = "remove" then
      Remove;
   elsif Action = "list" then
      List;
   else
      Fail ("unknown action " & Action
            & ": install, remove, list or sources");
   end if;
end Rose.Core.Florist;
