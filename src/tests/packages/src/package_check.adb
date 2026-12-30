--  package_check: Rose.Packages on the host (#2073), for
--  scripts/test-packages, which checks that it agrees with
--  scripts/package-format.py.
--
--    package_check manifest FILE...
--       Check the manifest in each FILE, and print "FILE: ok", or
--       "FILE: problem KIND LINE". For a valid one, print its header, as
--       "header PACKAGE VERSION STATE SERIES LEVEL TARGET", then
--       "summary TEXT", "keyword WORD" for each keyword, "entry PATH HASH"
--       for each entry, "command NAME" for each command, and "needs
--       PACKAGE MAJOR VERSION" for each dependency.
--
--    package_check versions FILE
--       For each line of FILE, print "version MAJOR", with " dev" for a
--       -dev version and " nightly" for a -dev.YYYYMMDD one (#2387),
--       "major" for a major, or "neither".
--
--    package_check order FILE
--       Each line of FILE is two versions, or two majors, "A B": print
--       "earlier" if A comes before B, or "not".
--
--    package_check index FILE...
--       Check the index in each FILE (#2388), and print "FILE: ok", or
--       "FILE: problem KIND LINE". For a valid one, print its header, as
--       "header SOURCE SERIES TARGET SEQUENCE PUBLISHED", then "version
--       NAME VERSION ARCHIVE HASH" for each version, followed by
--       "withdrawn REPLACEMENT REASON" for a withdrawn one, with "-" for
--       no replacement, and then "newest NAME MAJOR VERSION" for each
--       package's major, in the order of their first versions, with "-"
--       if every version of the major is withdrawn, and then "about NAME
--       SUMMARY" and "keywords NAME KEYWORD..." for each package that has
--       them (#2421), in the order of the packages.
--
--    package_check index-signature INDEX SIGNATURE KEY...
--       Check that the file SIGNATURE is a signature of the file INDEX by
--       one of the keys in the key files KEY..., and print "ok", or
--       "signature RESULT".
--
--    package_check check ARCHIVE KEY...
--       Check the package ARCHIVE as a packages server would, trusting
--       the keys in the key files KEY... (make-package-key's, public or
--       private), and print "ok", or each problem on a line of its own:
--       "not-a-zip", "no-manifest", "no-signature", "manifest KIND LINE",
--       "not-in-manifest PATH", "missing PATH", "hash PATH",
--       "unreadable PATH", or "signature RESULT".
--
--  The exit status is 0 for "ok", 1 for problems, and 2 for a command
--  line or a key file that it can't use.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with System.Storage_Elements;

with DCF.Streams;

with Rose.Crypto.SHA_256;
with Rose.Packages.Indexes;
with Rose.Packages.Manifests;
with Rose.Packages.Signatures;
with Rose.Packages.Versions;

with Zip_Trees;

procedure Package_Check is

   use Ada.Strings.Unbounded;
   use System.Storage_Elements;
   use type Ada.Streams.Stream_Element_Offset;
   use type Zip_Trees.Node_Id;

   package Command_Line renames Ada.Command_Line;
   package Indexes renames Rose.Packages.Indexes;
   package Manifests renames Rose.Packages.Manifests;
   package Signatures renames Rose.Packages.Signatures;
   package Versions renames Rose.Packages.Versions;

   Usage_Error : exception;

   function Argument (Index : Positive) return String
     renames Command_Line.Argument;

   procedure Check_Archive;
   --  package_check check

   procedure Check_Index_Signature;
   --  package_check index-signature

   procedure Check_Indexes;
   --  package_check index

   procedure Check_Manifests;
   --  package_check manifest

   procedure Check_Order;
   --  package_check order

   procedure Check_Versions;
   --  package_check versions

   function Entry_Bytes
     (Tree : in out Zip_Trees.Zip_Tree;
      Node : Zip_Trees.Valid_Node_Id)
      return Storage_Array;
   --  The contents of the file Node

   procedure Entry_Hash
     (Tree   : in out Zip_Trees.Zip_Tree;
      Node   : Zip_Trees.Valid_Node_Id;
      Result : out Rose.Crypto.SHA_256.Digest);
   --  The SHA-256 of the file Node

   function Hex (Data : Storage_Array) return String;
   --  Data in lower-case hexadecimal

   function Lookup
     (Tree : Zip_Trees.Zip_Tree;
      Path : String)
      return Zip_Trees.Node_Id;
   --  The file at Path, or No_Node

   function Read_File (Path : String) return String;
   --  The bytes of the file Path

   function Read_Key (Path : String) return Signatures.Trusted_Key;
   --  The key in the key file Path

   function To_String (Data : Storage_Array) return String;

   -------------------
   -- Check_Archive --
   -------------------

   procedure Check_Archive is
      Source   : aliased DCF.Streams.File_Zipstream :=
        DCF.Streams.Open (Argument (2));
      Tree     : Zip_Trees.Zip_Tree;
      Problems : Natural := 0;
      Keys     : Signatures.Trusted_Key_Array
        (1 .. Command_Line.Argument_Count - 2);

      procedure Report (Text : String);
      --  Print the problem Text

      ------------
      -- Report --
      ------------

      procedure Report (Text : String) is
      begin
         Ada.Text_IO.Put_Line (Text);
         Problems := Problems + 1;
      end Report;

   begin
      for Index in Keys'Range loop
         Keys (Index) := Read_Key (Argument (Index + 2));
      end loop;

      begin
         Tree.Load (Source'Unchecked_Access);
      exception
         when Zip_Trees.Not_A_Tree =>
            Report ("not-a-zip");
            Command_Line.Set_Exit_Status (1);
            return;
      end;

      declare
         Manifest_Node  : constant Zip_Trees.Node_Id :=
           Lookup (Tree, "manifest");
         Signature_Node : constant Zip_Trees.Node_Id :=
           Lookup (Tree, "signature");
      begin
         if Manifest_Node = Zip_Trees.No_Node then
            Report ("no-manifest");
            Command_Line.Set_Exit_Status (1);
            return;
         end if;

         if Signature_Node = Zip_Trees.No_Node then
            Report ("no-signature");
         end if;

         declare
            Manifest : constant Manifests.Manifest :=
              Manifests.To_Manifest
                (To_String (Entry_Bytes (Tree, Manifest_Node)));
            Seen     : Natural := 0;
         begin
            if not Manifests.Is_Valid (Manifest) then
               Report ("manifest "
                       & Manifests.Problem_Kind'Image
                           (Manifests.Problem (Manifest))
                       & Natural'Image (Manifests.Problem_Line (Manifest)));
            else
               for Node in Zip_Trees.Root + 1 .. Tree.Last_Node loop
                  if not Tree.Is_Directory (Node)
                    and then Node /= Manifest_Node
                    and then Node /= Signature_Node
                  then
                     declare
                        Path  : constant String := Tree.Path (Node);
                        Index : constant Natural :=
                          Manifests.Find_Entry (Manifest, Path);
                        Hash  : Rose.Crypto.SHA_256.Digest;
                     begin
                        if Index = 0 then
                           Report ("not-in-manifest " & Path);
                        else
                           Seen := Seen + 1;
                           Entry_Hash (Tree, Node, Hash);
                           if Hash /= Manifests.Entry_Hash (Manifest, Index)
                           then
                              Report ("hash " & Path);
                           end if;
                        end if;
                     exception
                        when Zip_Trees.Unreadable_File
                           | Zip_Trees.Damaged_File =>
                           Report ("unreadable " & Path);
                     end;
                  end if;
               end loop;

               if Seen < Manifests.Entry_Count (Manifest) then
                  for Index in 1 .. Manifests.Entry_Count (Manifest) loop
                     declare
                        Path : constant String :=
                          Manifests.Entry_Path (Manifest, Index);
                     begin
                        if Lookup (Tree, Path) = Zip_Trees.No_Node then
                           Report ("missing " & Path);
                        end if;
                     end;
                  end loop;
               end if;
            end if;

            if Signature_Node /= Zip_Trees.No_Node then
               declare
                  use type Signatures.Check_Result;
                  Valid  : constant Boolean :=
                    Manifests.Is_Valid (Manifest);
                  Result : constant Signatures.Check_Result :=
                    Signatures.Check
                      (Manifest_Text => Manifests.Text (Manifest),
                       Signature     => Entry_Bytes (Tree, Signature_Node),
                       Keys          => Keys,
                       Kind          =>
                         (if Valid
                          then Versions.Kind_Of (Manifests.Version (Manifest))
                          else Versions.Release_Version));
               begin

                  --  A manifest that isn't valid has no version to hold
                  --  against the key's use, as check-package has none.

                  if Result /= Signatures.Verified
                    and then (Valid
                              or else Result
                                /= Signatures.Not_Nightly_By_Nightly_Key)
                  then
                     Report ("signature "
                             & Signatures.Check_Result'Image (Result));
                  end if;
               end;
            end if;
         end;
      end;

      if Problems = 0 then
         Ada.Text_IO.Put_Line ("ok");
      else
         Command_Line.Set_Exit_Status (1);
      end if;
   end Check_Archive;

   ---------------------------
   -- Check_Index_Signature --
   ---------------------------

   procedure Check_Index_Signature is
      Index     : constant Indexes.Index :=
        Indexes.To_Index (Read_File (Argument (2)));
      Signature : constant String := Read_File (Argument (3));
      Bytes     : Storage_Array (1 .. Signature'Length);
      Keys      : Signatures.Trusted_Key_Array
        (1 .. Command_Line.Argument_Count - 3);
   begin
      for I in Bytes'Range loop
         Bytes (I) := Character'Pos
           (Signature (Signature'First + Natural (I - 1)));
      end loop;

      for I in Keys'Range loop
         Keys (I) := Read_Key (Argument (I + 3));
      end loop;

      declare
         use type Signatures.Check_Result;
         Result : constant Signatures.Check_Result :=
           Indexes.Check_Signature (Index, Bytes, Keys);
      begin
         if Result = Signatures.Verified then
            Ada.Text_IO.Put_Line ("ok");
         else
            Ada.Text_IO.Put_Line
              ("signature " & Signatures.Check_Result'Image (Result));
            Command_Line.Set_Exit_Status (1);
         end if;
      end;
   end Check_Index_Signature;

   -------------------
   -- Check_Indexes --
   -------------------

   procedure Check_Indexes is
      use Ada.Text_IO;
   begin
      for Argument_Index in 2 .. Command_Line.Argument_Count loop
         declare
            Path  : constant String := Argument (Argument_Index);
            Index : constant Indexes.Index :=
              Indexes.To_Index (Read_File (Path));
         begin
            if not Indexes.Is_Valid (Index) then
               Put_Line (Path & ": problem "
                         & Indexes.Problem_Kind'Image
                             (Indexes.Problem (Index))
                         & Natural'Image (Indexes.Problem_Line (Index)));
            else
               Put_Line (Path & ": ok");
               Put_Line ("header " & Indexes.Source (Index)
                         & " " & Indexes.Series (Index)
                         & " " & Indexes.Target (Index)
                         & " " & Indexes.Sequence (Index)
                         & " " & Indexes.Published (Index));
               for I in 1 .. Indexes.Version_Count (Index) loop
                  declare
                     Name    : constant String :=
                       Indexes.Package_Name (Index, I);
                     Version : constant String := Indexes.Version (Index, I);
                  begin
                     Put_Line ("version " & Name & " " & Version
                               & " " & Indexes.Archive (Index, I)
                               & " " & Hex (Indexes.Archive_Hash (Index, I)));
                     if Indexes.Is_Withdrawn (Index, I) then
                        declare
                           By : constant String :=
                             Indexes.Replacement (Index, I);
                        begin
                           Put_Line ("withdrawn "
                                     & (if By = "" then "-" else By)
                                     & " " & Indexes.Reason (Index, I));
                        end;
                     end if;
                     if Indexes.Find (Index, Name, Version) /= I then
                        Put_Line ("find-failed " & Name & " " & Version);
                     end if;
                  end;
               end loop;

               for I in 1 .. Indexes.Version_Count (Index) loop
                  declare
                     Name  : constant String :=
                       Indexes.Package_Name (Index, I);
                     Major : constant String :=
                       Versions.Major_Of (Indexes.Version (Index, I));
                     First : Boolean := True;
                  begin
                     for J in 1 .. I - 1 loop
                        if Indexes.Package_Name (Index, J) = Name
                          and then Versions.Major_Of
                            (Indexes.Version (Index, J)) = Major
                        then
                           First := False;
                        end if;
                     end loop;

                     if First then
                        declare
                           Newest : constant Natural :=
                             Indexes.Newest (Index, Name, Major);
                        begin
                           Put_Line
                             ("newest " & Name & " " & Major & " "
                              & (if Newest = 0 then "-"
                                 else Indexes.Version (Index, Newest)));
                        end;
                     end if;
                  end;
               end loop;

               for I in 1 .. Indexes.Version_Count (Index) loop
                  declare
                     Name : constant String :=
                       Indexes.Package_Name (Index, I);
                  begin
                     if (I = 1
                         or else Indexes.Package_Name (Index, I - 1) /= Name)
                       and then Indexes.Keyword_Count (Index, Name) > 0
                     then
                        Put_Line ("about " & Name & " "
                                  & Indexes.About (Index, Name));
                        Put ("keywords " & Name);
                        for K in 1 .. Indexes.Keyword_Count (Index, Name) loop
                           Put (" " & Indexes.Keyword (Index, Name, K));
                        end loop;
                        New_Line;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end loop;
   end Check_Indexes;

   ---------------------
   -- Check_Manifests --
   ---------------------

   procedure Check_Manifests is
      use Ada.Text_IO;
   begin
      for Argument_Index in 2 .. Command_Line.Argument_Count loop
         declare
            Path     : constant String := Argument (Argument_Index);
            Manifest : constant Manifests.Manifest :=
              Manifests.To_Manifest (Read_File (Path));
         begin
            if not Manifests.Is_Valid (Manifest) then
               Put_Line (Path & ": problem "
                         & Manifests.Problem_Kind'Image
                             (Manifests.Problem (Manifest))
                         & Natural'Image
                             (Manifests.Problem_Line (Manifest)));
            else
               Put_Line (Path & ": ok");
               Put_Line ("header " & Manifests.Package_Name (Manifest)
                         & " " & Manifests.Version (Manifest)
                         & " " & Manifests.State (Manifest)
                         & " " & Manifests.Series (Manifest)
                         & " " & Manifests.Level (Manifest)
                         & " " & Manifests.Target (Manifest));
               Put_Line ("summary " & Manifests.Summary (Manifest));
               for Index in 1 .. Manifests.Keyword_Count (Manifest) loop
                  Put_Line ("keyword "
                            & Manifests.Keyword (Manifest, Index));
               end loop;
               for Index in 1 .. Manifests.Entry_Count (Manifest) loop
                  declare
                     Entry_Path : constant String :=
                       Manifests.Entry_Path (Manifest, Index);
                  begin
                     Put_Line
                       ("entry " & Entry_Path & " "
                        & Hex (Manifests.Entry_Hash (Manifest, Index)));
                     if Manifests.Find_Entry (Manifest, Entry_Path)
                       /= Index
                     then
                        Put_Line ("find-entry-failed " & Entry_Path);
                     end if;
                  end;
               end loop;
               for Index in 1 .. Manifests.Command_Count (Manifest) loop
                  Put_Line ("command "
                            & Manifests.Command_Name (Manifest, Index));
               end loop;
               for Index in 1 .. Manifests.Needs_Count (Manifest) loop
                  Put_Line ("needs "
                            & Manifests.Needs_Package (Manifest, Index)
                            & " " & Manifests.Needs_Major (Manifest, Index)
                            & " "
                            & Manifests.Needs_Version (Manifest, Index));
               end loop;
            end if;
         end;
      end loop;
   end Check_Manifests;

   -----------------
   -- Check_Order --
   -----------------

   procedure Check_Order is
      use Ada.Text_IO;
      File : File_Type;
   begin
      Open (File, In_File, Argument (2));
      while not End_Of_File (File) loop
         declare
            Line  : constant String := Get_Line (File);
            Space : Natural := 0;
         begin
            for I in Line'Range loop
               if Line (I) = ' ' then
                  Space := I;
                  exit;
               end if;
            end loop;

            declare
               Left  : constant String := Line (Line'First .. Space - 1);
               Right : constant String := Line (Space + 1 .. Line'Last);
            begin
               if Space /= 0
                 and then Versions.Is_Version (Left)
                 and then Versions.Is_Version (Right)
               then
                  Put_Line (if Versions.Earlier (Left, Right)
                            then "earlier" else "not");
               elsif Space /= 0
                 and then Versions.Is_Major (Left)
                 and then Versions.Is_Major (Right)
               then
                  Put_Line (if Versions.Major_Less (Left, Right)
                            then "earlier" else "not");
               else
                  raise Usage_Error
                    with "not two versions or two majors: " & Line;
               end if;
            end;
         end;
      end loop;
      Close (File);
   end Check_Order;

   --------------------
   -- Check_Versions --
   --------------------

   procedure Check_Versions is
      use Ada.Text_IO;
      File : File_Type;
   begin
      Open (File, In_File, Argument (2));
      while not End_Of_File (File) loop
         declare
            Line : constant String := Get_Line (File);
         begin
            if Versions.Is_Version (Line) then
               Put_Line ("version " & Versions.Major_Of (Line)
                         & (if Versions.Is_Nightly (Line) then " nightly"
                           elsif Versions.Is_Development (Line) then " dev"
                           else ""));
            elsif Versions.Is_Major (Line) then
               Put_Line ("major");
            else
               Put_Line ("neither");
            end if;
         end;
      end loop;
      Close (File);
   end Check_Versions;

   -----------------
   -- Entry_Bytes --
   -----------------

   function Entry_Bytes
     (Tree : in out Zip_Trees.Zip_Tree;
      Node : Zip_Trees.Valid_Node_Id)
      return Storage_Array
   is
      Reader : Zip_Trees.File_Reader;
      Result : Storage_Array (1 .. Storage_Offset (Tree.Size (Node)));
      Buffer : Ada.Streams.Stream_Element_Array (1 .. 4096);
      Last   : Ada.Streams.Stream_Element_Offset;
      Next   : Storage_Offset := 1;
   begin
      Reader.Open (Tree, Node);
      loop
         Reader.Read (Buffer, Last);
         exit when Last < Buffer'First;
         for I in Buffer'First .. Last loop
            Result (Next) := Storage_Element (Buffer (I));
            Next := Next + 1;
         end loop;
      end loop;
      Reader.Close;
      return Result;
   end Entry_Bytes;

   ----------------
   -- Entry_Hash --
   ----------------

   procedure Entry_Hash
     (Tree   : in out Zip_Trees.Zip_Tree;
      Node   : Zip_Trees.Valid_Node_Id;
      Result : out Rose.Crypto.SHA_256.Digest)
   is
      Reader  : Zip_Trees.File_Reader;
      Context : Rose.Crypto.SHA_256.Context;
      Buffer  : Ada.Streams.Stream_Element_Array (1 .. 4096);
      Data    : Storage_Array (1 .. 4096);
      Last    : Ada.Streams.Stream_Element_Offset;
   begin
      Rose.Crypto.SHA_256.Initialize (Context);
      Reader.Open (Tree, Node);
      loop
         Reader.Read (Buffer, Last);
         exit when Last < Buffer'First;
         for I in Buffer'First .. Last loop
            Data (Storage_Offset (I)) := Storage_Element (Buffer (I));
         end loop;
         Rose.Crypto.SHA_256.Update
           (Context, Data (1 .. Storage_Offset (Last)));
      end loop;
      Reader.Close;
      Rose.Crypto.SHA_256.Finish (Context, Result);
   end Entry_Hash;

   ---------
   -- Hex --
   ---------

   function Hex (Data : Storage_Array) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. 2 * Data'Length);
      Next      : Positive := 1;
   begin
      for Byte of Data loop
         Result (Next) := Digits_Of (Natural (Byte / 16) + 1);
         Result (Next + 1) := Digits_Of (Natural (Byte mod 16) + 1);
         Next := Next + 2;
      end loop;
      return Result;
   end Hex;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Tree : Zip_Trees.Zip_Tree;
      Path : String)
      return Zip_Trees.Node_Id
   is
      Node  : Zip_Trees.Node_Id := Zip_Trees.Root;
      Start : Positive := Path'First;
   begin
      for I in Path'First .. Path'Last + 1 loop
         if I > Path'Last or else Path (I) = '/' then
            if not Tree.Is_Directory (Node) then
               return Zip_Trees.No_Node;
            end if;
            Node := Tree.Find (Node, Path (Start .. I - 1));
            if Node = Zip_Trees.No_Node then
               return Zip_Trees.No_Node;
            end if;
            Start := I + 1;
         end if;
      end loop;

      if Tree.Is_Directory (Node) then
         return Zip_Trees.No_Node;
      end if;
      return Node;
   end Lookup;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return String is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Open (File, In_File, Path);
      declare
         Result : String (1 .. Natural (Size (File)));
      begin
         String'Read (Stream (File), Result);
         Close (File);
         return Result;
      end;
   end Read_File;

   --------------
   -- Read_Key --
   --------------

   function Read_Key (Path : String) return Signatures.Trusted_Key is
      Text   : constant String := Read_File (Path);
      Result : Signatures.Trusted_Key;
      Found  : Natural := 0;
      Start  : Positive := Text'First;
   begin
      for I in Text'Range loop
         if Text (I) = Character'Val (10) then
            declare
               Line : constant String := Text (Start .. I - 1);
            begin
               if Line = "use test" then
                  Result.Use_As := Signatures.Test_Key;
                  Found := Found + 1;
               elsif Line = "use release" then
                  Result.Use_As := Signatures.Release_Key;
                  Found := Found + 1;
               elsif Line = "use nightly" then
                  Result.Use_As := Signatures.Nightly_Key;
                  Found := Found + 1;
               elsif Line'Length = 7 + 2 * Signatures.Point_Length
                 and then Line (Line'First .. Line'First + 6) = "public "
               then
                  for Byte in Result.Point'Range loop
                     declare
                        At_Hex : constant Positive :=
                          Line'First + 7 + 2 * Natural (Byte - 1);
                     begin
                        Result.Point (Byte) := Storage_Element'Value
                          ("16#" & Line (At_Hex .. At_Hex + 1) & "#");
                     end;
                  end loop;
                  Found := Found + 1;
               end if;
            end;
            Start := I + 1;
         end if;
      end loop;

      if Found /= 2 then
         raise Usage_Error with Path & ": not a package key file";
      end if;
      return Result;
   end Read_Key;

   ---------------
   -- To_String --
   ---------------

   function To_String (Data : Storage_Array) return String is
      Result : Unbounded_String;
   begin
      for Byte of Data loop
         Append (Result, Character'Val (Byte));
      end loop;
      return To_String (Result);
   end To_String;

begin
   if Command_Line.Argument_Count >= 2
     and then Argument (1) = "manifest"
   then
      Check_Manifests;
   elsif Command_Line.Argument_Count = 2
     and then Argument (1) = "versions"
   then
      Check_Versions;
   elsif Command_Line.Argument_Count = 2
     and then Argument (1) = "order"
   then
      Check_Order;
   elsif Command_Line.Argument_Count >= 2
     and then Argument (1) = "check"
   then
      Check_Archive;
   elsif Command_Line.Argument_Count >= 2
     and then Argument (1) = "index"
   then
      Check_Indexes;
   elsif Command_Line.Argument_Count >= 3
     and then Argument (1) = "index-signature"
   then
      Check_Index_Signature;
   else
      raise Usage_Error with "usage: package_check manifest|versions|order"
        & "|check|index|index-signature ...";
   end if;
exception
   when E : Usage_Error =>
      Ada.Text_IO.Put_Line
        (Ada.Text_IO.Standard_Error,
         "package_check: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
end Package_Check;
