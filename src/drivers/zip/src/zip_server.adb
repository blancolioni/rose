with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Archives.Writable_Zip_Archive.Server;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Transactional_Writable_File.Server;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Seekable_Reader;

with File_Store;
with Zip_Tree_Sources;

package body Zip_Server is

   --  The file's bytes, its version's, and their readers and writers are
   --  File_Store's, as the file command's are. The tree that the bytes
   --  hold (ADR 0074) is Zip_Tree_Sources's, and the file is its root.

   use Ada.Streams;
   use System.Storage_Elements;
   use File_Store;

   use type Rose.Words.Word_32;

   procedure Read_Bytes
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  The file's bytes, for the tree.

   function Bytes_Generation return Generation_Number
   is (Generation (File_Buffer));

   function Bytes_Length return Storage_Count
   is (Length_Of (File_Buffer));

   package Tree_Source is
     new Zip_Tree_Sources
       (Context           => Context'Access,
        Generation_Number => Generation_Number,
        Generation        => Bytes_Generation,
        Length            => Bytes_Length,
        Read_Bytes        => Read_Bytes);

   use Tree_Source;

   package Archive_Server renames
     Rose.Interfaces.Archives.Writable_Zip_Archive.Server;
   package Archives renames Rose.Interfaces.Archives.Writable_Zip_Archive;
   package Version_Server renames
     Rose.Interfaces.Files.Transactional_Writable_File.Server;
   package Versions renames
     Rose.Interfaces.Files.Transactional_Writable_File;

   subtype Version_Class is Versions.Transactional_Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;
   subtype Releasable_Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;
   subtype Seekable_Reader_Class is
     Rose.Interfaces.Streams.Seekable_Reader.Seekable_Reader_Object'Class;
   subtype Tree_Entry_Kind is Rose.Interfaces.Common.Tree.Entry_Kind;
   subtype File_Kind is Rose.Interfaces.Files.Directory.File_Kind;

   Zip_Format : constant Rose.Words.Word_32 := 1;
   --  The format of what Write_State writes after File_Store's state.

   --  The file is an object served through Archives.Writable_Zip_Archive.
   --  Its bytes are File_Store's, and its directory operations are those
   --  of the tree's root. Its File_Cap is that of its Archives.Zip_Archive
   --  interface, which the directory gives readers (ADR 0047, section 1).

   type File_Object is
     limited new Archive_Server.Writable_Zip_Archive_Interface
   with null record;

   overriding function Readable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Readable_Interface));

   overriding function Timestamped_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Timestamped_Interface));

   overriding function File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Zip_Archive_Interface));

   overriding function Writable_File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item));

   overriding function Rewritable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Rewritable_Interface));

   overriding function Tree_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Tree_Interface));

   overriding function Directory_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Directory_Interface));

   overriding function Kinded_Directory_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Kinded_Directory_Interface));

   overriding function Archive_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Archive_Interface));

   overriding function Zip_Archive_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Zip_Archive_Interface));

   overriding function Writable_Zip_Archive_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item));

   overriding function Size
     (Item : in out File_Object)
      return Storage_Count
   is (Length_Of (File_Buffer));

   overriding function Open_Reader
     (Item : in out File_Object)
      return Releasable_Reader_Class
   is (Open_Reader (File_Buffer));

   overriding function Open_Seekable_Reader
     (Item : in out File_Object)
      return Seekable_Reader_Class
   is (Open_Seekable_Reader (File_Buffer));

   overriding function Append
     (Item : in out File_Object)
      return Writer_Class
   is (Open_Writer (File_Buffer, Empty => False));

   overriding function Rewrite
     (Item : in out File_Object)
      return Writer_Class
   is (Open_Writer (File_Buffer, Empty => True));

   overriding function New_Version
     (Item : in out File_Object)
      return Version_Class;

   overriding function Created
     (Item : in out File_Object)
      return Time
   is (File_Store.Created);

   overriding function Modified
     (Item : in out File_Object)
      return Time
   is (File_Store.Modified (File_Buffer));

   overriding function Entry_Count
     (Item : in out File_Object)
      return Natural
   is (Tree.Entry_Count);

   overriding function Entry_Name
     (Item  : in out File_Object;
      Index : Positive)
      return String
   is (Tree.Entry_Name (Index));

   overriding function Entry_Kind_Of
     (Item  : in out File_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Tree.Entry_Kind_Of (Index));

   overriding function Find_Entry
     (Item : in out File_Object;
      Name : String)
      return Natural
   is (Tree.Find_Entry (Name));

   overriding function Get_Branch
     (Item  : in out File_Object;
      Index : Positive)
      return Tree_Class
   is (Tree.Get_Branch (Index));

   overriding function Get_Leaf
     (Item  : in out File_Object;
      Index : Positive)
      return Readable_Class
   is (Tree.Get_Leaf (Index));

   overriding function Entry_File_Kind
     (Item  : in out File_Object;
      Index : Positive)
      return File_Kind
   is (Tree.Entry_File_Kind (Index));

   overriding function Entry_Size
     (Item  : in out File_Object;
      Index : Positive)
      return Storage_Count
   is (Tree.Entry_Size (Index));

   overriding function Entry_Created
     (Item  : in out File_Object;
      Index : Positive)
      return Time
   is (Tree.Entry_Created (Index));

   overriding function Entry_Modified
     (Item  : in out File_Object;
      Index : Positive)
      return Time
   is (Tree.Entry_Modified (Index));

   overriding function Get_Ordinary_File
     (Item  : in out File_Object;
      Index : Positive)
      return File_Class
   is (Tree.Get_Ordinary_File (Index));

   overriding function Get_Directory
     (Item  : in out File_Object;
      Index : Positive)
      return Directory_Class
   is (Tree.Get_Directory (Index));

   overriding function Get_Special_Reader
     (Item  : in out File_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Tree.Get_Special_Reader (Index));

   overriding function Entry_Kind
     (Item  : in out File_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Tree.Entry_Kind (Index));

   --  The version is an object served through
   --  Files.Transactional_Writable_File (ADR 0026): bytes only, since an
   --  archive's tree is read from what was committed. The file has at most
   --  one at a time. Releasing it detaches it, and New_Version attaches
   --  the same object again, with a new identifier, so that the caps of a
   --  released version fail.

   type Version_Object is
     limited new Version_Server.Transactional_Writable_File_Interface with
      record
         Open : Boolean := False;
      end record;

   overriding function Readable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Readable_Interface));

   overriding function File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.File_Interface));

   overriding function Writable_File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Writable_File_Interface));

   overriding function Rewritable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Rewritable_Interface));

   overriding function Transactional_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Transactional_Interface));

   overriding function Resource_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Resource_Interface));

   overriding function Transactional_Writable_File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item));

   overriding function Transactional_Rewritable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Transactional_Rewritable_Interface));

   overriding function Timestamped_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Timestamped_Interface));

   overriding function Size
     (Item : in out Version_Object)
      return Storage_Count
   is (Length_Of (Version_Buffer));

   overriding function Open_Reader
     (Item : in out Version_Object)
      return Releasable_Reader_Class
   is (Open_Reader (Version_Buffer));

   overriding function Open_Seekable_Reader
     (Item : in out Version_Object)
      return Seekable_Reader_Class
   is (Open_Seekable_Reader (Version_Buffer));

   overriding function Append
     (Item : in out Version_Object)
      return Writer_Class
   is (Open_Writer (Version_Buffer, Empty => False));

   overriding function Rewrite
     (Item : in out Version_Object)
      return Writer_Class
   is (Open_Writer (Version_Buffer, Empty => True));

   overriding function New_Version
     (Item : in out Version_Object)
      return Version_Class;

   overriding function Created
     (Item : in out Version_Object)
      return Time
   is (File_Store.Created);

   overriding function Modified
     (Item : in out Version_Object)
      return Time
   is (File_Store.Modified (Version_Buffer));

   overriding procedure Commit (Item : in out Version_Object);

   overriding procedure Rollback (Item : in out Version_Object);

   overriding procedure Release (Item : in out Version_Object);

   The_File    : aliased File_Object;
   The_Version : aliased Version_Object;

   Endpoint_Version : aliased Version_Object;
   --  An object attached when the server starts, and never given out, as
   --  File_Store.Attach_Stream_Endpoints' are, for its package's
   --  endpoints (#866).

   File_Id     : Rose.Objects.Capability_Identifier := 0;
   Version_Id  : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the file and its version had in the version
   --  of the program that this one took over from, or 0.

   ------------
   -- Commit --
   ------------

   --  The version stays open, as a copy of what was committed.

   overriding procedure Commit (Item : in out Version_Object) is
      pragma Unreferenced (Item);
   begin
      Copy (From => Version_Buffer, To => File_Buffer);
   end Commit;

   -------------------
   -- Create_Server --
   -------------------

   --  As the file command's: the file is attached first, so that a fresh
   --  one gets the first identifier, and a server that took over attaches
   --  each object with the identifier it had.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Set_Service (Cap_Set_Service);
      Start_Times (Clock);

      Archive_Server.Attach (Context, The_File'Access, File_Id);
      if The_Version.Open then
         Version_Server.Attach (Context, The_Version'Access, Version_Id);
      end if;

      Attach_Streams;

      Tree.Attach_Restored;

      Version_Server.Attach (Context, Endpoint_Version'Access);
      Tree.Attach_Endpoints (With_Reader => False);
      Attach_Stream_Endpoints;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Service_Cap);

      Served := The_File.Writable_File_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -----------------
   -- New_Version --
   -----------------

   --  A version starts as a copy of the file. The result is a
   --  Transactional_Writable_File client of the version's own cap, as the
   --  file command's is, so that the generated handler doesn't call this
   --  server back for an ancestor's cap while it is handling this call.

   overriding function New_Version
     (Item : in out File_Object)
      return Version_Class
   is
      pragma Unreferenced (Item);
   begin
      if The_Version.Open then
         raise Constraint_Error with "the file already has a version";
      end if;

      Copy (From => File_Buffer, To => Version_Buffer);
      The_Version.Open := True;
      Version_Server.Attach (Context, The_Version'Access);

      return Versions.Client.From_Cap
        (The_Version.Transactional_Writable_File_Cap);
   end New_Version;

   -----------------
   -- New_Version --
   -----------------

   overriding function New_Version
     (Item : in out Version_Object)
      return Version_Class
   is (raise Constraint_Error with "a version has no versions");

   ----------------
   -- Read_Bytes --
   ----------------

   procedure Read_Bytes
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Length : constant Storage_Count := Length_Of (File_Buffer);
      Count  : constant Storage_Count :=
        (if Offset >= Length then 0
         else Storage_Count'Min (Item'Length, Length - Offset));
   begin
      if Count = 0 then
         Last := Item'First - 1;
         return;
      end if;

      declare
         Bytes : constant Storage_Array :=
           Slice (File_Buffer, Positive (Offset + 1), Count);
      begin
         for I in 0 .. Stream_Element_Offset (Count) - 1 loop
            Item (Item'First + I) :=
              Stream_Element (Bytes (Bytes'First + Storage_Offset (I)));
         end loop;
         Last := Item'First + Stream_Element_Offset (Count) - 1;
      end;
   end Read_Bytes;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Format : Rose.Words.Word_32;
   begin
      File_Store.Read_State
        (Stream, Named, File_Id, The_Version.Open, Version_Id);

      --  A saved state may be another kind's, such as the file command's,
      --  when the file's kind is changed (ADR 0074, section 8), and no
      --  cap reaches the tree's objects that a zip command's state lists.
      --  Only the bytes and times come across.

      if Rose.Replacement.Started_From_Saved then
         return;
      end if;

      Rose.Words.Word_32'Read (Stream, Format);
      if Format /= Zip_Format then
         raise Rose.Replacement.Bad_State with "zip: unknown format";
      end if;

      Tree.Read_Tree_State (Stream);
   end Read_State;

   -------------
   -- Release --
   -------------

   --  What wasn't committed is dropped, and the version's readers and
   --  writers end with it. The generated handler then detaches the
   --  version.

   overriding procedure Release (Item : in out Version_Object) is
   begin
      End_Version;
      Item.Open := False;
   end Release;

   --------------
   -- Rollback --
   --------------

   overriding procedure Rollback (Item : in out Version_Object) is
      pragma Unreferenced (Item);
   begin
      Copy (From => File_Buffer, To => Version_Buffer);
   end Rollback;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Write_State --
   -----------------

   --  File_Store's state, then the tree's objects, by path.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      --  Its one cap, Cap_Set_Service, is its command's argument, which
      --  Rose.Replacement hands over (#901).

   begin
      File_Store.Write_State
        (Stream,
         File_Id      =>
           Archive_Server.Identifier_Of (Context, The_File'Access),
         Version_Open => The_Version.Open,
         Version_Id   =>
           (if The_Version.Open
            then Version_Server.Identifier_Of (Context, The_Version'Access)
            else 0));

      Rose.Words.Word_32'Write (Stream, Zip_Format);

      Tree.Write_Tree_State (Stream);
   end Write_State;

end Zip_Server;
