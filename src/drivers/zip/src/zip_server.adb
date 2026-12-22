with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Exceptions;
with System.Storage_Elements;

with DCF.Streams;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Archives.Writable_Zip_Archive.Server;
with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Directory.Server;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Transactional_Writable_File.Server;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;
with Rose.Interfaces.Text.Lines.Server;

with File_Store;
with Zip_Trees;

package body Zip_Server is

   --  The file's bytes, its version's, and their readers and writers are
   --  File_Store's, as the file command's are. What is here is the tree
   --  that the file's bytes hold (ADR 0074): read with Zip_Trees the first
   --  time a tree operation is asked for after the bytes change, its
   --  directories and files served as objects made the first time a
   --  client asks for each, and readers of its files.
   --
   --  Each load of the tree starts an epoch. An object given out in one
   --  epoch fails in every later one, so a client that holds a directory,
   --  file or reader of an archive that has since been rewritten is told
   --  so, and never sees a different entry through it. Such an object
   --  stays attached, since only a resource can be detached, but it is
   --  never given out again. The file itself is the tree's root, and
   --  follows its bytes.

   use Ada.Streams;
   use System.Storage_Elements;
   use File_Store;

   use type Rose.Words.Word_32;
   use type Rose.Words.Word_64;
   use type Zip_Trees.Node_Id;
   use type Zip_Trees.Size_Type;
   use type Zip_Trees.Time;

   package Archive_Server renames
     Rose.Interfaces.Archives.Writable_Zip_Archive.Server;
   package Archives renames Rose.Interfaces.Archives.Writable_Zip_Archive;
   package Version_Server renames
     Rose.Interfaces.Files.Transactional_Writable_File.Server;
   package Versions renames
     Rose.Interfaces.Files.Transactional_Writable_File;
   package Directory_Server renames
     Rose.Interfaces.Files.Kinded_Directory.Server;
   package Directories renames Rose.Interfaces.Files.Kinded_Directory;
   package Lines_Server renames Rose.Interfaces.Text.Lines.Server;
   package Lines renames Rose.Interfaces.Text.Lines;
   package Reader_Server renames
     Rose.Interfaces.Streams.Seekable_Reader.Server;
   package Readers renames Rose.Interfaces.Streams.Seekable_Reader;

   subtype Version_Class is Versions.Transactional_Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;
   subtype Releasable_Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;
   subtype Seekable_Reader_Class is Readers.Seekable_Reader_Object'Class;
   subtype Tree_Class is Rose.Interfaces.Common.Tree.Tree_Object'Class;
   subtype Readable_Class is
     Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;
   subtype Directory_Class is
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   subtype Special_Reader_Class is
     Rose.Interfaces.Streams.Reader.Reader_Object'Class;
   subtype Tree_Entry_Kind is Rose.Interfaces.Common.Tree.Entry_Kind;
   subtype File_Kind is Rose.Interfaces.Files.Directory.File_Kind;
   subtype Time is Rose.Interfaces.Core.Units.Time;
   subtype Node_Id is Zip_Trees.Node_Id;
   subtype Valid_Node_Id is Zip_Trees.Valid_Node_Id;
   subtype Size_Type is Zip_Trees.Size_Type;

   Text_Kind : constant Rose.Objects.Endpoint_Id := Lines.Lines_Interface;
   --  The kind of every file in the tree, which is served as text, as an
   --  ordinary file is (ADR 0047, section 6).

   Zip_Format : constant Rose.Words.Word_32 := 1;
   --  The format of what Write_State writes after File_Store's state.

   Line_Feed       : constant Stream_Element := 10;
   Carriage_Return : constant Stream_Element := 13;

   --  The bytes, as Zip_Trees reads them: the file's buffer, from 1.

   type Byte_Source is new DCF.Streams.Root_Zipstream_Type with
      record
         Next : DCF.Streams.Zs_Index_Type := 1;
      end record;

   overriding procedure Read
     (Stream : in out Byte_Source;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Byte_Source;
      Item   : Stream_Element_Array);
   --  Raises: the archive is read through its bytes.

   overriding procedure Set_Index
     (S  : in out Byte_Source;
      To : DCF.Streams.Zs_Index_Type);

   overriding function Index
     (S : Byte_Source)
      return DCF.Streams.Zs_Index_Type;

   overriding function Size
     (S : Byte_Source)
      return DCF.Streams.Zs_Size_Type;

   overriding function End_Of_Stream (S : Byte_Source) return Boolean;

   Source : aliased Byte_Source;
   Tree   : aliased Zip_Trees.Zip_Tree;

   type Epoch_Number is mod 2 ** 32;

   Epoch : Epoch_Number := 1;
   --  The current epoch. No object is ever of epoch 0, the endpoint
   --  objects' (#866), so a call to one of them fails.

   Tried            : Boolean := False;
   Tried_Generation : Generation_Number := 0;
   --  Whether the tree has been loaded, or refused, since the server
   --  started, and the generation of the bytes when it was.

   Refusal      : String (1 .. 200);
   Refusal_Last : Natural := 0;
   --  Why the bytes aren't a tree, if they aren't.

   procedure Set_Refusal (Message : String);

   procedure Load_Tree;
   --  Read the tree from the file's bytes, and start a new epoch.

   procedure Ensure_Tree;
   --  Load the tree if the bytes have changed since it was loaded. Raise
   --  Constraint_Error if they aren't a zip archive.

   function Root_Node return Valid_Node_Id;
   --  The root, once the tree is loaded.

   function Valid
     (Node     : Node_Id;
      Of_Epoch : Epoch_Number)
      return Valid_Node_Id;
   --  Node, once the tree is loaded, if it is of the current epoch. Raise
   --  Constraint_Error if it isn't.

   function Lookup (Path : String) return Node_Id;
   --  The node at Path from the root, or No_Node.

   procedure Check_Readable (File : Valid_Node_Id);
   --  Raise Constraint_Error, with the reason, if File can't be read.

   --  The entries of a directory of the tree, by index, as the directory
   --  command gives them, for the file, which is the root, and for each
   --  directory object.

   function Child_Of
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id;
   --  Raises Constraint_Error if Directory has no entry Index.

   function Is_File
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Boolean
   is (Index <= Tree.Child_Count (Directory)
       and then not Tree.Is_Directory (Tree.Child (Directory, Index)));

   function Is_Directory
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Boolean
   is (Index <= Tree.Child_Count (Directory)
       and then Tree.Is_Directory (Tree.Child (Directory, Index)));

   function To_Time (T : Zip_Trees.Time) return Time
   is (if T <= 0 then 0 else Time (T));

   function Node_Count (Directory : Valid_Node_Id) return Natural
   is (Tree.Child_Count (Directory));

   function Node_Name
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return String;

   function Node_Kind
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Entry_Kind;

   function Node_Find
     (Directory : Valid_Node_Id;
      Name      : String)
      return Natural
   is (Tree.Child_Index (Directory, Name));

   function Node_Branch
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Class;

   function Node_Leaf
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Readable_Class;

   function Node_File_Kind
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Kind;

   function Node_Size
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Storage_Count;

   function Node_Created
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Time
   is (To_Time (Tree.Created (Child_Of (Directory, Index))));

   function Node_Modified
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Time
   is (To_Time (Tree.Modified (Child_Of (Directory, Index))));

   function Node_Ordinary_File
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Class;

   function Node_Directory
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Directory_Class;

   function Node_Special_Reader
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Special_Reader_Class;
   --  Raises: there are no special files in an archive.

   function Node_Kind_Id
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id;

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
   is (Node_Count (Root_Node));

   overriding function Entry_Name
     (Item  : in out File_Object;
      Index : Positive)
      return String
   is (Node_Name (Root_Node, Index));

   overriding function Entry_Kind_Of
     (Item  : in out File_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Node_Kind (Root_Node, Index));

   overriding function Find_Entry
     (Item : in out File_Object;
      Name : String)
      return Natural
   is (Node_Find (Root_Node, Name));

   overriding function Get_Branch
     (Item  : in out File_Object;
      Index : Positive)
      return Tree_Class
   is (Node_Branch (Root_Node, Index));

   overriding function Get_Leaf
     (Item  : in out File_Object;
      Index : Positive)
      return Readable_Class
   is (Node_Leaf (Root_Node, Index));

   overriding function Entry_File_Kind
     (Item  : in out File_Object;
      Index : Positive)
      return File_Kind
   is (Node_File_Kind (Root_Node, Index));

   overriding function Entry_Size
     (Item  : in out File_Object;
      Index : Positive)
      return Storage_Count
   is (Node_Size (Root_Node, Index));

   overriding function Entry_Created
     (Item  : in out File_Object;
      Index : Positive)
      return Time
   is (Node_Created (Root_Node, Index));

   overriding function Entry_Modified
     (Item  : in out File_Object;
      Index : Positive)
      return Time
   is (Node_Modified (Root_Node, Index));

   overriding function Get_Ordinary_File
     (Item  : in out File_Object;
      Index : Positive)
      return File_Class
   is (Node_Ordinary_File (Root_Node, Index));

   overriding function Get_Directory
     (Item  : in out File_Object;
      Index : Positive)
      return Directory_Class
   is (Node_Directory (Root_Node, Index));

   overriding function Get_Special_Reader
     (Item  : in out File_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Node_Special_Reader (Root_Node, Index));

   overriding function Entry_Kind
     (Item  : in out File_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Node_Kind_Id (Root_Node, Index));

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

   --  A directory of the tree below the root is an object served through
   --  Files.Kinded_Directory, as the directory command's directories are,
   --  read-only.

   type Directory_Object is
     limited new Directory_Server.Kinded_Directory_Interface with
      record
         Node  : Node_Id := Zip_Trees.No_Node;
         Epoch : Epoch_Number := 0;
      end record;

   type Directory_Access is access Directory_Object;

   overriding function Tree_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Context, Item, Directories.Tree_Interface));

   overriding function Timestamped_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Context, Item, Directories.Timestamped_Interface));

   overriding function Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Context, Item, Directories.Directory_Interface));

   overriding function Kinded_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Context, Item));

   overriding function Created
     (Item : in out Directory_Object)
      return Time
   is (To_Time (Tree.Created (Valid (Item.Node, Item.Epoch))));

   overriding function Modified
     (Item : in out Directory_Object)
      return Time
   is (To_Time (Tree.Modified (Valid (Item.Node, Item.Epoch))));

   overriding function Entry_Count
     (Item : in out Directory_Object)
      return Natural
   is (Node_Count (Valid (Item.Node, Item.Epoch)));

   overriding function Entry_Name
     (Item  : in out Directory_Object;
      Index : Positive)
      return String
   is (Node_Name (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_Kind_Of
     (Item  : in out Directory_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Node_Kind (Valid (Item.Node, Item.Epoch), Index));

   overriding function Find_Entry
     (Item : in out Directory_Object;
      Name : String)
      return Natural
   is (Node_Find (Valid (Item.Node, Item.Epoch), Name));

   overriding function Get_Branch
     (Item  : in out Directory_Object;
      Index : Positive)
      return Tree_Class
   is (Node_Branch (Valid (Item.Node, Item.Epoch), Index));

   overriding function Get_Leaf
     (Item  : in out Directory_Object;
      Index : Positive)
      return Readable_Class
   is (Node_Leaf (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_File_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return File_Kind
   is (Node_File_Kind (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_Size
     (Item  : in out Directory_Object;
      Index : Positive)
      return Storage_Count
   is (Node_Size (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_Created
     (Item  : in out Directory_Object;
      Index : Positive)
      return Time
   is (Node_Created (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_Modified
     (Item  : in out Directory_Object;
      Index : Positive)
      return Time
   is (Node_Modified (Valid (Item.Node, Item.Epoch), Index));

   overriding function Get_Ordinary_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return File_Class
   is (Node_Ordinary_File (Valid (Item.Node, Item.Epoch), Index));

   overriding function Get_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Directory_Class
   is (Node_Directory (Valid (Item.Node, Item.Epoch), Index));

   overriding function Get_Special_Reader
     (Item  : in out Directory_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Node_Special_Reader (Valid (Item.Node, Item.Epoch), Index));

   overriding function Entry_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Node_Kind_Id (Valid (Item.Node, Item.Epoch), Index));

   --  A file of the tree is an object served through Text.Lines, as an
   --  ordinary file is (ADR 0047, section 6). Its lines are found as the
   --  file command finds them: a line ends after a line feed, which isn't
   --  part of it, nor is a carriage return before it, and a last line
   --  needs no line feed. Its index keeps where every Line_Step'th line
   --  starts, made the first time a line is asked for, by reading the
   --  whole file once.

   Line_Step : constant := 64;

   package Offset_Vectors is
     new Ada.Containers.Vectors (Positive, Size_Type);

   type Entry_Object is
     limited new Lines_Server.Lines_Interface with
      record
         Node    : Node_Id := Zip_Trees.No_Node;
         Epoch   : Epoch_Number := 0;
         Indexed : Boolean := False;
         Count   : Natural := 0;
         Starts  : Offset_Vectors.Vector;
         --  Element N is where line (N - 1) * Line_Step + 1 starts.
      end record;

   type Entry_Access is access Entry_Object;

   overriding function Readable_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of (Context, Item, Lines.Readable_Interface));

   overriding function Timestamped_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of (Context, Item, Lines.Timestamped_Interface));

   overriding function File_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of (Context, Item, Lines.Lines_Interface));

   overriding function Lines_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of (Context, Item));

   overriding function Size
     (Item : in out Entry_Object)
      return Storage_Count
   is (Storage_Count (Tree.Size (Valid (Item.Node, Item.Epoch))));

   overriding function Created
     (Item : in out Entry_Object)
      return Time
   is (To_Time (Tree.Created (Valid (Item.Node, Item.Epoch))));

   overriding function Modified
     (Item : in out Entry_Object)
      return Time
   is (To_Time (Tree.Modified (Valid (Item.Node, Item.Epoch))));

   overriding function Open_Reader
     (Item : in out Entry_Object)
      return Releasable_Reader_Class;

   overriding function Open_Seekable_Reader
     (Item : in out Entry_Object)
      return Seekable_Reader_Class;

   overriding function Line_Count
     (Item : in out Entry_Object)
      return Natural;

   overriding function Get_Line
     (Item  : in out Entry_Object;
      Index : Positive)
      return String;

   procedure Index_Lines (Item : in out Entry_Object'Class);
   --  Make Item's index of lines if it hasn't one.

   --  The reader of lines, shared by every file: it is at the start of
   --  line Line_Next of the file Line_Node, with what it has read beyond
   --  that in Pending, so that reading a file's lines one after another
   --  reads it once.

   Line_Reader   : Zip_Trees.File_Reader;
   Line_Node     : Node_Id := Zip_Trees.No_Node;
   Line_Next     : Positive := 1;
   Pending       : Stream_Element_Array (1 .. 4096);
   Pending_First : Stream_Element_Offset := 1;
   Pending_Last  : Stream_Element_Offset := 0;

   procedure Open_Line_Reader
     (File  : Valid_Node_Id;
      Start : Size_Type);
   --  Start the reader of lines at Start of File, with nothing pending.

   procedure Next_Byte
     (Element : out Stream_Element;
      Found   : out Boolean);
   --  The next byte of the reader of lines, if there is one.

   --  A reader of a file of the tree is a resource, as File_Store's
   --  readers are, from a pool, and served through the same package, so
   --  File_Store.Attach_Stream_Endpoints' reader registers its endpoints.
   --  Its position is its own, and its Zip_Trees reader is opened, and
   --  moved there, when it is read.

   type Entry_Reader_Object;

   type Entry_Reader_Access is access Entry_Reader_Object;

   type Entry_Reader_Object is
     limited new Reader_Server.Seekable_Reader_Interface with
      record
         Open       : Boolean := False;
         Node       : Node_Id := Zip_Trees.No_Node;
         Epoch      : Epoch_Number := 0;
         Position   : Size_Type := 0;
         Reader     : Zip_Trees.File_Reader;
         Identifier : Rose.Objects.Capability_Identifier := 0;
         --  The identifier it had in the version that this one took over
         --  from, which Create_Server attaches it with, or 0.
         Next       : Entry_Reader_Access;
      end record;

   overriding function Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item, Readers.Releasable_Reader_Interface));

   overriding function Seekable_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Seekable_Interface));

   overriding function Seekable_Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Entry_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Release (Item : in out Entry_Reader_Object);

   overriding procedure Seek
     (Item              : in out Entry_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64);
   --  A reader's position is capped at the end of its file (#215).

   Entry_Readers : Entry_Reader_Access;

   function Open_Entry_Reader
     (File : Valid_Node_Id)
      return Entry_Reader_Access;
   --  A reader at the start of File, attached. Raises if File can't be
   --  read.

   --  The objects of the current epoch, by node.

   package Directory_Maps is
     new Ada.Containers.Ordered_Maps (Valid_Node_Id, Directory_Access);

   package Entry_Maps is
     new Ada.Containers.Ordered_Maps (Valid_Node_Id, Entry_Access);

   Directory_Map : Directory_Maps.Map;
   Entry_Map     : Entry_Maps.Map;

   function Directory_For (Node : Valid_Node_Id) return Directory_Access;
   function Entry_For (Node : Valid_Node_Id) return Entry_Access;
   --  The object of Node, made and attached if it hasn't one.

   The_File    : aliased File_Object;
   The_Version : aliased Version_Object;

   Endpoint_Version   : aliased Version_Object;
   Endpoint_Directory : aliased Directory_Object;
   Endpoint_Entry     : aliased Entry_Object;
   --  Objects attached when the server starts, and never given out, as
   --  File_Store.Attach_Stream_Endpoints' are, for their packages'
   --  endpoints (#866). The directory and the file are of no epoch, so a
   --  call to them fails.

   File_Id     : Rose.Objects.Capability_Identifier := 0;
   Version_Id  : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the file and its version had in the version
   --  of the program that this one took over from, or 0.

   --  The tree's objects that the state had, which Create_Server attaches
   --  again if the bytes still have them.

   type Restored_Kind is (Restored_Directory, Restored_Entry,
                          Restored_Reader);

   type String_Access is access String;

   type Restored_Object is
      record
         Kind       : Restored_Kind;
         Identifier : Rose.Objects.Capability_Identifier;
         Path       : String_Access;
         Position   : Rose.Words.Word_64;
      end record;

   package Restored_Vectors is
     new Ada.Containers.Vectors (Positive, Restored_Object);

   Restored : Restored_Vectors.Vector;

   procedure Write_Path
     (Stream : not null access Root_Stream_Type'Class;
      Path   : String);

   function Read_Path
     (Stream : not null access Root_Stream_Type'Class)
      return String_Access;

   --------------------
   -- Check_Readable --
   --------------------

   procedure Check_Readable (File : Valid_Node_Id) is
   begin
      if not Tree.Readable (File) then
         raise Constraint_Error with Tree.Unreadable_Reason (File);
      end if;
   end Check_Readable;

   --------------
   -- Child_Of --
   --------------

   function Child_Of
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
   is
   begin
      if Index > Tree.Child_Count (Directory) then
         raise Constraint_Error with "no such entry";
      end if;
      return Tree.Child (Directory, Index);
   end Child_Of;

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
   --  each object with the identifier it had. The tree's objects are
   --  attached again only if the bytes are still an archive that has
   --  them; the caps of the others fail.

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

      if not Restored.Is_Empty then
         begin
            Ensure_Tree;
            for Object of Restored loop
               declare
                  Node : constant Node_Id := Lookup (Object.Path.all);
               begin
                  if Node = Zip_Trees.No_Node then
                     null;
                  elsif Tree.Is_Directory (Node) then
                     if Object.Kind = Restored_Directory then
                        declare
                           Directory : constant Directory_Access :=
                             new Directory_Object'
                               (Node => Node, Epoch => Epoch);
                        begin
                           Directory_Server.Attach
                             (Context, Directory, Object.Identifier);
                           Directory_Map.Insert (Node, Directory);
                        end;
                     end if;
                  elsif Object.Kind = Restored_Entry then
                     declare
                        File : constant Entry_Access := new Entry_Object;
                     begin
                        File.Node := Node;
                        File.Epoch := Epoch;
                        Lines_Server.Attach
                          (Context, File, Object.Identifier);
                        Entry_Map.Insert (Node, File);
                     end;
                  elsif Object.Kind = Restored_Reader then
                     declare
                        Reader : constant Entry_Reader_Access :=
                          new Entry_Reader_Object;
                     begin
                        Reader.Open := True;
                        Reader.Node := Node;
                        Reader.Epoch := Epoch;
                        Reader.Position :=
                          (if Object.Position > Rose.Words.Word_64
                             (Tree.Size (Node))
                           then Tree.Size (Node)
                           else Size_Type (Object.Position));
                        Reader.Identifier := Object.Identifier;
                        Reader.Next := Entry_Readers;
                        Entry_Readers := Reader;
                        Reader_Server.Attach
                          (Context, Reader, Object.Identifier);
                     end;
                  end if;
               end;
            end loop;
         exception
            when Constraint_Error =>
               null;
         end;
         Restored.Clear;
      end if;

      Version_Server.Attach (Context, Endpoint_Version'Access);
      Directory_Server.Attach (Context, Endpoint_Directory'Access);
      Lines_Server.Attach (Context, Endpoint_Entry'Access);
      Attach_Stream_Endpoints;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Service_Cap);

      Served := The_File.Writable_File_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -------------------
   -- Directory_For --
   -------------------

   function Directory_For (Node : Valid_Node_Id) return Directory_Access is
   begin
      if Directory_Map.Contains (Node) then
         return Directory_Map.Element (Node);
      end if;

      declare
         Directory : constant Directory_Access :=
           new Directory_Object'(Node => Node, Epoch => Epoch);
      begin
         Directory_Server.Attach (Context, Directory);
         Directory_Map.Insert (Node, Directory);
         return Directory;
      end;
   end Directory_For;

   -------------------
   -- End_Of_Stream --
   -------------------

   overriding function End_Of_Stream (S : Byte_Source) return Boolean is
   begin
      return S.Next > DCF.Streams.Zs_Size_Type (Length_Of (File_Buffer));
   end End_Of_Stream;

   -----------------
   -- Ensure_Tree --
   -----------------

   procedure Ensure_Tree is
   begin
      if not Tried or else Tried_Generation /= Generation (File_Buffer) then
         Load_Tree;
      end if;

      if not Tree.Is_Loaded then
         raise Constraint_Error with Refusal (1 .. Refusal_Last);
      end if;
   end Ensure_Tree;

   ---------------
   -- Entry_For --
   ---------------

   function Entry_For (Node : Valid_Node_Id) return Entry_Access is
   begin
      if Entry_Map.Contains (Node) then
         return Entry_Map.Element (Node);
      end if;

      declare
         File : constant Entry_Access := new Entry_Object;
      begin
         File.Node := Node;
         File.Epoch := Epoch;
         Lines_Server.Attach (Context, File);
         Entry_Map.Insert (Node, File);
         return File;
      end;
   end Entry_For;

   --------------
   -- Get_Line --
   --------------

   --  The reader of lines goes on from where it is if it is before the
   --  line in the same block of lines, and otherwise starts from the
   --  index.

   overriding function Get_Line
     (Item  : in out Entry_Object;
      Index : Positive)
      return String
   is
      Node    : Valid_Node_Id;
      Text    : Byte_Vectors.Vector;
      Ended   : Boolean := False;
      Element : Stream_Element;
      Found   : Boolean;
   begin
      Index_Lines (Item);
      Node := Valid (Item.Node, Item.Epoch);

      if Index > Item.Count then
         raise Constraint_Error with "no such line";
      end if;

      if not Zip_Trees.Is_Open (Line_Reader)
        or else Line_Node /= Node
        or else Index < Line_Next
        or else Index - Line_Next >= Line_Step
      then
         declare
            Block : constant Positive := (Index - 1) / Line_Step + 1;
         begin
            Open_Line_Reader (Node, Item.Starts.Element (Block));
            Line_Next := (Block - 1) * Line_Step + 1;
         end;
      end if;

      --  If reading fails, the reader of lines is started again.

      Line_Node := Zip_Trees.No_Node;
      loop
         Next_Byte (Element, Found);
         exit when not Found;
         if Line_Next = Index then
            if Element = Line_Feed then
               Ended := True;
               exit;
            end if;
            Text.Append (Element);
         elsif Element = Line_Feed then
            Line_Next := Line_Next + 1;
         end if;
      end loop;
      Line_Node := Node;
      Line_Next := Index + 1;

      declare
         Length : Natural := Natural (Text.Length);
      begin
         if Ended and then Length > 0
           and then Text.Last_Element = Carriage_Return
         then
            Length := Length - 1;
         end if;

         return Result : String (1 .. Length) do
            for I in Result'Range loop
               Result (I) := Character'Val (Text.Element (I));
            end loop;
         end return;
      end;
   end Get_Line;

   -----------
   -- Index --
   -----------

   overriding function Index
     (S : Byte_Source)
      return DCF.Streams.Zs_Index_Type
   is
   begin
      return S.Next;
   end Index;

   -----------------
   -- Index_Lines --
   -----------------

   procedure Index_Lines (Item : in out Entry_Object'Class) is
      Node    : constant Valid_Node_Id := Valid (Item.Node, Item.Epoch);
      Size    : constant Size_Type := Tree.Size (Node);
      Offset  : Size_Type := 0;
      Element : Stream_Element;
      Found   : Boolean;
   begin
      if Item.Indexed then
         return;
      end if;

      Open_Line_Reader (Node, 0);
      Line_Next := 1;
      Item.Starts.Clear;
      Item.Count := 0;
      if Size > 0 then
         Item.Count := 1;
         Item.Starts.Append (0);
         loop
            Next_Byte (Element, Found);
            exit when not Found;
            Offset := Offset + 1;
            if Element = Line_Feed and then Offset < Size then
               Item.Count := Item.Count + 1;
               if Item.Count mod Line_Step = 1 then
                  Item.Starts.Append (Offset);
               end if;
            end if;
         end loop;
      end if;

      Zip_Trees.Close (Line_Reader);
      Line_Node := Zip_Trees.No_Node;
      Item.Indexed := True;
   end Index_Lines;

   ----------------
   -- Line_Count --
   ----------------

   overriding function Line_Count
     (Item : in out Entry_Object)
      return Natural
   is
   begin
      Index_Lines (Item);
      return Item.Count;
   end Line_Count;

   ---------------
   -- Load_Tree --
   ---------------

   --  The objects of the old epoch are dropped from the maps, and their
   --  readers closed, before the tree they read is cleared.

   procedure Load_Tree is
      Reader : Entry_Reader_Access := Entry_Readers;
   begin
      while Reader /= null loop
         if Zip_Trees.Is_Open (Reader.Reader) then
            Zip_Trees.Close (Reader.Reader);
         end if;
         Reader := Reader.Next;
      end loop;

      if Zip_Trees.Is_Open (Line_Reader) then
         Zip_Trees.Close (Line_Reader);
      end if;
      Line_Node := Zip_Trees.No_Node;

      Directory_Map.Clear;
      Entry_Map.Clear;
      Epoch := (if Epoch = Epoch_Number'Last then 1 else Epoch + 1);

      Tree.Clear;
      Tried := True;
      Tried_Generation := Generation (File_Buffer);
      Refusal_Last := 0;

      Source.Next := 1;
      Tree.Load (Source'Access);
   exception
      when E : Zip_Trees.Not_A_Tree =>
         Set_Refusal (Ada.Exceptions.Exception_Message (E));
      when others =>
         Set_Refusal ("not a zip archive");
   end Load_Tree;

   ------------
   -- Lookup --
   ------------

   function Lookup (Path : String) return Node_Id is
      Node  : Node_Id := Zip_Trees.Root;
      First : Positive := Path'First;
   begin
      if Path'Length = 0 then
         return Node;
      end if;

      for Last in Path'Range loop
         if Last = Path'Last or else Path (Last + 1) = '/' then
            if not Tree.Is_Directory (Node) then
               return Zip_Trees.No_Node;
            end if;
            Node := Tree.Find (Node, Path (First .. Last));
            if Node = Zip_Trees.No_Node then
               return Node;
            end if;
            First := Last + 2;
         end if;
      end loop;

      return Node;
   end Lookup;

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

   ---------------
   -- Next_Byte --
   ---------------

   procedure Next_Byte
     (Element : out Stream_Element;
      Found   : out Boolean)
   is
   begin
      if Pending_First > Pending_Last then
         Zip_Trees.Read (Line_Reader, Pending, Pending_Last);
         Pending_First := Pending'First;
         if Pending_Last < Pending'First then
            Element := 0;
            Found := False;
            return;
         end if;
      end if;

      Element := Pending (Pending_First);
      Pending_First := Pending_First + 1;
      Found := True;
   end Next_Byte;

   -----------------
   -- Node_Branch --
   -----------------

   function Node_Branch
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Class
   is
   begin
      if not Is_Directory (Directory, Index) then
         raise Constraint_Error with "get branch: not a directory";
      end if;

      return Rose.Interfaces.Common.Tree.Client.From_Cap
        (Directory_For (Tree.Child (Directory, Index)).Tree_Cap);
   end Node_Branch;

   --------------------
   -- Node_Directory --
   --------------------

   function Node_Directory
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Directory_Class
   is
   begin
      if not Is_Directory (Directory, Index) then
         return Rose.Interfaces.Files.Directory.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      return Rose.Interfaces.Files.Directory.Client.From_Cap
        (Directory_For (Tree.Child (Directory, Index)).Directory_Cap);
   end Node_Directory;

   --------------------
   -- Node_File_Kind --
   --------------------

   function Node_File_Kind
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Kind
   is
   begin
      if Tree.Is_Directory (Child_Of (Directory, Index)) then
         return Rose.Interfaces.Files.Directory.Directory;
      else
         return Rose.Interfaces.Files.Directory.Ordinary_File;
      end if;
   end Node_File_Kind;

   ---------------
   -- Node_Kind --
   ---------------

   function Node_Kind
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Entry_Kind
   is
   begin
      if Index > Tree.Child_Count (Directory) then
         return Rose.Interfaces.Common.Tree.Other;
      elsif Tree.Is_Directory (Tree.Child (Directory, Index)) then
         return Rose.Interfaces.Common.Tree.Branch;
      else
         return Rose.Interfaces.Common.Tree.Leaf;
      end if;
   end Node_Kind;

   ------------------
   -- Node_Kind_Id --
   ------------------

   function Node_Kind_Id
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id
   is
   begin
      if not Is_File (Directory, Index) then
         raise Constraint_Error with "entry kind: not a file";
      end if;
      return Text_Kind;
   end Node_Kind_Id;

   ---------------
   -- Node_Leaf --
   ---------------

   function Node_Leaf
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Readable_Class
   is
   begin
      if not Is_File (Directory, Index) then
         raise Constraint_Error with "get leaf: not a file";
      end if;

      return Rose.Interfaces.Streams.Readable.Client.From_Cap
        (Entry_For (Tree.Child (Directory, Index)).Readable_Cap);
   end Node_Leaf;

   ---------------
   -- Node_Name --
   ---------------

   function Node_Name
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return String
   is
   begin
      if Index > Tree.Child_Count (Directory) then
         return "";
      end if;
      return Tree.Name (Tree.Child (Directory, Index));
   end Node_Name;

   ------------------------
   -- Node_Ordinary_File --
   ------------------------

   function Node_Ordinary_File
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Class
   is
   begin
      if not Is_File (Directory, Index) then
         return Rose.Interfaces.Files.File.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      return Rose.Interfaces.Files.File.Client.From_Cap
        (Entry_For (Tree.Child (Directory, Index)).File_Cap);
   end Node_Ordinary_File;

   ---------------
   -- Node_Size --
   ---------------

   function Node_Size
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Storage_Count
   is
   begin
      if not Is_File (Directory, Index) then
         return 0;
      end if;
      return Storage_Count (Tree.Size (Tree.Child (Directory, Index)));
   end Node_Size;

   -------------------------
   -- Node_Special_Reader --
   -------------------------

   function Node_Special_Reader
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Special_Reader_Class
   is
      pragma Unreferenced (Directory, Index);
   begin
      return raise Constraint_Error with
        "get special reader: not a special file";
   end Node_Special_Reader;

   -----------------------
   -- Open_Entry_Reader --
   -----------------------

   function Open_Entry_Reader
     (File : Valid_Node_Id)
      return Entry_Reader_Access
   is
      Reader : Entry_Reader_Access := Entry_Readers;
   begin
      Check_Readable (File);

      while Reader /= null and then Reader.Open loop
         Reader := Reader.Next;
      end loop;

      if Reader = null then
         Reader := new Entry_Reader_Object;
         Reader.Next := Entry_Readers;
         Entry_Readers := Reader;
      end if;

      Reader.Open := True;
      Reader.Node := File;
      Reader.Epoch := Epoch;
      Reader.Position := 0;
      Reader_Server.Attach (Context, Reader);
      return Reader;
   end Open_Entry_Reader;

   ----------------------
   -- Open_Line_Reader --
   ----------------------

   procedure Open_Line_Reader
     (File  : Valid_Node_Id;
      Start : Size_Type)
   is
   begin
      Check_Readable (File);
      if Zip_Trees.Is_Open (Line_Reader) then
         Zip_Trees.Close (Line_Reader);
      end if;
      Line_Node := Zip_Trees.No_Node;

      Zip_Trees.Open (Line_Reader, Tree, File);
      if Start > 0 then
         Zip_Trees.Seek (Line_Reader, Start);
      end if;
      Line_Node := File;
      Pending_First := Pending'First;
      Pending_Last := Pending'First - 1;
   end Open_Line_Reader;

   -----------------
   -- Open_Reader --
   -----------------

   overriding function Open_Reader
     (Item : in out Entry_Object)
      return Releasable_Reader_Class
   is
      Reader : constant Entry_Reader_Access :=
        Open_Entry_Reader (Valid (Item.Node, Item.Epoch));
   begin
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Reader.Releasable_Reader_Cap);
   end Open_Reader;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   overriding function Open_Seekable_Reader
     (Item : in out Entry_Object)
      return Seekable_Reader_Class
   is
      Reader : constant Entry_Reader_Access :=
        Open_Entry_Reader (Valid (Item.Node, Item.Epoch));
   begin
      return Readers.Client.From_Cap (Reader.Seekable_Reader_Cap);
   end Open_Seekable_Reader;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Byte_Source;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Length : constant Storage_Count := Length_Of (File_Buffer);
      Next   : constant DCF.Streams.Zs_Size_Type := Stream.Next;
   begin
      if Item'Length = 0
        or else Next > DCF.Streams.Zs_Size_Type (Length)
      then
         Last := Item'First - 1;
         return;
      end if;

      declare
         Count : constant Storage_Count :=
           Storage_Count'Min
             (Item'Length, Length - Storage_Count (Next) + 1);
         Bytes : constant Storage_Array :=
           Slice (File_Buffer, Positive (Next), Count);
      begin
         for I in 0 .. Stream_Element_Offset (Count) - 1 loop
            Item (Item'First + I) :=
              Stream_Element (Bytes (Bytes'First + Storage_Offset (I)));
         end loop;
         Last := Item'First + Stream_Element_Offset (Count) - 1;
         Stream.Next := Next + DCF.Streams.Zs_Size_Type (Count);
      end;
   end Read;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Entry_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Node : constant Valid_Node_Id := Valid (Item.Node, Item.Epoch);
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      if not Zip_Trees.Is_Open (Item.Reader) then
         Zip_Trees.Open (Item.Reader, Tree, Node);
      end if;
      if Zip_Trees.Position (Item.Reader) /= Item.Position then
         Zip_Trees.Seek (Item.Reader, Item.Position);
      end if;

      Zip_Trees.Read (Item.Reader, Buffer, Last);
      Item.Position := Zip_Trees.Position (Item.Reader);
   end Read;

   ---------------
   -- Read_Path --
   ---------------

   function Read_Path
     (Stream : not null access Root_Stream_Type'Class)
      return String_Access
   is
      Length : Natural;
   begin
      Natural'Read (Stream, Length);
      return Path : constant String_Access := new String (1 .. Length) do
         for Ch of Path.all loop
            Character'Read (Stream, Ch);
         end loop;
      end return;
   end Read_Path;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Format : Rose.Words.Word_32;
      Count  : Natural;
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

      for Kind in Restored_Kind loop
         Natural'Read (Stream, Count);
         for I in 1 .. Count loop
            declare
               Object : Restored_Object;
            begin
               Object.Kind := Kind;
               Rose.Objects.Capability_Identifier'Read
                 (Stream, Object.Identifier);
               Object.Path := Read_Path (Stream);
               Object.Position := 0;
               if Kind = Restored_Reader then
                  Rose.Words.Word_64'Read (Stream, Object.Position);
               end if;
               Restored.Append (Object);
            end;
         end loop;
      end loop;
   end Read_State;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the reader.

   overriding procedure Release (Item : in out Entry_Reader_Object) is
   begin
      Item.Open := False;
      if Zip_Trees.Is_Open (Item.Reader) then
         Zip_Trees.Close (Item.Reader);
      end if;
   end Release;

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

   ---------------
   -- Root_Node --
   ---------------

   function Root_Node return Valid_Node_Id is
   begin
      Ensure_Tree;
      return Zip_Trees.Root;
   end Root_Node;

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Item              : in out Entry_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64)
   is
      Size : constant Size_Type := Tree.Size (Valid (Item.Node, Item.Epoch));
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Item.Position :=
        (if Offset_From_Start > Rose.Words.Word_64 (Size) then Size
         else Size_Type (Offset_From_Start));
   end Seek;

   ---------------
   -- Set_Index --
   ---------------

   overriding procedure Set_Index
     (S  : in out Byte_Source;
      To : DCF.Streams.Zs_Index_Type)
   is
   begin
      S.Next := To;
   end Set_Index;

   -----------------
   -- Set_Refusal --
   -----------------

   procedure Set_Refusal (Message : String) is
      Text : constant String :=
        (if Message = "" then "not a zip archive" else Message);
   begin
      Refusal_Last := Natural'Min (Text'Length, Refusal'Length);
      Refusal (1 .. Refusal_Last) :=
        Text (Text'First .. Text'First + Refusal_Last - 1);
   end Set_Refusal;

   ----------
   -- Size --
   ----------

   overriding function Size
     (S : Byte_Source)
      return DCF.Streams.Zs_Size_Type
   is
      pragma Unreferenced (S);
   begin
      return DCF.Streams.Zs_Size_Type (Length_Of (File_Buffer));
   end Size;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------
   -- Valid --
   -----------

   function Valid
     (Node     : Node_Id;
      Of_Epoch : Epoch_Number)
      return Valid_Node_Id
   is
   begin
      Ensure_Tree;
      if Node = Zip_Trees.No_Node or else Of_Epoch /= Epoch then
         raise Constraint_Error with "the archive has changed";
      end if;
      return Node;
   end Valid;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Stream : in out Byte_Source;
      Item   : Stream_Element_Array)
   is
      pragma Unreferenced (Stream, Item);
   begin
      raise Constraint_Error with "the archive is read through its bytes";
   end Write;

   ----------------
   -- Write_Path --
   ----------------

   procedure Write_Path
     (Stream : not null access Root_Stream_Type'Class;
      Path   : String)
   is
   begin
      Natural'Write (Stream, Path'Length);
      for Ch of Path loop
         Character'Write (Stream, Ch);
      end loop;
   end Write_Path;

   -----------------
   -- Write_State --
   -----------------

   --  File_Store's state, then the tree's objects of the current epoch, by
   --  path, which a restored server finds again in the bytes. Those of
   --  older epochs fail already, so they aren't kept.

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      --  Its one cap, Cap_Set_Service, is its command's argument, which
      --  Rose.Replacement hands over (#901).

      Current : constant Boolean :=
        Tried and then Tried_Generation = Generation (File_Buffer)
        and then Tree.Is_Loaded;
      Count   : Natural := 0;
      Reader  : Entry_Reader_Access;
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

      if not Current then
         Natural'Write (Stream, 0);  --  directories
         Natural'Write (Stream, 0);  --  files
         Natural'Write (Stream, 0);  --  readers
         return;
      end if;

      Natural'Write (Stream, Natural (Directory_Map.Length));
      for Directory of Directory_Map loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Directory_Server.Identifier_Of (Context, Directory));
         Write_Path (Stream, Tree.Path (Directory.Node));
      end loop;

      Natural'Write (Stream, Natural (Entry_Map.Length));
      for File of Entry_Map loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Lines_Server.Identifier_Of (Context, File));
         Write_Path (Stream, Tree.Path (File.Node));
      end loop;

      Reader := Entry_Readers;
      while Reader /= null loop
         if Reader.Open and then Reader.Epoch = Epoch then
            Count := Count + 1;
         end if;
         Reader := Reader.Next;
      end loop;
      Natural'Write (Stream, Count);

      Reader := Entry_Readers;
      while Reader /= null loop
         if Reader.Open and then Reader.Epoch = Epoch then
            Rose.Objects.Capability_Identifier'Write
              (Stream, Reader_Server.Identifier_Of (Context, Reader));
            Write_Path (Stream, Tree.Path (Reader.Node));
            Rose.Words.Word_64'Write
              (Stream, Rose.Words.Word_64 (Reader.Position));
         end if;
         Reader := Reader.Next;
      end loop;
   end Write_State;

end Zip_Server;
