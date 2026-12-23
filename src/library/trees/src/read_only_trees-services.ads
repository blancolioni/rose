with Ada.Streams;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Reader;

private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Vectors;

package Read_Only_Trees.Services is

   --  A read-only tree served (ADR 0074, sections 3 to 7): the tree of a
   --  zip archive, which the zip kind's command and the zip viewer serve
   --  (section 9), or of a FAT file system (ADR 0078, section 4). A
   --  Tree_Service serves one tree, through the server context it is
   --  given, and a process can have as many as it likes.
   --
   --  The root is served by the server that holds the service, as the zip
   --  command serves its archive file, through the operations on the root
   --  below. Its directories and files are served as objects made the
   --  first time a client asks for each, and readers are opened on its
   --  files. Every object knows its own service.
   --
   --  The service serves the tree that Set_Tree last gave it. Each
   --  Set_Tree and each Invalidate starts an epoch, and an object given
   --  out in one epoch fails in every later one, so a client that holds a
   --  directory, file or reader of a tree that has since changed is told
   --  so, and never sees a different entry through it. Such an object
   --  stays attached, since only a resource can be detached, but it is
   --  never given out again. After Invalidate, and before the first
   --  Set_Tree, there is no tree: every operation on the root, and on
   --  every object, fails with the reason that Invalidate gave. Once a tree
   --  is set again, an older object fails with Changed_Reason.
   --
   --  Before each operation on the root or on an object, the service
   --  calls Refresh, which a service whose tree follows something else,
   --  such as a file's bytes, overrides to set the tree again when that
   --  changes.

   use System.Storage_Elements;

   subtype Time is Rose.Interfaces.Core.Units.Time;

   subtype Tree_Class is Rose.Interfaces.Common.Tree.Tree_Object'Class;
   subtype Readable_Class is
     Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;
   subtype Directory_Class is
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   subtype Special_Reader_Class is
     Rose.Interfaces.Streams.Reader.Reader_Object'Class;

   type Tree_Service
     (Context : not null access Rose.Server.Server_Context)
   is tagged limited private;
   --  The tree's objects are attached to Context.

   type Service_Access is access all Tree_Service'Class;

   procedure Refresh (Service : in out Tree_Service) is null;
   --  Called before each operation on the root and on each object.

   function Is_Current (Service : Tree_Service) return Boolean;
   --  Whether the tree is still the one that Write_Tree_State should
   --  write the objects of, without a Refresh. By default, whether the
   --  service has a tree.

   function Changed_Reason (Service : Tree_Service) return String
   is ("the tree has changed");
   --  Why an object of an older epoch fails, when there is a tree.

   procedure Set_Tree
     (Service : in out Tree_Service'Class;
      Model   : not null Tree_Access);
   --  Serve Model, from a new epoch. Model must outlive the readers that
   --  the service makes of it: until a Set_Tree with another model, which
   --  frees them, or for as long as the service lasts.

   procedure Invalidate
     (Service : in out Tree_Service'Class;
      Reason  : String);
   --  Serve no tree, from a new epoch: every object given out so far, and
   --  every operation on the root, fails with Reason, until Set_Tree. The
   --  readers of the old tree are closed before Invalidate returns, so
   --  its model can then be cleared. Reason is cut to 200 characters.

   function Has_Tree (Service : Tree_Service'Class) return Boolean;

   --  The root's entries, by index, as the directory command gives them,
   --  after a Refresh. Each raises Constraint_Error, with the reason, if
   --  there is no tree.

   function Entry_Count (Service : in out Tree_Service'Class) return Natural;

   function Entry_Name
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return String;

   function Entry_Kind_Of
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind;

   function Find_Entry
     (Service : in out Tree_Service'Class;
      Name    : String)
      return Natural;

   function Get_Branch
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Tree_Class;

   function Get_Leaf
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Readable_Class;

   function Entry_File_Kind
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind;

   function Entry_Size
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Storage_Count;

   function Entry_Created
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Time;

   function Entry_Modified
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Time;

   function Get_Ordinary_File
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return File_Class;

   function Get_Directory
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Directory_Class;

   function Get_Special_Reader
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Special_Reader_Class;
   --  Raises: there are no special files in a read-only tree.

   function Entry_Kind
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Objects.Endpoint_Id;

   procedure Attach_Endpoints
     (Service     : in out Tree_Service'Class;
      With_Reader : Boolean);
   --  Attach objects that are never given out, one for each package that
   --  serves the tree's objects, for its endpoints (#866): a directory, a
   --  file, and a reader if With_Reader. A server that serves readers of
   --  its own through the same package, as File_Store does, has one
   --  already. They are of no epoch, so a call to one of them fails. The
   --  endpoints are the process's, not a tree's, so a process calls this
   --  once, for any one of its services, which the objects are then of;
   --  a second call raises Program_Error.

   --  A server that can be replaced keeps the tree's objects of the
   --  current epoch in its state, by path, and attaches them again with
   --  the identifiers they had, if the tree still has them.

   procedure Write_Tree_State
     (Service : in out Tree_Service'Class;
      Stream  : not null access Ada.Streams.Root_Stream_Type'Class);
   --  The objects of the current epoch, if Is_Current, or none.

   procedure Read_Tree_State
     (Service : in out Tree_Service'Class;
      Stream  : not null access Ada.Streams.Root_Stream_Type'Class);
   --  What Write_Tree_State wrote. The server writes and checks a format
   --  word of its own before it.

   procedure Attach_Restored (Service : in out Tree_Service'Class);
   --  Attach the objects that Read_Tree_State read, which the tree, after
   --  a Refresh, still has, with their old identifiers.

private

   use Ada.Streams;

   type Epoch_Number is mod 2 ** 32;

   --  The objects, which the body declares.

   type Directory_Object;
   type Directory_Access is access Directory_Object;

   type Entry_Object;
   type Entry_Access is access Entry_Object;

   type Entry_Reader_Object;
   type Entry_Reader_Access is access Entry_Reader_Object;

   --  The objects of the current epoch, by node.

   package Directory_Maps is
     new Ada.Containers.Ordered_Maps (Valid_Node_Id, Directory_Access);

   package Entry_Maps is
     new Ada.Containers.Ordered_Maps (Valid_Node_Id, Entry_Access);

   --  The tree's objects that the state had, which Attach_Restored
   --  attaches again if the tree still has them.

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

   Reason_Length : constant := 200;

   type Tree_Service
     (Context : not null access Rose.Server.Server_Context)
   is tagged limited
      record
         Model        : Tree_Access;
         Reader_Model : Tree_Access;
         --  The model that made the readers that the service has.

         Epoch        : Epoch_Number := 1;
         --  The current epoch. No object is ever of epoch 0, the endpoint
         --  objects' (#866), so a call to one of them fails.

         Reason       : String (1 .. Reason_Length) :=
           "no tree" & (8 .. Reason_Length => ' ');
         Reason_Last  : Natural := 7;
         --  Why there is no tree, when there isn't.

         Directory_Map : Directory_Maps.Map;
         Entry_Map     : Entry_Maps.Map;

         --  The reader of lines, shared by every file: it is at the start
         --  of line Line_Next of the file Line_Node, with what it has read
         --  beyond that in Pending, so that reading a file's lines one
         --  after another reads it once.

         Line_Reader   : File_Reader_Access;
         Line_Node     : Node_Id := No_Node;
         Line_Next     : Positive := 1;
         Pending       : Stream_Element_Array (1 .. 4096);
         Pending_First : Stream_Element_Offset := 1;
         Pending_Last  : Stream_Element_Offset := 0;

         Entry_Readers : Entry_Reader_Access;
         --  The pool of readers of files.

         Restored      : Restored_Vectors.Vector;
      end record;

   function Is_Current (Service : Tree_Service) return Boolean
   is (Service.Model /= null);

   function Has_Tree (Service : Tree_Service'Class) return Boolean
   is (Service.Model /= null);

end Read_Only_Trees.Services;
