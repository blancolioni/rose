with Ada.Streams;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Streams.Readable;
with Rose.Interfaces.Streams.Reader;

with Zip_Trees;

generic
   Context : in out Rose.Server.Server_Context;
   --  The context that serves the tree's objects.

   type Generation_Number is private;
   with function Generation return Generation_Number;
   --  A value that changes whenever the bytes do. It is asked for before
   --  each tree operation.

   with function Length return System.Storage_Elements.Storage_Count;
   --  How many bytes there are.

   with procedure Read_Bytes
     (Offset : System.Storage_Elements.Storage_Count;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);
   --  The bytes from Offset, counting from 0: as many as Item holds, or
   --  fewer only if the bytes end first.

package Zip_Tree_Service is

   --  The tree that a zip archive's bytes hold (ADR 0074, sections 3 to
   --  7), served read-only: shared by the zip kind's command, whose bytes
   --  are its file's, and the zip viewer, whose bytes are another file's
   --  (section 9). The tree is read with Zip_Trees the first time a tree
   --  operation is asked for after the bytes change. Its directories and
   --  files are served as objects made the first time a client asks for
   --  each, and readers are opened on its files.
   --
   --  Each load of the tree starts an epoch. An object given out in one
   --  epoch fails in every later one, so a client that holds a directory,
   --  file or reader of an archive that has since changed is told so, and
   --  never sees a different entry through it. Such an object stays
   --  attached, since only a resource can be detached, but it is never
   --  given out again. The root is the archive itself, which its command
   --  serves, and which follows its bytes.

   use System.Storage_Elements;

   subtype Valid_Node_Id is Zip_Trees.Valid_Node_Id;
   subtype Time is Rose.Interfaces.Core.Units.Time;

   subtype Tree_Class is Rose.Interfaces.Common.Tree.Tree_Object'Class;
   subtype Readable_Class is
     Rose.Interfaces.Streams.Readable.Readable_Object'Class;
   subtype File_Class is Rose.Interfaces.Files.File.File_Object'Class;
   subtype Directory_Class is
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   subtype Special_Reader_Class is
     Rose.Interfaces.Streams.Reader.Reader_Object'Class;

   function Root_Node return Valid_Node_Id;
   --  The root, after the tree is loaded again if the bytes have changed.
   --  Raises Constraint_Error, with the reason, if they aren't a zip
   --  archive.

   --  The entries of a directory of the tree, by index, as the directory
   --  command gives them, for the root and for each directory object.

   function Node_Count (Directory : Valid_Node_Id) return Natural;

   function Node_Name
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return String;

   function Node_Kind
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind;

   function Node_Find
     (Directory : Valid_Node_Id;
      Name      : String)
      return Natural;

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
      return Rose.Interfaces.Files.Directory.File_Kind;

   function Node_Size
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Storage_Count;

   function Node_Created
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Time;

   function Node_Modified
     (Directory : Valid_Node_Id;
      Index     : Positive)
      return Time;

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

   procedure Attach_Endpoints (With_Reader : Boolean);
   --  Attach objects that are never given out, one for each package that
   --  serves the tree's objects, for its endpoints (#866): a directory, a
   --  file, and a reader if With_Reader. A server that serves readers of
   --  its own through the same package, as File_Store does, has one
   --  already. They are of no epoch, so a call to them fails.

   --  A server that can be replaced keeps the tree's objects of the
   --  current epoch in its state, by path, and attaches them again with
   --  the identifiers they had, if the bytes still have them.

   procedure Write_Tree_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);

   procedure Read_Tree_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class);
   --  What Write_Tree_State wrote. The server writes and checks a format
   --  word of its own before it.

   procedure Attach_Restored;
   --  Attach the objects that Read_Tree_State read, which the bytes still
   --  have, with their old identifiers.

end Zip_Tree_Service;
