--  Read_Only_Trees: what a server of a read-only tree of directories and
--  files asks of the tree it serves (ADR 0074, sections 3 to 7; ADR 0078,
--  section 4). A model of a tree, such as a zip archive's or a FAT file
--  system's, extends Tree and File_Reader, and Read_Only_Trees.Services
--  serves it. Nothing here is Rose's or a model's, so a model's host
--  tests can build it.
--
--  A tree has a root, which is a directory, and every other node is a
--  directory or a file in exactly one directory. A directory's children
--  have an order, which a model keeps for as long as it gives the same
--  tree, and their names are distinct, compared with their case. Node ids
--  are a model's own, and mean something only in the tree that gave them.

with Ada.Streams;
with Interfaces;

package Read_Only_Trees is

   type Node_Id is new Natural;
   subtype Valid_Node_Id is Node_Id range 1 .. Node_Id'Last;

   No_Node : constant Node_Id := 0;

   type Size_Type is range 0 .. 2 ** 63 - 1;
   --  A count of bytes

   type Time is new Interfaces.Integer_64;
   --  Nanoseconds since 1970-01-01 00:00 UTC; a time at or before then is
   --  served as 0

   type Tree is abstract tagged limited null record;

   type Tree_Access is access all Tree'Class;

   function Root (Model : Tree) return Valid_Node_Id is abstract;

   function Is_Directory
     (Model : Tree;
      Node  : Valid_Node_Id)
      return Boolean
      is abstract;

   function Name
     (Model : Tree;
      Node  : Valid_Node_Id)
      return String
      is abstract;
   --  The node's name in its directory, in UTF-8; "" for the root

   function Path
     (Model : Tree;
      Node  : Valid_Node_Id)
      return String
      is abstract;
   --  The node's names from the root, joined by "/"; "" for the root

   function Child_Count
     (Model     : Tree;
      Directory : Valid_Node_Id)
      return Natural
      is abstract;

   function Child
     (Model     : Tree;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
      is abstract;
   --  Index is at most Child_Count (Directory)

   function Find
     (Model     : Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
      is abstract;
   --  The index, for Child, of Directory's child called exactly Name,
   --  compared with its case (#2029), or 0

   function Created
     (Model : Tree;
      Node  : Valid_Node_Id)
      return Time
      is abstract;

   function Modified
     (Model : Tree;
      Node  : Valid_Node_Id)
      return Time
      is abstract;

   --  Of a file, not a directory:

   function Size
     (Model : Tree;
      File  : Valid_Node_Id)
      return Size_Type
      is abstract;

   function Readable
     (Model : Tree;
      File  : Valid_Node_Id)
      return Boolean
      is abstract;

   function Unreadable_Reason
     (Model : Tree;
      File  : Valid_Node_Id)
      return String
      is abstract;
   --  Why File isn't Readable

   --  A reader reads one file of the tree that made it, with seeks. It
   --  can be opened, closed and opened again, on any file of that tree,
   --  as often as its holder likes. A model may fail a reader's Read or
   --  Seek, by raising, when its tree has changed since it was opened.

   type File_Reader is abstract tagged limited null record;

   type File_Reader_Access is access all File_Reader'Class;

   function New_Reader
     (Model : in out Tree)
      return not null File_Reader_Access
      is abstract;
   --  A reader of Model's files, closed. Model must outlive it.

   procedure Open
     (Reader : in out File_Reader;
      File   : Valid_Node_Id)
      is abstract;
   --  Open File at its start. It must be Readable.

   function Is_Open (Reader : File_Reader) return Boolean is abstract;

   function Size (Reader : File_Reader) return Size_Type is abstract;

   function Position (Reader : File_Reader) return Size_Type is abstract;

   procedure Read
     (Reader : in out File_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
      is abstract;
   --  Read up to Buffer'Length bytes from Position; Last is Buffer'First
   --  - 1 at the end of the file

   procedure Seek
     (Reader : in out File_Reader;
      To     : Size_Type)
      is abstract;
   --  To is at most Size

   procedure Close (Reader : in out File_Reader) is abstract;

end Read_Only_Trees;
