--  Zip_Trees: a zip archive as a tree of directories and files, for the
--  zip kind's command and the zip viewer (ADR 0074, #1932).
--
--  Load reads an archive's central directory, with DCF-Ada, and builds
--  the tree its names describe: the root, a directory for each name that
--  ends with "/" and for each directory that the archive names only
--  through the paths of the files under it, and a file for each other
--  entry. Each node has a name (UTF-8), a parent, two times and, for a
--  file, a size; a directory's children are sorted by name, byte by
--  byte, so they keep one order and can be found by name quickly.
--
--  Load refuses the whole archive, raising Not_A_Tree with a message
--  that says why, rather than give a tree smaller or other than the
--  archive (ADR 0074, section 6):
--
--  * bytes that aren't a zip archive, or whose central directory or local
--    headers are damaged;
--  * a ZIP64 archive, which isn't read yet (#1944), whether its central
--    directory or only its local headers say so: every local header is
--    read and checked at load, so no file of the tree fails on its own
--    for a reason that is the archive's;
--  * a name that can't be in a tree: an absolute name, an empty
--    component, a "." or ".." component, a name that isn't UTF-8 when its
--    entry says it is, two entries with the same name (compared with
--    their case), or a name that is both a file and a directory, as "a"
--    and "a/b" are.
--
--  Names are UTF-8 when the entry's language encoding flag (general
--  purpose bit 11) is set, and code page 437 otherwise, which Load
--  converts. A "\" in a name is a separator, as DCF-Ada reads it.
--
--  Times are nanoseconds since 1970-01-01 UTC, as Core.Units.Time is (ADR
--  0053). A file's or a directory entry's times come from:
--
--  * its extended timestamp field (0x5455), when it has one: the
--    modification time from the central directory, and the creation time
--    from the local header, when it gives one, each read as unsigned
--    seconds since 1970, so up to 2106 (#2039);
--  * otherwise its NTFS field (0x000A): modification and creation times;
--  * otherwise its DOS date and time, read as UTC, since a zip records no
--    time zone.
--
--  An entry with one time gives it as both. A directory without an entry
--  of its own takes the newest modification time of anything beneath it,
--  as both of its times; the root has no entry, so the command that
--  serves the archive gives the archive file's own times for it.
--
--  A File_Reader reads one file with seeks (DCF.Unzip.Entry_Readers). A
--  file's restart points are kept in the tree, shared by every reader of
--  it and kept until the tree is cleared or loaded again, so no seek
--  inflates more than the restart interval plus one match, whichever
--  reader took the points (ADR 0074, section 5).
--
--  When the archive's bytes change, the command loads the tree again (ADR
--  0074, section 7). Every reader opened on the old tree fails from then
--  on, with Tree_Changed, and node ids from it mean nothing.

with Ada.Streams;
with Interfaces;

with DCF.Streams;

private with Ada.Containers.Indefinite_Vectors;
private with Ada.Containers.Vectors;
private with Ada.Finalization;

private with DCF.Unzip.Entry_Readers;
private with DCF.Zip;

package Zip_Trees is

   use type Ada.Streams.Stream_Element_Offset;
   use type DCF.Streams.Zs_Size_Type;

   type Zip_Tree is tagged limited private;

   type Time is new Interfaces.Integer_64;
   --  Nanoseconds since 1970-01-01 00:00 UTC

   subtype Size_Type is DCF.Streams.Zs_Size_Type;

   type Node_Id is new Natural;
   subtype Valid_Node_Id is Node_Id range 1 .. Node_Id'Last;

   No_Node : constant Node_Id := 0;
   Root    : constant Valid_Node_Id := 1;

   Not_A_Tree : exception;
   --  Load: the archive can't be read as a tree, for the reason that the
   --  exception's message gives

   Default_Restart_Interval : constant := 2**20;
   --  1 MiB, as DCF.Unzip.Entry_Readers's

   procedure Load
     (Tree             : in out Zip_Tree;
      Source           : not null DCF.Streams.Zipstream_Class_Access;
      Restart_Interval : Ada.Streams.Stream_Element_Count :=
        Default_Restart_Interval)
     with Pre => Restart_Interval > 0;
   --  Read the archive in Source as a tree, in place of any tree already
   --  loaded. Source must outlive the tree, and isn't changed by anything
   --  but the tree's reads. On Not_A_Tree, Tree is left empty.

   procedure Clear (Tree : in out Zip_Tree)
     with Post => not Tree.Is_Loaded;
   --  Forget the tree. Readers opened on it fail from then on.

   function Is_Loaded (Tree : Zip_Tree) return Boolean;

   function Last_Node (Tree : Zip_Tree) return Node_Id
     with Pre => Tree.Is_Loaded;
   --  Nodes are numbered from Root to Last_Node; a parent's number is
   --  lower than its children's.

   function Is_Directory
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Boolean
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   function Name
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;
   --  The node's name in its directory, in UTF-8; "" for the root

   function Path
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;
   --  The node's names from the root, joined by "/"; "" for the root

   function Parent
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Node_Id
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;
   --  No_Node for the root

   function Child_Count
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id)
      return Natural
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory);

   function Child
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory)
     and then Index <= Tree.Child_Count (Directory);
   --  Directory's children in order of their names, byte by byte

   function Find
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Node_Id
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory);
   --  Directory's child called Name, compared with its case, or No_Node

   function Child_Index
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory);
   --  The index, for Child, of Directory's child called Name, or 0

   function Created
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Time
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   function Modified
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Time
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   function Size
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Size_Type
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);
   --  The file's size, uncompressed

   function Readable
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Boolean
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);
   --  True if the file is stored or deflated, and not encrypted

   function Unreadable_Reason
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File)
     and then not Tree.Readable (File);
   --  Why not: "encrypted", "compressed with bzip2", and so on

   type File_Reader is tagged limited private;

   Unreadable_File : exception;
   --  Open: the file isn't Readable; the message says why

   Damaged_File : exception;
   --  Read or Seek: the file's data can't be read as what its entry says,
   --  such as a CRC-32 that doesn't match. Once raised, every later Read
   --  and Seek of the reader raises it again.

   Tree_Changed : exception;
   --  Read or Seek: the tree that the reader was opened on has been
   --  loaded again or cleared

   procedure Open
     (Reader : in out File_Reader;
      Tree   : in out Zip_Tree'Class;
      File   : Valid_Node_Id)
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);
   --  Open File at its start. Tree must outlive Reader.

   function Is_Open (Reader : File_Reader) return Boolean;

   function Size (Reader : File_Reader) return Size_Type
     with Pre => Reader.Is_Open;

   function Position (Reader : File_Reader) return Size_Type
     with Pre => Reader.Is_Open;

   procedure Read
     (Reader : in out File_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
     with Pre => Reader.Is_Open;
   --  Read up to Buffer'Length bytes from Position; Last is Buffer'First
   --  - 1 at the end of the file

   procedure Seek
     (Reader : in out File_Reader;
      To     : Size_Type)
     with Pre => Reader.Is_Open and then To <= Reader.Size;

   procedure Close (Reader : in out File_Reader)
     with Post => not Reader.Is_Open;

   --  For tests

   function Last_Seek_Inflated (Reader : File_Reader) return Size_Type
     with Pre => Reader.Is_Open;
   --  How many bytes the last Seek inflated on its way to its target

   function Restart_Points
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Natural
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);
   --  How many restart points the tree keeps for File

private

   package Name_Vectors is
     new Ada.Containers.Indefinite_Vectors (Valid_Node_Id, String);

   type Table_Access is access DCF.Unzip.Entry_Readers.Restart_Table;

   type Node_Record is record
      Parent      : Node_Id := No_Node;
      Directory   : Boolean := False;
      Explicit    : Boolean := False;   --  A directory with its own entry
      Created     : Time := 0;
      Modified    : Time := 0;
      Newest      : Time := Time'First; --  Newest Modified beneath, or own
      First_Child : Natural := 0;       --  In Children, from 1
      Child_Count : Natural := 0;
      Size        : Size_Type := 0;
      Readable    : Boolean := True;
      Table       : Table_Access;       --  Restart points, once opened
   end record;

   package Node_Vectors is
     new Ada.Containers.Vectors (Valid_Node_Id, Node_Record);

   package Child_Vectors is
     new Ada.Containers.Vectors (Positive, Valid_Node_Id);

   type Generation_Type is mod 2**32;

   type Info_Access is access DCF.Zip.Zip_Info;
   --  A Zip_Info can be loaded once, so each Load makes a new one

   type Zip_Tree is new Ada.Finalization.Limited_Controlled with record
      Loaded     : Boolean := False;
      Generation : Generation_Type := 0;   --  Changed by Load and Clear
      Source     : DCF.Streams.Zipstream_Class_Access;
      Info       : Info_Access;
      Interval   : Ada.Streams.Stream_Element_Count := 1;
      Nodes      : Node_Vectors.Vector;
      Names      : Name_Vectors.Vector;   --  Each node's name
      Entries    : Name_Vectors.Vector;   --  Each node's entry, or ""
      Reasons    : Name_Vectors.Vector;   --  Unreadable_Reason, or ""
      Children   : Child_Vectors.Vector;
   end record;

   overriding procedure Finalize (Tree : in out Zip_Tree);

   type Tree_Access is access all Zip_Tree'Class;

   type File_Reader is new Ada.Finalization.Limited_Controlled with record
      Opened     : Boolean := False;
      Tree       : Tree_Access;
      Generation : Generation_Type := 0;
      Reader     : DCF.Unzip.Entry_Readers.Entry_Reader;
   end record;

end Zip_Trees;
