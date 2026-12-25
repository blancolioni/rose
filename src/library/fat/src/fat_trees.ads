--  Fat_Trees: a FAT file system as a read-only tree of directories and
--  files (ADR 0078, sections 4 and 5; #2035), for media, which serves the
--  file systems on USB sticks.
--
--  The blocks come from a Block_Source, which media makes of a stick's
--  block array and the host tests of an image file. Fat_Trees.Volumes
--  reads a source's partition table and says where its file systems are;
--  Load reads one of them as a tree.
--
--  Load reads the boot sector, decides from the count of clusters whether
--  the file system is FAT12, FAT16 or FAT32, as Microsoft's specification
--  says, and reads every directory, so the whole tree is known before it
--  is served, as the zip tree reads its central directory. Each node has
--  a name (UTF-8), a parent, two times and, for a file, a size and its
--  first cluster; a directory's children are sorted by name, byte by
--  byte, so they keep one order and can be found by name quickly.
--
--  Load refuses the whole file system, raising Not_A_Tree with a message
--  that says why, rather than serve a tree smaller or other than the one
--  on the disk (ADR 0074, section 6; ADR 0078, section 5):
--
--  * a boot sector that isn't FAT's or that contradicts itself, or a
--    file system larger than its volume;
--  * a directory whose cluster chain loops, leaves the volume, has a free
--    or bad cluster, or meets a cluster that another directory or file
--    has, as a directory that contains its parent or another ancestor
--    does; a directory longer than FAT allows (65,536 entries);
--  * a name that can't be in a tree: an empty name, a name with "/" or
--    NUL in it, "." or "..", or two entries of one directory with the
--    same name, compared with their case;
--  * more nodes than Load's limit.
--
--  A file's own problems fail only that file: it is listed, with its
--  size, and is not Readable, with a reason. These are a first cluster
--  that is out of range, or none for a file that isn't empty, and a
--  cluster chain that ends before the file's size is reached, or that
--  loops, leaves the volume, has a free or bad cluster, or meets a
--  cluster that another file or directory has. Load walks each file's
--  chain as far as its size needs, so it reads the FAT entries of every
--  cluster in use once, and keeps a bit for each cluster of the volume
--  while it does, to find a cluster that two chains share: 32 KiB for a
--  volume of 262,144 clusters.
--
--  Names come from an entry's long (VFAT) name, from UTF-16 to UTF-8,
--  when its entries are in sequence and their checksum matches the short
--  name; otherwise from the 8.3 name, from code page 437, with the case
--  flags that Windows NT sets for a lower-case base or extension. Deleted
--  entries, the volume label, "." and ".." are left out; hidden and
--  system entries are listed.
--
--  Times are nanoseconds since 1970-01-01 UTC, as Core.Units.Time is (ADR
--  0053). FAT stores local time without a zone, so it is read in the zone
--  that Load is given, or as UTC without one (ADR 0079, section 7, which
--  amends ADR 0078, section 4): created to 10 ms, modified to 2 s. A date
--  of 0, or a date or time that can't be, gives 0. The root has no entry,
--  so its times are 0.
--
--  A reader reads one file. When it is opened, it walks the file's chain
--  once, into a list of runs of contiguous clusters, so a seek is a
--  lookup in the list. It reads from the source directly, with no cache.
--  Nothing here ever writes.
--
--  When the tree is cleared or loaded again, every reader opened on the
--  old tree fails from then on, with Tree_Changed, and node ids from it
--  mean nothing. A tree and its readers are used by one task at a time.

with Ada.Streams;
with Interfaces;

with Read_Only_Trees;

private with Ada.Containers.Indefinite_Vectors;
private with Ada.Containers.Vectors;
private with Ada.Finalization;

package Fat_Trees is

   use Read_Only_Trees;

   type Block_Address is range 0 .. 2 ** 62 - 1;
   --  A block's number in a source, from 0, or a count of blocks

   Largest_Read : constant := 65_536;
   --  The most bytes that a tree asks a source for in one Read, as the
   --  invoke buffer of a block array's client holds (ADR 0078, section 6)

   type Block_Source is limited interface;
   --  Fixed-size blocks, which a tree reads and never writes

   function Block_Size (Source : Block_Source) return Positive
      is abstract;
   --  Bytes in a block: at least 512 and at most Largest_Read

   function Block_Count (Source : Block_Source) return Block_Address
      is abstract;

   procedure Read
     (Source : in out Block_Source;
      Start  : Block_Address;
      Count  : Positive;
      Buffer :    out Ada.Streams.Stream_Element_Array)
      is abstract;
   --  Read Count blocks from Start. Buffer'Length is Count times the block
   --  size, at most Largest_Read, and Start + Count is at most the block
   --  count. A source that can't read them raises, and the tree lets its
   --  exception through.

   type Source_Access is access all Block_Source'Class;

   type Fat_Type is (Fat_12, Fat_16, Fat_32);

   type Cluster_Number is new Interfaces.Unsigned_32;

   Not_A_Tree : exception;
   --  Load: the volume can't be read as a tree, for the reason that the
   --  exception's message gives

   Unreadable_File : exception;
   --  Open: the file isn't Readable; the message says why

   Damaged_File : exception;
   --  Open, Read or Seek: the file's cluster chain isn't what it was at
   --  Load, so the disk has changed under the tree

   Tree_Changed : exception;
   --  Read or Seek: the tree that the reader was opened on has been
   --  loaded again or cleared

   Default_Node_Limit : constant := 65_536;
   --  The most nodes, the root among them, that Load reads by default

   Root_Node : constant Valid_Node_Id := 1;

   type Fat_Tree is new Read_Only_Trees.Tree with private;

   type Local_Time_Function is access function
     (Local : Read_Only_Trees.Time)
      return Read_Only_Trees.Time;
   --  The moment, in nanoseconds since 1970-01-01 UTC, that is the local
   --  time Local, which counts the nanoseconds since 1970-01-01 00:00:00
   --  of the zone's clock

   procedure Load
     (Tree       : in out Fat_Tree;
      Source     : not null Source_Access;
      First      : Block_Address;
      Count      : Block_Address;
      Node_Limit : Positive := Default_Node_Limit;
      Local_Time : Local_Time_Function := null);
   --  Read the FAT file system in Count blocks of Source from First as a
   --  tree, in place of any tree already loaded, refusing it if it has
   --  more than Node_Limit nodes. Source must outlive the tree. On
   --  Not_A_Tree, or on an exception from Source, Tree is left empty.
   --  Each time on the volume is read as a local time with Local_Time,
   --  when it is given, and as UTC otherwise (ADR 0079, section 7).

   procedure Clear (Tree : in out Fat_Tree)
     with Post => not Tree.Is_Loaded;
   --  Forget the tree. Readers opened on it fail from then on.

   function Is_Loaded (Tree : Fat_Tree) return Boolean;

   function Kind (Tree : Fat_Tree) return Fat_Type
     with Pre => Tree.Is_Loaded;

   function Label (Tree : Fat_Tree) return String
     with Pre => Tree.Is_Loaded;
   --  The volume's label in UTF-8, without trailing spaces, from the root
   --  directory's volume label entry if it has one, and otherwise from
   --  the boot sector; "" if neither has one. It is as the disk has it:
   --  "NO NAME" is not taken as no label, nor is the case changed.

   function Cluster_Size (Tree : Fat_Tree) return Size_Type
     with Pre => Tree.Is_Loaded;
   --  Bytes in a cluster

   function Last_Node (Tree : Fat_Tree) return Node_Id
     with Pre => Tree.Is_Loaded;
   --  Nodes are numbered from Root_Node to Last_Node; a parent's number
   --  is lower than its children's, and a directory's children have
   --  consecutive numbers, in their order.

   function Parent
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Node_Id
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;
   --  No_Node for the root

   function First_Cluster
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Cluster_Number
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;
   --  The node's first cluster, as its entry gives it; 0 for an empty
   --  file, and for the root of FAT12 and FAT16

   overriding function Root (Tree : Fat_Tree) return Valid_Node_Id
   is (Root_Node);

   overriding function Is_Directory
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Boolean
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   overriding function Name
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   overriding function Path
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   overriding function Child_Count
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id)
      return Natural
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory);

   overriding function Child
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory)
     and then Index <= Tree.Child_Count (Directory);

   overriding function Find
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
     with Pre => Tree.Is_Loaded and then Directory <= Tree.Last_Node
     and then Tree.Is_Directory (Directory);

   overriding function Created
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Read_Only_Trees.Time
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   overriding function Modified
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Read_Only_Trees.Time
     with Pre => Tree.Is_Loaded and then Node <= Tree.Last_Node;

   overriding function Size
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return Size_Type
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);

   overriding function Readable
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return Boolean
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);

   overriding function Unreadable_Reason
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return String
     with Pre => Tree.Is_Loaded and then File <= Tree.Last_Node
     and then not Tree.Is_Directory (File);
   --  "" if File is Readable

   overriding function New_Reader
     (Tree : in out Fat_Tree)
      return not null File_Reader_Access;
   --  A Fat_Reader of Tree, closed

   type Fat_Reader (Tree : not null access Fat_Tree'Class) is
     new Read_Only_Trees.File_Reader with private;

   overriding procedure Open
     (Reader : in out Fat_Reader;
      File   : Valid_Node_Id)
     with Pre => Reader.Tree.Is_Loaded
     and then File <= Reader.Tree.Last_Node
     and then not Reader.Tree.Is_Directory (File);
   --  Raises Unreadable_File if File isn't Readable.

   overriding function Is_Open (Reader : Fat_Reader) return Boolean;

   overriding function Size (Reader : Fat_Reader) return Size_Type
     with Pre => Reader.Is_Open;

   overriding function Position (Reader : Fat_Reader) return Size_Type
     with Pre => Reader.Is_Open;

   overriding procedure Read
     (Reader : in out Fat_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
     with Pre => Reader.Is_Open;

   overriding procedure Seek
     (Reader : in out Fat_Reader;
      To     : Size_Type)
     with Pre => Reader.Is_Open and then To <= Reader.Size;

   overriding procedure Close (Reader : in out Fat_Reader)
     with Post => not Reader.Is_Open;

   --  For tests

   function Run_Count (Reader : Fat_Reader) return Natural
     with Pre => Reader.Is_Open;
   --  How many runs of contiguous clusters the open file has

private

   type Byte_Count is range 0 .. 2 ** 62 - 1;

   type Byte_Buffer is
     access Ada.Streams.Stream_Element_Array;

   type Cluster_Map is array (Cluster_Number range <>) of Boolean
     with Pack;

   type Map_Access is access Cluster_Map;

   --  Where a volume's parts are, from its boot sector, in bytes from the
   --  volume's start

   type Layout_Record is record
      Kind          : Fat_Type := Fat_12;
      Sector_Size   : Byte_Count := 512;
      Cluster_Size  : Byte_Count := 512;
      Fat_Offset    : Byte_Count := 0;
      Fat_Size      : Byte_Count := 0;
      Root_Offset   : Byte_Count := 0;   --  FAT12 and FAT16
      Root_Size     : Byte_Count := 0;   --  FAT12 and FAT16
      Root_Cluster  : Cluster_Number := 0;   --  FAT32
      Data_Offset   : Byte_Count := 0;
      Cluster_Count : Cluster_Number := 0;
      Boot_Label    : String (1 .. 11) := [others => ' '];
   end record;

   --  A volume of a source, as Load and Fat_Trees.Volumes read it, with a
   --  window on its FAT so that a walk along a chain reads each part of
   --  the FAT once

   type Volume_Record is record
      Source       : Source_Access;
      Block_Size   : Byte_Count := 512;
      Base         : Byte_Count := 0;   --  The volume's start in Source
      Size         : Byte_Count := 0;
      Layout       : Layout_Record;
      Scratch       : Byte_Buffer;   --  Largest_Read bytes, for Read_Bytes
      Entries       : Byte_Buffer;   --  Directory entries, as they are read
      Window        : Byte_Buffer;   --  Part of the FAT
      Window_Start  : Byte_Count := 0;   --  From the FAT's start
      Window_Length : Byte_Count := 0;   --  0 when it holds nothing
   end record;

   type Tree_Control (Tree : not null access Fat_Tree) is
     new Ada.Finalization.Limited_Controlled with null record;
   --  Frees the tree's buffers when it goes

   overriding procedure Finalize (Control : in out Tree_Control);

   Most_Label : constant := 33;   --  Eleven characters of three bytes

   package Name_Vectors is
     new Ada.Containers.Indefinite_Vectors (Valid_Node_Id, String);

   type Node_Record is record
      Parent      : Node_Id := No_Node;
      Directory   : Boolean := False;
      Created     : Read_Only_Trees.Time := 0;
      Modified    : Read_Only_Trees.Time := 0;
      First_Child : Node_Id := No_Node;
      Child_Count : Natural := 0;
      Size        : Size_Type := 0;
      Cluster     : Cluster_Number := 0;
      Readable    : Boolean := True;
   end record;

   package Node_Vectors is
     new Ada.Containers.Vectors (Valid_Node_Id, Node_Record);

   type Generation_Type is mod 2 ** 32;

   type Fat_Tree is new Read_Only_Trees.Tree with record
      Control      : Tree_Control (Fat_Tree'Unchecked_Access);
      Loaded       : Boolean := False;
      Generation   : Generation_Type := 0;   --  Changed by Load and Clear
      Volume       : Volume_Record;
      Label        : String (1 .. Most_Label) := [others => ' '];
      Label_Length : Natural := 0;
      Nodes        : Node_Vectors.Vector;
      Local_Time   : Local_Time_Function;   --  Load's, while it reads
      Names      : Name_Vectors.Vector;   --  Each node's name
      Reasons    : Name_Vectors.Vector;   --  Unreadable_Reason, or ""
   end record;

   type Run is record
      Cluster : Cluster_Number;   --  The run's first cluster
      Start   : Size_Type;        --  Its first byte in the file
   end record;
   --  A run lasts until the next one's Start, or the file's end

   package Run_Vectors is
     new Ada.Containers.Vectors (Positive, Run);

   type Fat_Reader (Tree : not null access Fat_Tree'Class) is
     new Read_Only_Trees.File_Reader with record
      Opened     : Boolean := False;
      Generation : Generation_Type := 0;
      Size       : Size_Type := 0;
      Position   : Size_Type := 0;
      Current    : Positive := 1;   --  The run that holds Position
      Runs       : Run_Vectors.Vector;
   end record;

end Fat_Trees;
