--  Fat_Trees.Layouts: what Load and Fat_Trees.Volumes share. A volume's
--  boot sector, its FAT and its directories' entries, read in bytes from
--  the volume's start (Microsoft's FAT specification, "fatgen103").

private package Fat_Trees.Layouts is

   use type Ada.Streams.Stream_Element_Offset;

   Entry_Size : constant := 32;

   Most_Directory_Size : constant := 65_536 * Entry_Size;
   --  FAT allows a directory 65,536 entries

   Chain_Error : exception;
   --  Walk_Directory: the directory's clusters can't be read, for the
   --  reason that the message gives, as a phrase that starts "its"

   procedure Open_Volume
     (Volume : in out Volume_Record;
      Source : not null Source_Access;
      First  : Block_Address;
      Count  : Block_Address);
   --  Read and check the boot sector of the volume in Count blocks of
   --  Source from First. Raises Not_A_Tree, with a phrase that says why,
   --  if it isn't a FAT boot sector, contradicts itself, or describes a
   --  file system larger than the volume. Volume's buffers are made here,
   --  and freed by Close_Volume, which Open_Volume calls when it raises.

   procedure Close_Volume (Volume : in out Volume_Record);

   function Looks_Like_Boot_Sector
     (Sector : Ada.Streams.Stream_Element_Array)
      return Boolean
     with Pre => Sector'Length >= 512;
   --  Whether Sector starts as a FAT boot sector does, with a jump and a
   --  BIOS parameter block, without checking it further

   procedure Read_Bytes
     (Volume : in out Volume_Record;
      Offset : Byte_Count;
      Buffer :    out Ada.Streams.Stream_Element_Array);
   --  Read Buffer'Length bytes from Offset in the volume; they must be in
   --  it

   function Valid_Cluster
     (Volume  : Volume_Record;
      Cluster : Cluster_Number)
      return Boolean
   is (Cluster >= 2 and then Cluster <= Volume.Layout.Cluster_Count + 1);

   function Cluster_Offset
     (Volume  : Volume_Record;
      Cluster : Cluster_Number)
      return Byte_Count
     with Pre => Valid_Cluster (Volume, Cluster);

   type Link_Kind is (Next_Cluster, Last_Cluster, Free_Cluster, Bad_Cluster,
                      Out_Of_Range);

   procedure Follow
     (Volume  : in out Volume_Record;
      Cluster : Cluster_Number;
      Link    :    out Link_Kind;
      Next    :    out Cluster_Number)
     with Pre => Valid_Cluster (Volume, Cluster);
   --  What Cluster's FAT entry says comes after it; Next is the next
   --  cluster if Link is Next_Cluster

   function Link_Problem (Link : Link_Kind) return String;
   --  A phrase for a chain that has Link where it should go on: "ends
   --  early", "has a free cluster", and so on

   generic
      with procedure Visit
        (Entries : Ada.Streams.Stream_Element_Array;
         Done    : out Boolean);
      --  Entries is a whole number of directory entries, in order;
      --  Done stops the walk

      with procedure Claim
        (Cluster : Cluster_Number;
         Fresh   : out Boolean);
      --  Called for each of the directory's clusters, before it is read;
      --  Fresh is False if the cluster is already in use
   procedure Walk_Directory
     (Volume  : in out Volume_Record;
      Cluster : Cluster_Number);
   --  Visit the entries of the directory whose first cluster is Cluster,
   --  or of FAT12's or FAT16's root if Cluster is 0, until Visit says
   --  Done or the directory ends, then follow the rest of its chain,
   --  claiming each cluster, without reading it. Raises Chain_Error if
   --  the chain loops, meets a cluster in use, leaves the volume, or is
   --  longer than a directory can be.

   function Root_Label (Volume : in out Volume_Record) return String;
   --  The label from the root directory's volume label entry, or from
   --  the boot sector, as Fat_Tree.Label gives it. A root directory that
   --  can't be read gives the boot sector's.

   function Short_Name
     (Raw        : Ada.Streams.Stream_Element_Array;
      Case_Flags : Ada.Streams.Stream_Element)
      return String
     with Pre => Raw'Length = 11;
   --  An entry's 8.3 name in UTF-8, "BASE.EXT", or "BASE" with no
   --  extension: a leading 16#05# is 16#E5#, trailing spaces are dropped,
   --  and the NT case flags make the base (16#08#) or the extension
   --  (16#10#) lower case

   function Label_Text (Raw : Ada.Streams.Stream_Element_Array) return String
     with Pre => Raw'Length = 11;
   --  Eleven bytes of a label, without trailing spaces, in UTF-8

   function Get_8
     (Data   : Ada.Streams.Stream_Element_Array;
      Offset : Ada.Streams.Stream_Element_Offset)
      return Byte_Count
   is (Byte_Count (Data (Data'First + Offset)));

   function Get_16
     (Data   : Ada.Streams.Stream_Element_Array;
      Offset : Ada.Streams.Stream_Element_Offset)
      return Byte_Count
   is (Get_8 (Data, Offset) + 256 * Get_8 (Data, Offset + 1));

   function Get_32
     (Data   : Ada.Streams.Stream_Element_Array;
      Offset : Ada.Streams.Stream_Element_Offset)
      return Byte_Count
   is (Get_16 (Data, Offset) + 65_536 * Get_16 (Data, Offset + 2));
   --  Little-endian numbers at Offset from Data'First

end Fat_Trees.Layouts;
