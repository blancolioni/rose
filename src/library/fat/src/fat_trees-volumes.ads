--  Fat_Trees.Volumes: the file systems on a disk, such as a USB stick,
--  as media lists them in //media (ADR 0078, sections 3 and 5).
--
--  Scan reads the disk's first block. A disk whose first block is a FAT
--  boot sector is a "superfloppy", with one volume, the whole disk.
--  Otherwise, a disk with an MBR has a volume for each primary partition
--  that isn't empty, in the order of the table. A partition of a FAT type
--  (01, 04, 06, 0B, 0C or 0E) is a FAT volume if its boot sector is
--  sound; every other volume says why it isn't one:
--
--  * an extended partition (05, 0F or 85), which isn't read yet;
--  * a disk with GPT, whose MBR is a protective one (a partition of type
--    EE), given as one volume, since GPT isn't read yet;
--  * a partition of a type that isn't FAT's;
--  * a FAT partition whose boot sector isn't FAT's, contradicts itself,
--    or runs past its partition, or a partition that runs past the disk.
--
--  A disk with neither, or with an MBR with no partitions, has one volume,
--  which says so. So every disk has at least one volume, which media
--  names even when it can't be read (ADR 0078, section 3).
--
--  A FAT volume has a label, which Scan reads as Fat_Tree.Label does,
--  from its root directory's volume label entry and its boot sector. It
--  doesn't read the rest of the tree, so Load may still refuse a FAT
--  volume, for the reasons that Fat_Trees gives.

package Fat_Trees.Volumes is

   type Volume_Kind is
     (Fat_Volume,           --  Load can read it as a tree
      Extended_Partition,
      Gpt_Disk,
      Other_Partition,      --  Of a type that isn't FAT's
      No_File_System,       --  No boot sector and no partition table
      Damaged_Volume);      --  A FAT partition or superfloppy, unsound

   Most_Volumes : constant := 4;

   type Volume_List is private;

   procedure Scan
     (Source : not null Source_Access;
      List   :    out Volume_List);
   --  Read Source's partition table and boot sectors. An exception from
   --  Source goes through.

   function Count (List : Volume_List) return Natural
     with Post => Count'Result in 1 .. Most_Volumes;

   function Kind
     (List  : Volume_List;
      Index : Positive)
      return Volume_Kind
     with Pre => Index <= Count (List);

   function Partition
     (List  : Volume_List;
      Index : Positive)
      return Natural
     with Pre => Index <= Count (List);
   --  The volume's entry in the MBR, from 1 to 4, or 0 for a whole disk

   function Partition_Type
     (List  : Volume_List;
      Index : Positive)
      return Natural
     with Pre => Index <= Count (List);
   --  The MBR's type byte for the volume, or 0 for a whole disk

   function First_Block
     (List  : Volume_List;
      Index : Positive)
      return Block_Address
     with Pre => Index <= Count (List);

   function Block_Count
     (List  : Volume_List;
      Index : Positive)
      return Block_Address
     with Pre => Index <= Count (List);
   --  Where the volume is, in the source's blocks, for Load

   function Label
     (List  : Volume_List;
      Index : Positive)
      return String
     with Pre => Index <= Count (List)
     and then Kind (List, Index) = Fat_Volume;
   --  As Fat_Tree.Label gives it

   function Reason
     (List  : Volume_List;
      Index : Positive)
      return String
     with Pre => Index <= Count (List)
     and then Kind (List, Index) /= Fat_Volume;
   --  Why the volume isn't FAT, as a phrase: "the partition table has no
   --  partitions", "partition 2 is an extended partition (type 0F)"

private

   Most_Reason : constant := 200;

   type Volume_Info is record
      Kind           : Volume_Kind := No_File_System;
      Partition      : Natural := 0;
      Partition_Type : Natural := 0;
      First          : Block_Address := 0;
      Count          : Block_Address := 0;
      Label          : String (1 .. Most_Label) := [others => ' '];
      Label_Length   : Natural := 0;
      Reason         : String (1 .. Most_Reason) := [others => ' '];
      Reason_Length  : Natural := 0;
   end record;

   type Volume_Array is array (1 .. Most_Volumes) of Volume_Info;

   type Volume_List is record
      Count   : Natural := 0;
      Volumes : Volume_Array;
   end record;

end Fat_Trees.Volumes;
