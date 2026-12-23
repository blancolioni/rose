with Ada.Unchecked_Deallocation;

with Read_Only_Trees.Code_Page_437;

package body Fat_Trees.Layouts is

   use Ada.Streams;

   Window_Size : constant := 16_384;
   --  Bytes of the FAT that a volume keeps, so a walk along a chain reads
   --  each part of the FAT once rather than once an entry

   Entries_Size : constant := 32_768;
   --  Bytes of a directory read at a time

   procedure Free is
     new Ada.Unchecked_Deallocation (Stream_Element_Array, Byte_Buffer);

   function Image (Value : Byte_Count) return String;

   procedure Parse
     (Boot        : Stream_Element_Array;
      Volume_Size : Byte_Count;
      Layout      : out Layout_Record);
   --  Check the boot sector Boot and find the volume's parts in it

   function Fat_Byte
     (Volume : in out Volume_Record;
      Offset : Byte_Count)
      return Byte_Count;
   --  The byte at Offset in the volume's FAT, through its window

   ------------------
   -- Close_Volume --
   ------------------

   procedure Close_Volume (Volume : in out Volume_Record) is
   begin
      if Volume.Scratch /= null then
         Free (Volume.Scratch);
      end if;
      if Volume.Entries /= null then
         Free (Volume.Entries);
      end if;
      if Volume.Window /= null then
         Free (Volume.Window);
      end if;
      Volume.Source := null;
      Volume.Window_Length := 0;
   end Close_Volume;

   --------------------
   -- Cluster_Offset --
   --------------------

   function Cluster_Offset
     (Volume  : Volume_Record;
      Cluster : Cluster_Number)
      return Byte_Count
   is (Volume.Layout.Data_Offset
       + Byte_Count (Cluster - 2) * Volume.Layout.Cluster_Size);

   --------------
   -- Fat_Byte --
   --------------

   function Fat_Byte
     (Volume : in out Volume_Record;
      Offset : Byte_Count)
      return Byte_Count
   is
   begin
      if Offset < Volume.Window_Start
        or else Offset >= Volume.Window_Start + Volume.Window_Length
      then
         Volume.Window_Start := Offset - Offset mod Window_Size;
         Volume.Window_Length :=
           Byte_Count'Min
             (Window_Size, Volume.Layout.Fat_Size - Volume.Window_Start);
         Read_Bytes
           (Volume, Volume.Layout.Fat_Offset + Volume.Window_Start,
            Volume.Window
              (0 .. Stream_Element_Offset (Volume.Window_Length) - 1));
      end if;
      return Byte_Count
        (Volume.Window
           (Stream_Element_Offset (Offset - Volume.Window_Start)));
   end Fat_Byte;

   ------------
   -- Follow --
   ------------

   procedure Follow
     (Volume  : in out Volume_Record;
      Cluster : Cluster_Number;
      Link    :    out Link_Kind;
      Next    :    out Cluster_Number)
   is
      Index : constant Byte_Count := Byte_Count (Cluster);
      Value : Byte_Count;
      Bad   : Byte_Count;
      Last  : Byte_Count;
   begin
      case Volume.Layout.Kind is
         when Fat_12 =>
            Value := Fat_Byte (Volume, Index + Index / 2)
              + 256 * Fat_Byte (Volume, Index + Index / 2 + 1);
            Value :=
              (if Index mod 2 = 1 then Value / 16 else Value mod 4096);
            Bad := 16#FF7#;
            Last := 16#FF8#;
         when Fat_16 =>
            Value := Fat_Byte (Volume, 2 * Index)
              + 256 * Fat_Byte (Volume, 2 * Index + 1);
            Bad := 16#FFF7#;
            Last := 16#FFF8#;
         when Fat_32 =>
            Value := (Fat_Byte (Volume, 4 * Index)
                      + 256 * Fat_Byte (Volume, 4 * Index + 1)
                      + 65_536 * Fat_Byte (Volume, 4 * Index + 2)
                      + 16_777_216 * Fat_Byte (Volume, 4 * Index + 3))
              mod 2 ** 28;
            Bad := 16#0FFF_FFF7#;
            Last := 16#0FFF_FFF8#;
      end case;

      Next := 0;
      if Value = 0 then
         Link := Free_Cluster;
      elsif Value = Bad then
         Link := Bad_Cluster;
      elsif Value >= Last then
         Link := Last_Cluster;
      elsif Valid_Cluster (Volume, Cluster_Number (Value)) then
         Link := Next_Cluster;
         Next := Cluster_Number (Value);
      else
         Link := Out_Of_Range;
      end if;
   end Follow;

   -----------
   -- Image --
   -----------

   function Image (Value : Byte_Count) return String is
      Text : constant String := Byte_Count'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ----------------
   -- Label_Text --
   ----------------

   function Label_Text (Raw : Stream_Element_Array) return String is
      Text : String (1 .. Raw'Length);
      Last : Natural := 0;
   begin
      for Index in Text'Range loop
         Text (Index) :=
           Character'Val (Raw (Raw'First + Stream_Element_Offset (Index) - 1));
         if Text (Index) /= ' ' then
            Last := Index;
         end if;
      end loop;
      return Read_Only_Trees.Code_Page_437.To_UTF_8 (Text (1 .. Last));
   end Label_Text;

   ------------------
   -- Link_Problem --
   ------------------

   function Link_Problem (Link : Link_Kind) return String is
   begin
      case Link is
         when Next_Cluster =>
            return "goes on";
         when Last_Cluster =>
            return "ends early";
         when Free_Cluster =>
            return "has a free cluster";
         when Bad_Cluster =>
            return "has a cluster marked bad";
         when Out_Of_Range =>
            return "leaves the volume";
      end case;
   end Link_Problem;

   ----------------------------
   -- Looks_Like_Boot_Sector --
   ----------------------------

   function Looks_Like_Boot_Sector
     (Sector : Stream_Element_Array)
      return Boolean
   is
      Jump              : constant Byte_Count := Get_8 (Sector, 0);
      Bytes_Per_Sector  : constant Byte_Count := Get_16 (Sector, 11);
      Sectors_Per_Group : constant Byte_Count := Get_8 (Sector, 13);
   begin
      return (Jump = 16#EB# or else Jump = 16#E9#)
        and then (Bytes_Per_Sector = 512 or else Bytes_Per_Sector = 1024
                  or else Bytes_Per_Sector = 2048
                  or else Bytes_Per_Sector = 4096)
        and then Sectors_Per_Group in 1 | 2 | 4 | 8 | 16 | 32 | 64 | 128
        and then Get_16 (Sector, 14) > 0
        and then Get_8 (Sector, 16) > 0;
   end Looks_Like_Boot_Sector;

   -----------------
   -- Open_Volume --
   -----------------

   procedure Open_Volume
     (Volume : in out Volume_Record;
      Source : not null Source_Access;
      First  : Block_Address;
      Count  : Block_Address)
   is
      Block : constant Byte_Count := Byte_Count (Source.Block_Size);
      Boot  : Stream_Element_Array (0 .. 511);
   begin
      Close_Volume (Volume);

      if Block < 512 or else Block > Largest_Read then
         raise Not_A_Tree with
           "the disk's blocks are of " & Image (Block) & " bytes";
      elsif First > Source.Block_Count
        or else Count > Source.Block_Count - First
      then
         raise Not_A_Tree with "the volume runs past the end of the disk";
      elsif Byte_Count (Count) * Block < 512 then
         raise Not_A_Tree with "the volume is too small for a boot sector";
      end if;

      Volume.Source := Source;
      Volume.Block_Size := Block;
      Volume.Base := Byte_Count (First) * Block;
      Volume.Size := Byte_Count (Count) * Block;
      Volume.Scratch := new Stream_Element_Array (0 .. Largest_Read - 1);
      Volume.Entries := new Stream_Element_Array (0 .. Entries_Size - 1);
      Volume.Window := new Stream_Element_Array (0 .. Window_Size - 1);
      Volume.Window_Start := 0;
      Volume.Window_Length := 0;

      Read_Bytes (Volume, 0, Boot);
      Parse (Boot, Volume.Size, Volume.Layout);

   exception
      when others =>
         Close_Volume (Volume);
         raise;
   end Open_Volume;

   -----------
   -- Parse --
   -----------

   procedure Parse
     (Boot        : Stream_Element_Array;
      Volume_Size : Byte_Count;
      Layout      : out Layout_Record)
   is
      Sector_Size  : constant Byte_Count := Get_16 (Boot, 11);
      Per_Cluster  : constant Byte_Count := Get_8 (Boot, 13);
      Reserved     : constant Byte_Count := Get_16 (Boot, 14);
      Fat_Count    : constant Byte_Count := Get_8 (Boot, 16);
      Root_Entries : constant Byte_Count := Get_16 (Boot, 17);
      Total_16     : constant Byte_Count := Get_16 (Boot, 19);
      Fat_Size_16  : constant Byte_Count := Get_16 (Boot, 22);
      Total_32     : constant Byte_Count := Get_32 (Boot, 32);
      Fat_Size_32  : constant Byte_Count := Get_32 (Boot, 36);
      Total        : constant Byte_Count :=
        (if Total_16 /= 0 then Total_16 else Total_32);
      Fat_Sectors  : constant Byte_Count :=
        (if Fat_Size_16 /= 0 then Fat_Size_16 else Fat_Size_32);
      Root_Sectors : constant Byte_Count :=
        (Root_Entries * 32 + Sector_Size - 1) / Sector_Size;
      Meta         : constant Byte_Count :=
        Reserved + Fat_Count * Fat_Sectors + Root_Sectors;
      Clusters     : Byte_Count;
      Entry_Bits   : Byte_Count;
      Active       : Byte_Count := 0;

      procedure Fail (Message : String)
        with No_Return;

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         raise Not_A_Tree with Message;
      end Fail;

   begin
      if not Looks_Like_Boot_Sector (Boot) then
         Fail ("its first sector isn't a FAT boot sector");
      elsif Total = 0 then
         Fail ("the boot sector gives the volume no sectors");
      elsif Fat_Sectors = 0 then
         Fail ("the boot sector gives the FAT no sectors");
      elsif Meta >= Total then
         Fail ("the boot sector leaves no sectors for data");
      elsif Total * Sector_Size > Volume_Size then
         Fail ("the boot sector gives" & Byte_Count'Image (Total)
               & " sectors of" & Byte_Count'Image (Sector_Size)
               & " bytes, more than the volume's"
               & Byte_Count'Image (Volume_Size) & " bytes");
      end if;

      Clusters := (Total - Meta) / Per_Cluster;

      Layout.Kind :=
        (if Clusters < 4085 then Fat_12
         elsif Clusters < 65525 then Fat_16
         else Fat_32);

      if Clusters = 0 then
         Fail ("the boot sector leaves no clusters for data");
      elsif Clusters > 16#0FFF_FFF5# then
         Fail ("the boot sector gives more clusters than FAT32 has");
      elsif Layout.Kind = Fat_32
        and then (Root_Entries /= 0 or else Fat_Size_16 /= 0)
      then
         Fail ("the boot sector has FAT32's count of clusters,"
               & Byte_Count'Image (Clusters)
               & ", but the root directory of FAT12 or FAT16");
      elsif Layout.Kind /= Fat_32 and then Root_Entries = 0 then
         Fail ("the boot sector has the count of clusters of "
               & (if Layout.Kind = Fat_12 then "FAT12" else "FAT16")
               & "," & Byte_Count'Image (Clusters)
               & ", but no root directory");
      end if;

      Entry_Bits :=
        (case Layout.Kind is
            when Fat_12 => 12, when Fat_16 => 16, when Fat_32 => 32);
      if ((Clusters + 2) * Entry_Bits + 7) / 8
        > Fat_Sectors * Sector_Size
      then
         Fail ("the boot sector's FAT is too small for its"
               & Byte_Count'Image (Clusters) & " clusters");
      end if;

      if Layout.Kind = Fat_32 then
         declare
            Flags : constant Byte_Count := Get_16 (Boot, 40);
         begin
            if Flags / 128 mod 2 = 1 then
               Active := Flags mod 16;
               if Active >= Fat_Count then
                  Fail ("the boot sector's active FAT," & Active'Image
                        & ", isn't one of its" & Fat_Count'Image);
               end if;
            end if;
         end;
         Layout.Root_Cluster := Cluster_Number (Get_32 (Boot, 44));
         if Layout.Root_Cluster < 2
           or else Byte_Count (Layout.Root_Cluster) > Clusters + 1
         then
            Fail ("the boot sector's root directory cluster,"
                  & Layout.Root_Cluster'Image & ", is out of range");
         end if;
      else
         Layout.Root_Cluster := 0;
      end if;

      Layout.Sector_Size := Sector_Size;
      Layout.Cluster_Size := Sector_Size * Per_Cluster;
      Layout.Fat_Offset := (Reserved + Active * Fat_Sectors) * Sector_Size;
      Layout.Fat_Size := Fat_Sectors * Sector_Size;
      Layout.Root_Offset :=
        (Reserved + Fat_Count * Fat_Sectors) * Sector_Size;
      Layout.Root_Size := Root_Entries * Entry_Size;
      Layout.Data_Offset := Meta * Sector_Size;
      Layout.Cluster_Count := Cluster_Number (Clusters);

      declare
         Signature : constant Stream_Element_Offset :=
           (if Layout.Kind = Fat_32 then 66 else 38);
      begin
         Layout.Boot_Label := [others => ' '];
         if Boot (Signature) = 16#29# then
            for Index in Layout.Boot_Label'Range loop
               Layout.Boot_Label (Index) :=
                 Character'Val
                   (Boot (Signature + 4 + Stream_Element_Offset (Index)));
            end loop;
         end if;
      end;
   end Parse;

   ----------------
   -- Read_Bytes --
   ----------------

   procedure Read_Bytes
     (Volume : in out Volume_Record;
      Offset : Byte_Count;
      Buffer :    out Stream_Element_Array)
   is
      Block      : constant Byte_Count := Volume.Block_Size;
      Most       : constant Byte_Count := Largest_Read / Block;
      Next       : Stream_Element_Offset := Buffer'First;
      Position   : Byte_Count := Volume.Base + Offset;
   begin
      if Offset + Buffer'Length > Volume.Size then
         raise Constraint_Error with "a read past the volume's end";
      end if;

      while Next <= Buffer'Last loop
         declare
            Left  : constant Byte_Count := Byte_Count (Buffer'Last - Next + 1);
            Start : constant Block_Address := Block_Address (Position / Block);
            Skip  : constant Byte_Count := Position mod Block;
         begin
            if Skip = 0 and then Left >= Block then
               declare
                  Blocks : constant Byte_Count :=
                    Byte_Count'Min (Left / Block, Most);
                  Length : constant Stream_Element_Offset :=
                    Stream_Element_Offset (Blocks * Block);
               begin
                  Volume.Source.Read
                    (Start, Positive (Blocks),
                     Buffer (Next .. Next + Length - 1));
                  Next := Next + Length;
                  Position := Position + Byte_Count (Length);
               end;
            else
               declare
                  Blocks : constant Byte_Count :=
                    Byte_Count'Min ((Skip + Left + Block - 1) / Block, Most);
                  Taken  : constant Byte_Count :=
                    Byte_Count'Min (Blocks * Block - Skip, Left);
               begin
                  Volume.Source.Read
                    (Start, Positive (Blocks),
                     Volume.Scratch
                       (0 .. Stream_Element_Offset (Blocks * Block) - 1));
                  Buffer (Next .. Next + Stream_Element_Offset (Taken) - 1) :=
                    Volume.Scratch
                      (Stream_Element_Offset (Skip)
                       .. Stream_Element_Offset (Skip + Taken) - 1);
                  Next := Next + Stream_Element_Offset (Taken);
                  Position := Position + Taken;
               end;
            end if;
         end;
      end loop;
   end Read_Bytes;

   ----------------
   -- Root_Label --
   ----------------

   function Root_Label (Volume : in out Volume_Record) return String is
      Found  : Boolean := False;
      Raw    : Stream_Element_Array (0 .. 10);

      procedure Visit
        (Entries : Stream_Element_Array;
         Done    : out Boolean);

      procedure Claim
        (Cluster : Cluster_Number;
         Fresh   : out Boolean);

      -----------
      -- Claim --
      -----------

      procedure Claim
        (Cluster : Cluster_Number;
         Fresh   : out Boolean)
      is
         pragma Unreferenced (Cluster);
      begin
         Fresh := True;
      end Claim;

      -----------
      -- Visit --
      -----------

      procedure Visit
        (Entries : Stream_Element_Array;
         Done    : out Boolean)
      is
         Start : Stream_Element_Offset := Entries'First;
      begin
         Done := False;
         while Start <= Entries'Last loop
            declare
               First      : constant Stream_Element := Entries (Start);
               Attributes : constant Stream_Element := Entries (Start + 11);
            begin
               if First = 0 then
                  Done := True;
                  return;
               elsif First /= 16#E5#
                 and then (Attributes and 16#3F#) /= 16#0F#
                 and then (Attributes and 16#08#) /= 0
                 and then Label_Text (Entries (Start .. Start + 10)) /= ""
               then
                  Raw := Entries (Start .. Start + 10);
                  Found := True;
                  Done := True;
                  return;
               end if;
            end;
            Start := Start + Entry_Size;
         end loop;
      end Visit;

      procedure Walk is new Walk_Directory (Visit, Claim);

   begin
      begin
         Walk (Volume, Volume.Layout.Root_Cluster);
      exception
         when Chain_Error =>
            null;
      end;

      if Found then
         return Label_Text (Raw);
      else
         declare
            Boot : Stream_Element_Array (0 .. 10);
         begin
            for Index in Boot'Range loop
               Boot (Index) :=
                 Character'Pos
                   (Volume.Layout.Boot_Label (Natural (Index) + 1));
            end loop;
            return Label_Text (Boot);
         end;
      end if;
   end Root_Label;

   ----------------
   -- Short_Name --
   ----------------

   function Short_Name
     (Raw        : Stream_Element_Array;
      Case_Flags : Stream_Element)
      return String
   is
      Text      : String (1 .. 11);
      Base_Last : Natural := 8;
      Last      : Natural := 11;

      function Lower (Text : String; Flag : Stream_Element) return String;

      -----------
      -- Lower --
      -----------

      function Lower (Text : String; Flag : Stream_Element) return String is
         Result : String := Text;
      begin
         if (Case_Flags and Flag) /= 0 then
            for Char of Result loop
               if Char in 'A' .. 'Z' then
                  Char := Character'Val (Character'Pos (Char) + 32);
               end if;
            end loop;
         end if;
         return Result;
      end Lower;

   begin
      for Index in Text'Range loop
         Text (Index) :=
           Character'Val (Raw (Raw'First + Stream_Element_Offset (Index) - 1));
      end loop;
      if Text (1) = Character'Val (16#05#) then
         Text (1) := Character'Val (16#E5#);
      end if;

      while Base_Last > 0 and then Text (Base_Last) = ' ' loop
         Base_Last := Base_Last - 1;
      end loop;
      while Last > 8 and then Text (Last) = ' ' loop
         Last := Last - 1;
      end loop;

      return Read_Only_Trees.Code_Page_437.To_UTF_8
        (Lower (Text (1 .. Base_Last), 16#08#)
         & (if Last > 8 then "." & Lower (Text (9 .. Last), 16#10#)
            else ""));
   end Short_Name;

   --------------------
   -- Walk_Directory --
   --------------------

   procedure Walk_Directory
     (Volume  : in out Volume_Record;
      Cluster : Cluster_Number)
   is
      procedure Extent
        (Offset : Byte_Count;
         Length : Byte_Count;
         Done   : out Boolean);
      --  Visit the entries in Length bytes from Offset

      ------------
      -- Extent --
      ------------

      procedure Extent
        (Offset : Byte_Count;
         Length : Byte_Count;
         Done   : out Boolean)
      is
         Position : Byte_Count := 0;
      begin
         Done := False;
         while not Done and then Position < Length loop
            declare
               Count : constant Stream_Element_Offset :=
                 Stream_Element_Offset
                   (Byte_Count'Min (Entries_Size, Length - Position));
            begin
               Read_Bytes
                 (Volume, Offset + Position, Volume.Entries (0 .. Count - 1));
               Visit (Volume.Entries (0 .. Count - 1), Done);
               Position := Position + Byte_Count (Count);
            end;
         end loop;
      end Extent;

      Current : Cluster_Number := Cluster;
      Total   : Byte_Count := 0;
      Done    : Boolean;
      Ended   : Boolean := False;
      Link    : Link_Kind;
      Next    : Cluster_Number;
      Fresh   : Boolean;

   begin
      if Cluster = 0 then
         Extent (Volume.Layout.Root_Offset, Volume.Layout.Root_Size, Done);
         return;
      end if;

      loop
         if not Valid_Cluster (Volume, Current) then
            raise Chain_Error with
              "its cluster," & Current'Image & ", is out of range";
         end if;

         Claim (Current, Fresh);
         if not Fresh then
            raise Chain_Error with
              "its cluster chain loops, or meets another directory's or"
              & " file's at cluster" & Current'Image;
         end if;

         Total := Total + Volume.Layout.Cluster_Size;
         if Total > Most_Directory_Size then
            raise Chain_Error with
              "its chain is longer than a directory can be";
         end if;

         --  The entries end at the first that is free, but the chain is
         --  followed to its end, so that a loop or a cluster in use
         --  after them is found too

         if not Ended then
            Extent (Cluster_Offset (Volume, Current),
                    Volume.Layout.Cluster_Size, Ended);
         end if;

         Follow (Volume, Current, Link, Next);
         case Link is
            when Next_Cluster =>
               Current := Next;
            when Last_Cluster =>
               exit;
            when Free_Cluster | Bad_Cluster | Out_Of_Range =>
               raise Chain_Error with
                 "its cluster chain " & Link_Problem (Link)
                 & " after cluster" & Current'Image;
         end case;
      end loop;
   end Walk_Directory;

end Fat_Trees.Layouts;
