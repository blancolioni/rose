--  fat_tree: Fat_Trees on the host, for scripts/test-fat (#2035).
--
--  Each command reads IMAGE, a disk image, in blocks of 512 bytes, or of
--  SIZE bytes with --block-size SIZE before it. With --offset SECONDS
--  before it, as well or instead, a volume's times are read as local
--  times in a zone SECONDS east of UTC, rather than as UTC (#2160).
--
--    fat_tree IMAGE volumes
--       Print the volumes that Fat_Trees.Volumes finds, a line each: its
--       index, kind, partition, type in hexadecimal, first block and
--       count of blocks, and its label in quotation marks or the reason
--       it isn't FAT, separated by tabs.
--
--    fat_tree IMAGE VOLUME list [LIMIT]
--       Load volume VOLUME, by its index, with a node limit of LIMIT, and
--       print "type", "label" and "cluster" lines, then its tree, depth
--       first in each directory's order, a line a node: "d" or "f", the
--       path, the size, the creation and modification times in
--       nanoseconds, and "ok" or why the file can't be read, separated by
--       tabs. The root's line has the path "/". Every node is found again
--       by name with Find.
--
--    fat_tree IMAGE VOLUME cat PATH OUTPUT
--       Write the file at PATH to OUTPUT.
--
--    fat_tree IMAGE VOLUME seek PATH OUTPUT OFFSET...
--       Open the file at PATH, print "runs N", the runs of clusters that
--       the reader found, then seek to each OFFSET, read up to 4,096
--       bytes from there, and write them all to OUTPUT, in that order.
--
--    fat_tree IMAGE VOLUME changed PATH
--       Open the file at PATH, load the volume again, and print what the
--       old reader's Read and Seek raise, then read the file with a
--       reader opened on the new tree.
--
--  When Load refuses the volume it prints "NOT_A_TREE: " and the
--  message; when a file can't be read, "UNREADABLE_FILE: " or
--  "DAMAGED_FILE: " and the message. Either way it exits with status 2.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with Fat_Trees.Volumes;
with Fat_Tree_Offset;
with Read_Only_Trees;

procedure Fat_Tree is

   use Ada.Streams;
   use Read_Only_Trees;
   use type Fat_Trees.Block_Address;
   use type Fat_Trees.Volumes.Volume_Kind;

   package Command_Line renames Ada.Command_Line;
   package Stream_IO renames Ada.Streams.Stream_IO;
   package Volumes renames Fat_Trees.Volumes;

   Tab : constant Character := Character'Val (9);

   --  An image file as a source of blocks

   type File_Source is limited new Fat_Trees.Block_Source with record
      File  : Stream_IO.File_Type;
      Size  : Positive := 512;
      Count : Fat_Trees.Block_Address := 0;
   end record;

   overriding function Block_Size (Source : File_Source) return Positive
   is (Source.Size);

   overriding function Block_Count
     (Source : File_Source)
      return Fat_Trees.Block_Address
   is (Source.Count);

   overriding procedure Read
     (Source : in out File_Source;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Stream_Element_Array);

   function Argument (Index : Positive) return String;
   --  The argument at Index, after any --block-size and --offset

   function Argument_Count return Natural;

   function Image (Value : Long_Long_Integer) return String;

   function Lookup
     (Tree : Fat_Trees.Fat_Tree;
      Path : String)
      return Valid_Node_Id;
   --  The node at Path, found with Find, a component at a time

   procedure Copy
     (Reader : in out File_Reader'Class;
      Output : Stream_IO.File_Type;
      Count  : Size_Type := Size_Type'Last);
   --  Read up to Count bytes, or to the end, into Output

   procedure List (Tree : Fat_Trees.Fat_Tree);

   procedure Fail (Message : String)
     with No_Return;

   Shift : Natural := 0;

   --------------
   -- Argument --
   --------------

   function Argument (Index : Positive) return String
   is (Command_Line.Argument (Index + Shift));

   --------------------
   -- Argument_Count --
   --------------------

   function Argument_Count return Natural
   is (Command_Line.Argument_Count - Shift);

   ----------
   -- Copy --
   ----------

   procedure Copy
     (Reader : in out File_Reader'Class;
      Output : Stream_IO.File_Type;
      Count  : Size_Type := Size_Type'Last)
   is
      Buffer : Stream_Element_Array (1 .. 65_536);
      Last   : Stream_Element_Offset;
      Left   : Size_Type := Count;
   begin
      while Left > 0 loop
         Reader.Read
           (Buffer
              (1 .. Stream_Element_Offset
                 (Size_Type'Min (Buffer'Length, Left))),
            Last);
         exit when Last < Buffer'First;
         Stream_IO.Write (Output, Buffer (1 .. Last));
         Left := Left - Size_Type (Last);
      end loop;
   end Copy;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      Ada.Text_IO.Put_Line (Message);
      Command_Line.Set_Exit_Status (2);
      raise Program_Error with Message;
   end Fail;

   -----------
   -- Image --
   -----------

   function Image (Value : Long_Long_Integer) return String is
      Text : constant String := Long_Long_Integer'Image (Value);
   begin
      return (if Text (Text'First) = ' '
              then Text (Text'First + 1 .. Text'Last) else Text);
   end Image;

   ----------
   -- List --
   ----------

   procedure List (Tree : Fat_Trees.Fat_Tree) is

      procedure Show (Node : Valid_Node_Id);

      ----------
      -- Show --
      ----------

      procedure Show (Node : Valid_Node_Id) is
         Directory : constant Boolean := Tree.Is_Directory (Node);
         Path      : constant String := Tree.Path (Node);
         Parent    : constant Node_Id := Tree.Parent (Node);
      begin
         if Parent /= No_Node
           and then Tree.Child
             (Parent, Tree.Find (Parent, Tree.Name (Node))) /= Node
         then
            Fail ("FIND: " & Path & " isn't found by its name");
         end if;

         Ada.Text_IO.Put_Line
           ((if Directory then "d" else "f") & Tab
            & (if Path = "" then "/" else Path) & Tab
            & (if Directory then "0"
               else Image (Long_Long_Integer (Tree.Size (Node)))) & Tab
            & Image (Long_Long_Integer (Tree.Created (Node))) & Tab
            & Image (Long_Long_Integer (Tree.Modified (Node))) & Tab
            & (if Directory or else Tree.Readable (Node) then "ok"
               else Tree.Unreadable_Reason (Node)));

         if Directory then
            for Index in 1 .. Tree.Child_Count (Node) loop
               Show (Tree.Child (Node, Index));
            end loop;
         end if;
      end Show;

   begin
      Ada.Text_IO.Put_Line
        ("type" & Tab & Fat_Trees.Fat_Type'Image (Tree.Kind));
      Ada.Text_IO.Put_Line ("label" & Tab & '"' & Tree.Label & '"');
      Ada.Text_IO.Put_Line
        ("cluster" & Tab
         & Image (Long_Long_Integer (Tree.Cluster_Size)));
      Show (Tree.Root);
   end List;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Tree : Fat_Trees.Fat_Tree;
      Path : String)
      return Valid_Node_Id
   is
      Node  : Valid_Node_Id := Tree.Root;
      Start : Positive := Path'First;
   begin
      for Index in Path'Range loop
         if Index = Path'Last or else Path (Index + 1) = '/' then
            declare
               Found : constant Natural :=
                 Tree.Find (Node, Path (Start .. Index));
            begin
               if Found = 0 then
                  Fail ("NOT_FOUND: " & Path);
               end if;
               Node := Tree.Child (Node, Found);
            end;
            Start := Index + 2;
         end if;
      end loop;
      return Node;
   end Lookup;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Source : in out File_Source;
      Start  : Fat_Trees.Block_Address;
      Count  : Positive;
      Buffer :    out Stream_Element_Array)
   is
      Last : Stream_Element_Offset;
   begin
      if Buffer'Length /= Count * Source.Size
        or else Buffer'Length > Fat_Trees.Largest_Read
        or else Start + Fat_Trees.Block_Address (Count) > Source.Count
      then
         Fail ("BAD_READ:" & Start'Image & Count'Image
               & Buffer'Length'Image);
      end if;
      Stream_IO.Set_Index
        (Source.File,
         Stream_IO.Positive_Count
           (Long_Long_Integer (Start) * Long_Long_Integer (Source.Size)
            + 1));
      Stream_IO.Read (Source.File, Buffer, Last);
      if Last /= Buffer'Last then
         Fail ("SHORT_READ:" & Start'Image);
      end if;
   end Read;

   Source     : aliased File_Source;
   Tree       : aliased Fat_Trees.Fat_Tree;
   Found      : Volumes.Volume_List;
   Local_Time : Fat_Trees.Local_Time_Function := null;

begin
   while Command_Line.Argument_Count >= Shift + 2 loop
      if Command_Line.Argument (Shift + 1) = "--block-size" then
         Source.Size := Positive'Value (Command_Line.Argument (Shift + 2));
      elsif Command_Line.Argument (Shift + 1) = "--offset" then
         Fat_Tree_Offset.Seconds :=
           Time'Value (Command_Line.Argument (Shift + 2));
         Local_Time := Fat_Tree_Offset.Local_To_UTC'Access;
      else
         exit;
      end if;
      Shift := Shift + 2;
   end loop;

   Stream_IO.Open (Source.File, Stream_IO.In_File, Argument (1));
   Source.Count :=
     Fat_Trees.Block_Address
       (Long_Long_Integer (Stream_IO.Size (Source.File))
        / Long_Long_Integer (Source.Size));

   Volumes.Scan (Source'Unchecked_Access, Found);

   if Argument (2) = "volumes" then
      for Index in 1 .. Volumes.Count (Found) loop
         declare
            Kind : constant Volumes.Volume_Kind :=
              Volumes.Kind (Found, Index);
            Code : constant Natural := Volumes.Partition_Type (Found, Index);
            Hex  : constant String := "0123456789ABCDEF";
         begin
            Ada.Text_IO.Put_Line
              (Image (Long_Long_Integer (Index)) & Tab
               & Volumes.Volume_Kind'Image (Kind) & Tab
               & Image (Long_Long_Integer
                          (Volumes.Partition (Found, Index))) & Tab
               & Hex (Code / 16 + 1) & Hex (Code mod 16 + 1) & Tab
               & Image (Long_Long_Integer
                          (Volumes.First_Block (Found, Index))) & Tab
               & Image (Long_Long_Integer
                          (Volumes.Block_Count (Found, Index))) & Tab
               & (if Kind = Volumes.Fat_Volume
                  then '"' & Volumes.Label (Found, Index) & '"'
                  else Volumes.Reason (Found, Index)));
         end;
      end loop;
      return;
   end if;

   declare
      Index : constant Positive := Positive'Value (Argument (2));
      Limit : constant Positive :=
        (if Argument (3) = "list" and then Argument_Count >= 4
         then Positive'Value (Argument (4))
         else Fat_Trees.Default_Node_Limit);
   begin
      if Index > Volumes.Count (Found) then
         Fail ("NO_VOLUME:" & Index'Image);
      end if;
      Tree.Load
        (Source'Unchecked_Access,
         Volumes.First_Block (Found, Index),
         Volumes.Block_Count (Found, Index),
         Limit,
         Local_Time);
   end;

   if Argument (3) = "list" then
      List (Tree);

   elsif Argument (3) = "cat" then
      declare
         Reader : constant File_Reader_Access := Tree.New_Reader;
         Output : Stream_IO.File_Type;
      begin
         Reader.Open (Lookup (Tree, Argument (4)));
         Stream_IO.Create (Output, Stream_IO.Out_File, Argument (5));
         Copy (Reader.all, Output);
         Stream_IO.Close (Output);
      end;

   elsif Argument (3) = "seek" then
      declare
         Reader : Fat_Trees.Fat_Reader (Tree'Access);
         Output : Stream_IO.File_Type;
      begin
         Reader.Open (Lookup (Tree, Argument (4)));
         Ada.Text_IO.Put_Line ("runs" & Reader.Run_Count'Image);
         Stream_IO.Create (Output, Stream_IO.Out_File, Argument (5));
         for Index in 6 .. Argument_Count loop
            Reader.Seek (Size_Type'Value (Argument (Index)));
            Copy (Reader, Output, 4_096);
         end loop;
         Stream_IO.Close (Output);
      end;

   elsif Argument (3) = "changed" then
      declare
         File   : constant Valid_Node_Id := Lookup (Tree, Argument (4));
         Old    : Fat_Trees.Fat_Reader (Tree'Access);
         Fresh  : Fat_Trees.Fat_Reader (Tree'Access);
         Buffer : Stream_Element_Array (1 .. 65_536);
         Last   : Stream_Element_Offset;
         Total  : Size_Type := 0;
         Index  : constant Positive := Positive'Value (Argument (2));
      begin
         Old.Open (File);
         Tree.Load
           (Source'Unchecked_Access,
            Volumes.First_Block (Found, Index),
            Volumes.Block_Count (Found, Index));

         begin
            Old.Read (Buffer, Last);
            Ada.Text_IO.Put_Line ("read: no exception");
         exception
            when E : Fat_Trees.Tree_Changed =>
               Ada.Text_IO.Put_Line
                 ("read: " & Ada.Exceptions.Exception_Name (E));
         end;

         begin
            Old.Seek (0);
            Ada.Text_IO.Put_Line ("seek: no exception");
         exception
            when E : Fat_Trees.Tree_Changed =>
               Ada.Text_IO.Put_Line
                 ("seek: " & Ada.Exceptions.Exception_Name (E));
         end;

         Fresh.Open (Lookup (Tree, Argument (4)));
         loop
            Fresh.Read (Buffer, Last);
            exit when Last < Buffer'First;
            Total := Total + Size_Type (Last);
         end loop;
         Ada.Text_IO.Put_Line
           ("fresh: " & Image (Long_Long_Integer (Total)) & " bytes");
      end;

   else
      Fail ("usage: fat_tree IMAGE volumes | VOLUME list|cat|seek|changed");
   end if;

exception
   when E : Fat_Trees.Not_A_Tree =>
      Ada.Text_IO.Put_Line
        ("NOT_A_TREE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when E : Fat_Trees.Unreadable_File =>
      Ada.Text_IO.Put_Line
        ("UNREADABLE_FILE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when E : Fat_Trees.Damaged_File =>
      Ada.Text_IO.Put_Line
        ("DAMAGED_FILE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when Program_Error =>
      Command_Line.Set_Exit_Status (2);
end Fat_Tree;
