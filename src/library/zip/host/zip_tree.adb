--  zip_tree: Zip_Trees on the host, for scripts/test-zip (#1932).
--
--    zip_tree ARCHIVE list
--       Load ARCHIVE and print its tree, depth first in each directory's
--       order, a line a node: "d" or "f", the path, the size, the creation
--       and modification times in nanoseconds, and "ok" or why the file
--       can't be read, separated by tabs. The root's line has the path
--       "/". Every node is found again by name with Find.
--
--    zip_tree ARCHIVE cat PATH OUTPUT
--       Write the file at PATH to OUTPUT.
--
--    zip_tree ARCHIVE share PATH INTERVAL OUTPUT
--       With restart points every INTERVAL bytes: read the file at PATH to
--       its end with one reader, which takes the points, close it, then
--       open a second, seek it to a few places and read 4,096 bytes at
--       each, printing "seek N inflated M" for each seek, then read the
--       whole file with a third. Write what the second and third read to
--       OUTPUT, in that order.
--
--    zip_tree ARCHIVE changed PATH
--       Open the file at PATH, load the archive again, and print what the
--       old reader's Read and Seek raise, then read the file with a
--       reader opened on the new tree.
--
--  When Load refuses the archive it prints "NOT_A_TREE: " and the
--  message; when a file can't be read, "UNREADABLE_FILE: " or
--  "DAMAGED_FILE: " and the message. Either way it exits with status 2.

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with DCF.Streams;

with Zip_Trees;

procedure Zip_Tree is

   use Ada.Streams;
   use type Zip_Trees.Node_Id;
   use type Zip_Trees.Size_Type;

   package Command_Line renames Ada.Command_Line;
   package Stream_IO renames Ada.Streams.Stream_IO;

   type Size_Array is array (Positive range <>) of Zip_Trees.Size_Type;

   function Argument (Index : Positive) return String
     renames Command_Line.Argument;

   function Image (Value : Zip_Trees.Time) return String;

   function Image (Value : Zip_Trees.Size_Type) return String;

   function Lookup
     (Tree : Zip_Trees.Zip_Tree;
      Path : String)
      return Zip_Trees.Valid_Node_Id;
   --  The node at Path, found with Find, a component at a time

   procedure Copy
     (Reader : in out Zip_Trees.File_Reader;
      Output : Stream_IO.File_Type;
      Count  : Zip_Trees.Size_Type := Zip_Trees.Size_Type'Last);
   --  Read up to Count bytes, or to the end, into Output

   procedure List (Tree : Zip_Trees.Zip_Tree);

   procedure Fail (Message : String)
     with No_Return;

   ----------
   -- Copy --
   ----------

   procedure Copy
     (Reader : in out Zip_Trees.File_Reader;
      Output : Stream_IO.File_Type;
      Count  : Zip_Trees.Size_Type := Zip_Trees.Size_Type'Last)
   is
      Buffer : Stream_Element_Array (1 .. 65_536);
      Last   : Stream_Element_Offset;
      Left   : Zip_Trees.Size_Type := Count;
   begin
      while Left > 0 loop
         Reader.Read
           (Buffer
              (1 .. Stream_Element_Offset
                 (Zip_Trees.Size_Type'Min (Buffer'Length, Left))),
            Last);
         exit when Last < Buffer'First;
         Stream_IO.Write (Output, Buffer (1 .. Last));
         Left := Left - Zip_Trees.Size_Type (Last);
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

   function Image (Value : Zip_Trees.Time) return String is
      Text : constant String := Zip_Trees.Time'Image (Value);
   begin
      return (if Text (Text'First) = ' '
              then Text (Text'First + 1 .. Text'Last) else Text);
   end Image;

   function Image (Value : Zip_Trees.Size_Type) return String is
      Text : constant String := Zip_Trees.Size_Type'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ----------
   -- List --
   ----------

   procedure List (Tree : Zip_Trees.Zip_Tree) is

      Tab : constant Character := Character'Val (9);

      procedure Show (Node : Zip_Trees.Valid_Node_Id);

      ----------
      -- Show --
      ----------

      procedure Show (Node : Zip_Trees.Valid_Node_Id) is
         Directory : constant Boolean := Tree.Is_Directory (Node);
         Path      : constant String := Tree.Path (Node);
      begin
         if Node /= Zip_Trees.Root
           and then Tree.Find (Tree.Parent (Node), Tree.Name (Node)) /= Node
         then
            Fail ("FIND: " & Path & " isn't found by its name");
         end if;

         Ada.Text_IO.Put_Line
           ((if Directory then "d" else "f") & Tab
            & (if Path = "" then "/" else Path) & Tab
            & (if Directory then "0" else Image (Tree.Size (Node))) & Tab
            & Image (Tree.Created (Node)) & Tab
            & Image (Tree.Modified (Node)) & Tab
            & (if Directory or else Tree.Readable (Node) then "ok"
               else Tree.Unreadable_Reason (Node)));

         if Directory then
            for Index in 1 .. Tree.Child_Count (Node) loop
               Show (Tree.Child (Node, Index));
            end loop;
         end if;
      end Show;

   begin
      Show (Zip_Trees.Root);
   end List;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Tree : Zip_Trees.Zip_Tree;
      Path : String)
      return Zip_Trees.Valid_Node_Id
   is
      Node  : Zip_Trees.Node_Id := Zip_Trees.Root;
      Start : Positive := Path'First;
   begin
      for Index in Path'Range loop
         if Index = Path'Last or else Path (Index + 1) = '/' then
            Node := Tree.Find (Node, Path (Start .. Index));
            if Node = Zip_Trees.No_Node then
               Fail ("NOT_FOUND: " & Path);
            end if;
            Start := Index + 2;
         end if;
      end loop;
      return Node;
   end Lookup;

   Source : aliased DCF.Streams.File_Zipstream :=
     DCF.Streams.Open (Argument (1));
   Tree   : Zip_Trees.Zip_Tree;

begin
   declare
      Interval : constant Stream_Element_Count :=
        (if Argument (2) = "share"
         then Stream_Element_Count'Value (Argument (4))
         else Zip_Trees.Default_Restart_Interval);
   begin
      Tree.Load (Source'Unchecked_Access, Interval);
   end;

   if Argument (2) = "list" then
      List (Tree);

   elsif Argument (2) = "cat" then
      declare
         Reader : Zip_Trees.File_Reader;
         Output : Stream_IO.File_Type;
      begin
         Reader.Open (Tree, Lookup (Tree, Argument (3)));
         Stream_IO.Create (Output, Stream_IO.Out_File, Argument (4));
         Copy (Reader, Output);
         Stream_IO.Close (Output);
      end;

   elsif Argument (2) = "share" then
      declare
         File   : constant Zip_Trees.Valid_Node_Id :=
           Lookup (Tree, Argument (3));
         First  : Zip_Trees.File_Reader;
         Second : Zip_Trees.File_Reader;
         Third  : Zip_Trees.File_Reader;
         Output : Stream_IO.File_Type;
         Size   : constant Zip_Trees.Size_Type := Tree.Size (File);
         Buffer : Stream_Element_Array (1 .. 65_536);
         Last   : Stream_Element_Offset;
      begin
         First.Open (Tree, File);
         loop
            First.Read (Buffer, Last);
            exit when Last < Buffer'First;
         end loop;
         First.Close;

         Ada.Text_IO.Put_Line
           ("points" & Natural'Image (Tree.Restart_Points (File)));

         Stream_IO.Create (Output, Stream_IO.Out_File, Argument (5));
         Second.Open (Tree, File);
         for Target of Size_Array'
           (Size, Size - Size / 7, Size / 2, Size / 3, 1, Size - 1, 0)
         loop
            Second.Seek (Target);
            Ada.Text_IO.Put_Line
              ("seek " & Image (Target) & " inflated "
               & Image (Second.Last_Seek_Inflated));
            Copy (Second, Output, 4_096);
         end loop;

         Third.Open (Tree, File);
         Copy (Third, Output);
         Stream_IO.Close (Output);
      end;

   elsif Argument (2) = "changed" then
      declare
         File   : constant Zip_Trees.Valid_Node_Id :=
           Lookup (Tree, Argument (3));
         Old    : Zip_Trees.File_Reader;
         Fresh  : Zip_Trees.File_Reader;
         Buffer : Stream_Element_Array (1 .. 65_536);
         Last   : Stream_Element_Offset;
         Total  : Zip_Trees.Size_Type := 0;
      begin
         Old.Open (Tree, File);
         Tree.Load (Source'Unchecked_Access);

         begin
            Old.Read (Buffer, Last);
            Ada.Text_IO.Put_Line ("read: no exception");
         exception
            when E : Zip_Trees.Tree_Changed =>
               Ada.Text_IO.Put_Line
                 ("read: " & Ada.Exceptions.Exception_Name (E));
         end;

         begin
            Old.Seek (0);
            Ada.Text_IO.Put_Line ("seek: no exception");
         exception
            when E : Zip_Trees.Tree_Changed =>
               Ada.Text_IO.Put_Line
                 ("seek: " & Ada.Exceptions.Exception_Name (E));
         end;

         Fresh.Open (Tree, Lookup (Tree, Argument (3)));
         loop
            Fresh.Read (Buffer, Last);
            exit when Last < Buffer'First;
            Total := Total + Zip_Trees.Size_Type (Last);
         end loop;
         Ada.Text_IO.Put_Line ("fresh: " & Image (Total) & " bytes");
      end;

   else
      Fail ("usage: zip_tree ARCHIVE list|cat|share|changed ...");
   end if;

exception
   when E : Zip_Trees.Not_A_Tree =>
      Ada.Text_IO.Put_Line
        ("NOT_A_TREE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when E : Zip_Trees.Unreadable_File =>
      Ada.Text_IO.Put_Line
        ("UNREADABLE_FILE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when E : Zip_Trees.Damaged_File =>
      Ada.Text_IO.Put_Line
        ("DAMAGED_FILE: " & Ada.Exceptions.Exception_Message (E));
      Command_Line.Set_Exit_Status (2);
   when Program_Error =>
      Command_Line.Set_Exit_Status (2);
end Zip_Tree;
