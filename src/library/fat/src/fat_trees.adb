with Ada.Containers.Generic_Sort;
with Ada.Exceptions;
with Ada.Unchecked_Deallocation;

with Fat_Trees.Layouts;

package body Fat_Trees is

   use Ada.Streams;
   use Fat_Trees.Layouts;

   procedure Free is
     new Ada.Unchecked_Deallocation (Cluster_Map, Map_Access);

   procedure Check (Reader : Fat_Reader);
   --  Raise Tree_Changed if the reader's tree has been loaded again or
   --  cleared

   function Quote (Name : String) return String
   is ('"' & Name & '"');

   function Path_Of
     (Tree : Fat_Tree'Class;
      Node : Valid_Node_Id)
      return String;
   --  Path, while the tree is being loaded

   function Time_Of
     (Date       : Byte_Count;
      Clock      : Byte_Count;
      Hundredths : Byte_Count)
      return Read_Only_Trees.Time;
   --  A FAT date and time, with hundredths of a second, as though it were
   --  UTC; 0 for a date of 0 or a date or time that can't be

   function In_UTC
     (Tree  : Fat_Tree'Class;
      Local : Read_Only_Trees.Time)
      return Read_Only_Trees.Time
   is (if Local = 0 or else Tree.Local_Time = null then Local
       else Tree.Local_Time (Local));
   --  The moment that the FAT time Local, from Time_Of, is, in the zone
   --  of the tree's Local_Time, or as UTC without one; 0 stays 0

   function Long_Name
     (Units : Wide_String)
      return String;
   --  Units, UTF-16 up to the first NUL, in UTF-8, or "" if they are
   --  empty or have a surrogate without its pair

   function Checksum (Raw : Stream_Element_Array) return Stream_Element;
   --  The checksum of an 8.3 name that its long name's entries carry

   function File_Problem
     (Tree    : in out Fat_Tree;
      Map     : in out Cluster_Map;
      Cluster : Cluster_Number;
      Size    : Size_Type)
      return String;
   --  Walk a file's chain as far as Size needs, claiming its clusters in
   --  Map, and say what is wrong with it, or ""

   procedure Read_Directory
     (Tree      : in out Fat_Tree;
      Directory : Valid_Node_Id;
      Map       : in out Cluster_Map;
      Limit     : Positive);
   --  Add Directory's children to the tree, after the nodes already in
   --  it, sorted by name

   -----------
   -- Check --
   -----------

   procedure Check (Reader : Fat_Reader) is
   begin
      if not Reader.Tree.Loaded
        or else Reader.Tree.Generation /= Reader.Generation
      then
         raise Tree_Changed with "the file system has changed";
      end if;
   end Check;

   --------------
   -- Checksum --
   --------------

   function Checksum (Raw : Stream_Element_Array) return Stream_Element is
      Sum : Stream_Element := 0;
   begin
      for Byte of Raw loop
         Sum := (if Sum mod 2 = 1 then 128 else 0) + Sum / 2 + Byte;
      end loop;
      return Sum;
   end Checksum;

   -----------
   -- Child --
   -----------

   overriding function Child
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
   is (Tree.Nodes (Directory).First_Child + Node_Id (Index) - 1);

   -----------------
   -- Child_Count --
   -----------------

   overriding function Child_Count
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id)
      return Natural
   is (Tree.Nodes (Directory).Child_Count);

   -----------
   -- Clear --
   -----------

   procedure Clear (Tree : in out Fat_Tree) is
   begin
      Tree.Nodes.Clear;
      Tree.Names.Clear;
      Tree.Reasons.Clear;
      Tree.Label_Length := 0;
      Close_Volume (Tree.Volume);
      Tree.Loaded := False;
      Tree.Generation := Tree.Generation + 1;
   end Clear;

   -----------
   -- Close --
   -----------

   overriding procedure Close (Reader : in out Fat_Reader) is
   begin
      Reader.Opened := False;
      Reader.Runs.Clear;
      Reader.Size := 0;
      Reader.Position := 0;
      Reader.Current := 1;
   end Close;

   ------------------
   -- Cluster_Size --
   ------------------

   function Cluster_Size (Tree : Fat_Tree) return Size_Type
   is (Size_Type (Tree.Volume.Layout.Cluster_Size));

   -------------
   -- Created --
   -------------

   overriding function Created
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Read_Only_Trees.Time
   is (Tree.Nodes (Node).Created);

   ------------------
   -- File_Problem --
   ------------------

   function File_Problem
     (Tree    : in out Fat_Tree;
      Map     : in out Cluster_Map;
      Cluster : Cluster_Number;
      Size    : Size_Type)
      return String
   is
      Bytes   : constant Size_Type :=
        Size_Type (Tree.Volume.Layout.Cluster_Size);
      Needed  : constant Size_Type := (Size + Bytes - 1) / Bytes;
      Current : Cluster_Number := Cluster;
      Link    : Link_Kind;
      Next    : Cluster_Number;
   begin
      if Size = 0 then
         return "";
      elsif Cluster = 0 then
         return "its entry gives it no clusters for its"
           & Size'Image & " bytes";
      elsif not Valid_Cluster (Tree.Volume, Cluster) then
         return "its first cluster," & Cluster'Image & ", is out of range";
      end if;

      for Index in 1 .. Needed loop
         if Map (Current) then
            return "its cluster chain loops, or meets another file's or"
              & " directory's at cluster" & Current'Image;
         end if;
         Map (Current) := True;
         exit when Index = Needed;

         Follow (Tree.Volume, Current, Link, Next);
         if Link /= Next_Cluster then
            return "its cluster chain " & Link_Problem (Link)
              & ", after" & Index'Image & " of the"
              & Needed'Image & " clusters that its size needs";
         end if;
         Current := Next;
      end loop;

      return "";
   end File_Problem;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Control : in out Tree_Control) is
   begin
      Close_Volume (Control.Tree.Volume);
   end Finalize;

   ----------
   -- Find --
   ----------

   overriding function Find
     (Tree      : Fat_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
   is
      First : constant Node_Id := Tree.Nodes (Directory).First_Child;
      Low   : Natural := 1;
      High  : Natural := Tree.Nodes (Directory).Child_Count;
   begin
      while Low <= High loop
         declare
            Middle : constant Natural := (Low + High) / 2;
            Found  : String renames
              Tree.Names (First + Node_Id (Middle) - 1);
         begin
            if Found = Name then
               return Middle;
            elsif Found < Name then
               Low := Middle + 1;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;
      return 0;
   end Find;

   -------------------
   -- First_Cluster --
   -------------------

   function First_Cluster
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Cluster_Number
   is (Tree.Nodes (Node).Cluster);

   ------------------
   -- Is_Directory --
   ------------------

   overriding function Is_Directory
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Boolean
   is (Tree.Nodes (Node).Directory);

   ---------------
   -- Is_Loaded --
   ---------------

   function Is_Loaded (Tree : Fat_Tree) return Boolean
   is (Tree.Loaded);

   -------------
   -- Is_Open --
   -------------

   overriding function Is_Open (Reader : Fat_Reader) return Boolean
   is (Reader.Opened);

   ----------
   -- Kind --
   ----------

   function Kind (Tree : Fat_Tree) return Fat_Type
   is (Tree.Volume.Layout.Kind);

   -----------
   -- Label --
   -----------

   function Label (Tree : Fat_Tree) return String
   is (Tree.Label (1 .. Tree.Label_Length));

   ---------------
   -- Last_Node --
   ---------------

   function Last_Node (Tree : Fat_Tree) return Node_Id
   is (Tree.Nodes.Last_Index);

   ----------
   -- Load --
   ----------

   procedure Load
     (Tree       : in out Fat_Tree;
      Source     : not null Source_Access;
      First      : Block_Address;
      Count      : Block_Address;
      Node_Limit : Positive := Default_Node_Limit;
      Local_Time : Local_Time_Function := null)
   is
      Map  : Map_Access;
      Node : Node_Id := Root_Node;
   begin
      Clear (Tree);
      Tree.Local_Time := Local_Time;
      Open_Volume (Tree.Volume, Source, First, Count);

      declare
         Label : constant String := Root_Label (Tree.Volume);
      begin
         Tree.Label (1 .. Label'Length) := Label;
         Tree.Label_Length := Label'Length;
      end;

      Map := new Cluster_Map (2 .. Tree.Volume.Layout.Cluster_Count + 1);
      Map.all := [others => False];

      Tree.Nodes.Append
        (Node_Record'
           (Directory => True,
            Cluster   => Tree.Volume.Layout.Root_Cluster,
            others    => <>));
      Tree.Names.Append ("");
      Tree.Reasons.Append ("");

      while Node <= Tree.Nodes.Last_Index loop
         if Tree.Nodes (Node).Directory then
            Read_Directory (Tree, Node, Map.all, Node_Limit);
         end if;
         Node := Node + 1;
      end loop;

      Free (Map);
      Tree.Loaded := True;

   exception
      when others =>
         if Map /= null then
            Free (Map);
         end if;
         Clear (Tree);
         raise;
   end Load;

   ---------------
   -- Long_Name --
   ---------------

   function Long_Name
     (Units : Wide_String)
      return String
   is
      Result : String (1 .. 3 * Units'Length);
      Last   : Natural := 0;
      Index  : Natural := Units'First;

      procedure Put (Point : Natural);
      --  Add Point's UTF-8

      ---------
      -- Put --
      ---------

      procedure Put (Point : Natural) is
         procedure Byte (Value : Natural);

         ----------
         -- Byte --
         ----------

         procedure Byte (Value : Natural) is
         begin
            Last := Last + 1;
            Result (Last) := Character'Val (Value);
         end Byte;

      begin
         if Point < 16#80# then
            Byte (Point);
         elsif Point < 16#800# then
            Byte (16#C0# + Point / 64);
            Byte (16#80# + Point mod 64);
         elsif Point < 16#1_0000# then
            Byte (16#E0# + Point / 4096);
            Byte (16#80# + Point / 64 mod 64);
            Byte (16#80# + Point mod 64);
         else
            Byte (16#F0# + Point / 262_144);
            Byte (16#80# + Point / 4096 mod 64);
            Byte (16#80# + Point / 64 mod 64);
            Byte (16#80# + Point mod 64);
         end if;
      end Put;

   begin
      while Index <= Units'Last loop
         declare
            Unit : constant Natural := Wide_Character'Pos (Units (Index));
         begin
            exit when Unit = 0;
            if Unit in 16#D800# .. 16#DBFF# then
               if Index = Units'Last then
                  return "";
               end if;
               declare
                  Low : constant Natural :=
                    Wide_Character'Pos (Units (Index + 1));
               begin
                  if Low not in 16#DC00# .. 16#DFFF# then
                     return "";
                  end if;
                  Put (16#1_0000# + (Unit - 16#D800#) * 1024
                       + (Low - 16#DC00#));
                  Index := Index + 2;
               end;
            elsif Unit in 16#DC00# .. 16#DFFF# then
               return "";
            else
               Put (Unit);
               Index := Index + 1;
            end if;
         end;
      end loop;
      return Result (1 .. Last);
   end Long_Name;

   --------------
   -- Modified --
   --------------

   overriding function Modified
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Read_Only_Trees.Time
   is (Tree.Nodes (Node).Modified);

   ----------
   -- Name --
   ----------

   overriding function Name
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return String
   is (Tree.Names (Node));

   ----------------
   -- New_Reader --
   ----------------

   overriding function New_Reader
     (Tree : in out Fat_Tree)
      return not null File_Reader_Access
   is
   begin
      return new Fat_Reader (Tree'Unchecked_Access);
   end New_Reader;

   ----------
   -- Open --
   ----------

   overriding procedure Open
     (Reader : in out Fat_Reader;
      File   : Valid_Node_Id)
   is
      Tree    : Fat_Tree'Class renames Reader.Tree.all;
      Node    : constant Node_Record := Tree.Nodes (File);
      Bytes   : constant Size_Type := Tree.Cluster_Size;
      Needed  : constant Size_Type := (Node.Size + Bytes - 1) / Bytes;
      Current  : Cluster_Number := Node.Cluster;
      Previous : Cluster_Number := 0;
      Link     : Link_Kind;
      Next     : Cluster_Number;
   begin
      Reader.Close;
      if not Node.Readable then
         raise Unreadable_File with Tree.Reasons (File);
      end if;

      for Index in 1 .. Needed loop
         if Index = 1 or else Current /= Previous + 1 then
            Reader.Runs.Append (Run'(Current, (Index - 1) * Bytes));
         end if;
         exit when Index = Needed;
         Previous := Current;

         Follow (Tree.Volume, Current, Link, Next);
         if Link /= Next_Cluster then
            Reader.Runs.Clear;
            raise Damaged_File with
              "its cluster chain has changed since the volume was read";
         end if;
         Current := Next;
      end loop;

      Reader.Opened := True;
      Reader.Generation := Tree.Generation;
      Reader.Size := Node.Size;
      Reader.Position := 0;
      Reader.Current := 1;
   end Open;

   ------------
   -- Parent --
   ------------

   function Parent
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return Node_Id
   is (Tree.Nodes (Node).Parent);

   ----------
   -- Path --
   ----------

   overriding function Path
     (Tree : Fat_Tree;
      Node : Valid_Node_Id)
      return String
   is (Path_Of (Tree, Node));

   -------------
   -- Path_Of --
   -------------

   function Path_Of
     (Tree : Fat_Tree'Class;
      Node : Valid_Node_Id)
      return String
   is
      Parent : constant Node_Id := Tree.Nodes (Node).Parent;
   begin
      if Parent = No_Node then
         return "";
      elsif Parent = Root_Node then
         return Tree.Names (Node);
      else
         return Path_Of (Tree, Parent) & "/" & Tree.Names (Node);
      end if;
   end Path_Of;

   --------------
   -- Position --
   --------------

   overriding function Position (Reader : Fat_Reader) return Size_Type
   is (Reader.Position);

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Reader : in out Fat_Reader;
      Buffer :    out Stream_Element_Array;
      Last   :    out Stream_Element_Offset)
   is
      Tree : Fat_Tree'Class renames Reader.Tree.all;
      Next : Stream_Element_Offset := Buffer'First;
   begin
      Check (Reader);
      while Next <= Buffer'Last and then Reader.Position < Reader.Size loop
         while Reader.Current < Reader.Runs.Last_Index
           and then Reader.Runs (Reader.Current + 1).Start <= Reader.Position
         loop
            Reader.Current := Reader.Current + 1;
         end loop;

         declare
            This    : constant Run := Reader.Runs (Reader.Current);
            Run_End : constant Size_Type :=
              (if Reader.Current < Reader.Runs.Last_Index
               then Reader.Runs (Reader.Current + 1).Start
               else Reader.Size);
            Count   : constant Size_Type :=
              Size_Type'Min
                (Run_End - Reader.Position,
                 Size_Type (Buffer'Last - Next + 1));
         begin
            Read_Bytes
              (Tree.Volume,
               Cluster_Offset (Tree.Volume, This.Cluster)
               + Byte_Count (Reader.Position - This.Start),
               Buffer (Next .. Next + Stream_Element_Offset (Count) - 1));
            Next := Next + Stream_Element_Offset (Count);
            Reader.Position := Reader.Position + Count;
         end;
      end loop;
      Last := Next - 1;
   end Read;

   --------------------
   -- Read_Directory --
   --------------------

   procedure Read_Directory
     (Tree      : in out Fat_Tree;
      Directory : Valid_Node_Id;
      Map       : in out Cluster_Map;
      Limit     : Positive)
   is
      Is_Fat_32 : constant Boolean := Tree.Volume.Layout.Kind = Fat_32;

      --  The entries found, in the directory's order, until they are
      --  sorted and added to the tree

      Found_Names : Name_Vectors.Vector;
      Found_Nodes : Node_Vectors.Vector;

      --  The long name being gathered, from its entries, which come in
      --  descending order before their short entry

      Units    : Wide_String (1 .. 20 * 13);
      Gathered : Boolean := False;   --  Entries in order so far
      Expected : Natural := 0;       --  The next entry's number
      Sum      : Stream_Element := 0;

      procedure Visit
        (Entries : Stream_Element_Array;
         Done    : out Boolean);

      procedure Claim
        (Cluster : Cluster_Number;
         Fresh   : out Boolean);

      procedure Add_Entry (Item : Stream_Element_Array);
      --  Add the 32-byte short entry Item

      procedure Add_Long (Item : Stream_Element_Array);
      --  Gather the 32-byte long name entry Item

      procedure Fail (Message : String)
        with No_Return;
      --  Refuse the volume for a problem with this directory

      function Where return String
      is (if Directory = Root_Node then "the root directory"
          else "the directory " & Quote (Path_Of (Tree, Directory)));

      ---------------
      -- Add_Entry --
      ---------------

      procedure Add_Entry (Item : Stream_Element_Array) is
         Raw        : constant Stream_Element_Array :=
           Item (Item'First .. Item'First + 10);
         Attributes : constant Stream_Element := Item (Item'First + 11);
         Short      : constant String :=
           Short_Name (Raw, Item (Item'First + 12));
         Long       : constant String :=
           (if Gathered and then Expected = 0 and then Checksum (Raw) = Sum
            then Long_Name (Units)
            else "");
         Name       : constant String := (if Long /= "" then Long else Short);
         Cluster    : constant Cluster_Number :=
           Cluster_Number (Get_16 (Item, 26))
           + (if Is_Fat_32 then Cluster_Number (Get_16 (Item, 20)) * 65_536
              else 0);
         Node       : Node_Record;
      begin
         Gathered := False;

         if Name = "" then
            Fail ("has an entry with an empty name");
         elsif Name = "." or else Name = ".." then
            Fail ("has an entry called " & Quote (Name));
         end if;
         for Char of Name loop
            if Char = '/' or else Char = Character'Val (0) then
               Fail ("has an entry called " & Quote (Name)
                     & ", with a "
                     & (if Char = '/' then "/" else "NUL") & " in it");
            end if;
         end loop;

         if Natural (Tree.Nodes.Length) + Natural (Found_Nodes.Length)
           >= Limit
         then
            raise Not_A_Tree with
              "the volume has more than" & Limit'Image
              & " files and directories";
         end if;

         Node.Parent := Directory;
         Node.Directory := (Attributes and 16#10#) /= 0;
         Node.Cluster := Cluster;
         Node.Created :=
           In_UTC
             (Tree,
              Time_Of
                (Get_16 (Item, 16), Get_16 (Item, 14), Get_8 (Item, 13)));
         Node.Modified :=
           In_UTC (Tree, Time_Of (Get_16 (Item, 24), Get_16 (Item, 22), 0));
         Node.Size :=
           (if Node.Directory then 0 else Size_Type (Get_32 (Item, 28)));

         if Node.Directory and then not Valid_Cluster (Tree.Volume, Cluster)
         then
            Fail ("has a directory, " & Quote (Name)
                  & ", whose first cluster," & Cluster'Image
                  & ", is out of range");
         end if;

         Found_Names.Append (Name);
         Found_Nodes.Append (Node);
      end Add_Entry;

      --------------
      -- Add_Long --
      --------------

      procedure Add_Long (Item : Stream_Element_Array) is
         Order : constant Natural := Natural (Item (Item'First));
         Count : constant Natural := Order mod 32;

         function Unit (Offset : Stream_Element_Offset) return Wide_Character
         is (Wide_Character'Val (Natural (Get_16 (Item, Offset))));

      begin
         if Order / 64 mod 2 = 1 then
            Gathered := Count in 1 .. 20;
            Expected := Count;
            Sum := Item (Item'First + 13);
            Units := [others => Wide_Character'Val (0)];
         elsif not Gathered
           or else Count = 0
           or else Count /= Expected
           or else Item (Item'First + 13) /= Sum
         then
            Gathered := False;
         end if;

         if Gathered and then Count = Expected then
            declare
               Base : constant Natural := (Count - 1) * 13;
            begin
               for Index in 0 .. 4 loop
                  Units (Base + Index + 1) :=
                    Unit (1 + 2 * Stream_Element_Offset (Index));
               end loop;
               for Index in 0 .. 5 loop
                  Units (Base + Index + 6) :=
                    Unit (14 + 2 * Stream_Element_Offset (Index));
               end loop;
               for Index in 0 .. 1 loop
                  Units (Base + Index + 12) :=
                    Unit (28 + 2 * Stream_Element_Offset (Index));
               end loop;
            end;
            Expected := Expected - 1;
         end if;
      end Add_Long;

      -----------
      -- Claim --
      -----------

      procedure Claim
        (Cluster : Cluster_Number;
         Fresh   : out Boolean)
      is
      begin
         Fresh := not Map (Cluster);
         Map (Cluster) := True;
      end Claim;

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         raise Not_A_Tree with Where & " " & Message;
      end Fail;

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
               Item       : Stream_Element_Array renames
                 Entries (Start .. Start + Entry_Size - 1);
               First      : constant Stream_Element := Item (Start);
               Attributes : constant Stream_Element := Item (Start + 11);
            begin
               if First = 0 then
                  Done := True;
                  return;
               elsif First = 16#E5# then
                  Gathered := False;
               elsif (Attributes and 16#3F#) = 16#0F# then
                  Add_Long (Item);
               elsif (Attributes and 16#08#) /= 0 then
                  Gathered := False;
               elsif First = Character'Pos ('.')
                 and then (Short_Name (Item (Start .. Start + 10), 0) = "."
                           or else Short_Name (Item (Start .. Start + 10), 0)
                             = "..")
               then
                  Gathered := False;
               else
                  Add_Entry (Item);
               end if;
            end;
            Start := Start + Entry_Size;
         end loop;
      end Visit;

      procedure Walk is new Walk_Directory (Visit, Claim);

      type Order_Array is array (Positive range <>) of Valid_Node_Id;

   begin
      begin
         Walk (Tree.Volume, Tree.Nodes (Directory).Cluster);
      exception
         when E : Chain_Error =>
            Fail ("can't be read: " & Ada.Exceptions.Exception_Message (E));
      end;

      declare
         Count : constant Natural := Natural (Found_Nodes.Length);
         First : constant Valid_Node_Id := Tree.Nodes.Last_Index + 1;
         Order : Order_Array (1 .. Count);

         function Before (Left, Right : Positive) return Boolean
         is (Found_Names (Order (Left)) < Found_Names (Order (Right)));

         procedure Swap (Left, Right : Positive);

         ----------
         -- Swap --
         ----------

         procedure Swap (Left, Right : Positive) is
            Kept : constant Valid_Node_Id := Order (Left);
         begin
            Order (Left) := Order (Right);
            Order (Right) := Kept;
         end Swap;

         procedure Sort is
           new Ada.Containers.Generic_Sort (Positive, Before, Swap);

      begin
         for Index in Order'Range loop
            Order (Index) := Valid_Node_Id (Index);
         end loop;
         if Count > 1 then
            Sort (1, Count);
         end if;

         for Index in 2 .. Count loop
            if Found_Names (Order (Index)) = Found_Names (Order (Index - 1))
            then
               Fail ("has two entries called "
                     & Quote (Found_Names (Order (Index))));
            end if;
         end loop;

         Tree.Nodes (Directory).First_Child := First;
         Tree.Nodes (Directory).Child_Count := Count;

         for Found of Order loop
            declare
               Node   : Node_Record := Found_Nodes (Found);
               Reason : constant String :=
                 (if Node.Directory then ""
                  else File_Problem (Tree, Map, Node.Cluster, Node.Size));
            begin
               Node.Readable := Reason = "";
               Tree.Nodes.Append (Node);
               Tree.Names.Append (Found_Names (Found));
               Tree.Reasons.Append (Reason);
            end;
         end loop;
      end;
   end Read_Directory;

   --------------
   -- Readable --
   --------------

   overriding function Readable
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return Boolean
   is (Tree.Nodes (File).Readable);

   ---------------
   -- Run_Count --
   ---------------

   function Run_Count (Reader : Fat_Reader) return Natural
   is (Natural (Reader.Runs.Length));

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Reader : in out Fat_Reader;
      To     : Size_Type)
   is
      Low  : Positive := 1;
      High : Natural := Reader.Runs.Last_Index;
   begin
      Check (Reader);
      Reader.Position := To;
      Reader.Current := 1;

      --  The last run that starts at or before To

      while Low <= High loop
         declare
            Middle : constant Positive := (Low + High) / 2;
         begin
            if Reader.Runs (Middle).Start <= To then
               Reader.Current := Middle;
               Low := Middle + 1;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;
   end Seek;

   ----------
   -- Size --
   ----------

   overriding function Size
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return Size_Type
   is (Tree.Nodes (File).Size);

   overriding function Size (Reader : Fat_Reader) return Size_Type
   is (Reader.Size);

   -------------
   -- Time_Of --
   -------------

   function Time_Of
     (Date       : Byte_Count;
      Clock      : Byte_Count;
      Hundredths : Byte_Count)
      return Read_Only_Trees.Time
   is
      type Month_Days is array (1 .. 12) of Byte_Count;

      Lengths : constant Month_Days :=
        [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];

      Day    : constant Byte_Count := Date mod 32;
      Month  : constant Byte_Count := Date / 32 mod 16;
      Year   : constant Byte_Count := 1980 + Date / 512;
      Second : constant Byte_Count := Clock mod 32 * 2;
      Minute : constant Byte_Count := Clock / 32 mod 64;
      Hour   : constant Byte_Count := Clock / 2048;

      function Leap (Year : Byte_Count) return Boolean
      is (Year mod 4 = 0
          and then (Year mod 100 /= 0 or else Year mod 400 = 0));

      Days : Byte_Count := 0;
   begin
      if Date = 0 or else Month not in 1 .. 12
        or else Day < 1
        or else Day > Lengths (Integer (Month))
          + (if Month = 2 and then Leap (Year) then 1 else 0)
        or else Hour > 23 or else Minute > 59 or else Clock mod 32 > 29
        or else Hundredths > 199
      then
         return 0;
      end if;

      for Past in 1970 .. Year - 1 loop
         Days := Days + (if Leap (Past) then 366 else 365);
      end loop;
      for Past in 1 .. Month - 1 loop
         Days := Days + Lengths (Integer (Past))
           + (if Past = 2 and then Leap (Year) then 1 else 0);
      end loop;
      Days := Days + Day - 1;

      return Read_Only_Trees.Time
        ((Days * 86_400 + Hour * 3_600 + Minute * 60 + Second) * 100
         + Hundredths) * 10_000_000;
   end Time_Of;

   -----------------------
   -- Unreadable_Reason --
   -----------------------

   overriding function Unreadable_Reason
     (Tree : Fat_Tree;
      File : Valid_Node_Id)
      return String
   is (Tree.Reasons (File));

end Fat_Trees;
