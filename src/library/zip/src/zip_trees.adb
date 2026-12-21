with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Exceptions;
with Ada.IO_Exceptions;
with Ada.Strings.Hash;
with Ada.Unchecked_Deallocation;

with DCF.Unzip;
with DCF.Zip.Headers;

with Zip_Trees.Encoding;
with Zip_Trees.Times;

package body Zip_Trees is

   use Ada.Streams;
   use type DCF.Zip.Zip_Name_Encoding;

   package Path_Maps is
     new Ada.Containers.Indefinite_Hashed_Maps
       (Key_Type        => String,
        Element_Type    => Valid_Node_Id,
        Hash            => Ada.Strings.Hash,
        Equivalent_Keys => "=");

   procedure Free is
     new Ada.Unchecked_Deallocation (DCF.Zip.Zip_Info, Info_Access);

   procedure Free is
     new Ada.Unchecked_Deallocation
       (DCF.Unzip.Entry_Readers.Restart_Table, Table_Access);

   procedure Check (Reader : File_Reader);
   --  Raise Tree_Changed if the reader's tree has been loaded again

   function Quote (Name : String) return String;
   --  Name in quotation marks, for messages

   -----------
   -- Check --
   -----------

   procedure Check (Reader : File_Reader) is
   begin
      if Reader.Tree.Generation /= Reader.Generation then
         raise Tree_Changed with "the archive has changed";
      end if;
   end Check;

   -----------
   -- Child --
   -----------

   function Child
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
   is (Tree.Children (Tree.Nodes (Directory).First_Child + Index - 1));

   -----------------
   -- Child_Count --
   -----------------

   function Child_Count
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id)
      return Natural
   is (Tree.Nodes (Directory).Child_Count);

   -----------------
   -- Child_Index --
   -----------------

   function Child_Index
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
   is
      Low  : Natural := 1;
      High : Natural := Tree.Nodes (Directory).Child_Count;
   begin
      while Low <= High loop
         declare
            Middle : constant Positive := (Low + High) / 2;
            Here   : constant String :=
              Tree.Names (Tree.Child (Directory, Middle));
         begin
            if Here = Name then
               return Middle;
            elsif Here < Name then
               Low := Middle + 1;
            else
               High := Middle - 1;
            end if;
         end;
      end loop;
      return 0;
   end Child_Index;

   -----------
   -- Clear --
   -----------

   procedure Clear (Tree : in out Zip_Tree) is
   begin
      for Node of Tree.Nodes loop
         if Node.Table /= null then
            Free (Node.Table);
         end if;
      end loop;

      Tree.Nodes.Clear;
      Tree.Names.Clear;
      Tree.Entries.Clear;
      Tree.Reasons.Clear;
      Tree.Children.Clear;

      if Tree.Info /= null then
         Free (Tree.Info);
      end if;

      Tree.Source := null;
      Tree.Loaded := False;
      Tree.Generation := Tree.Generation + 1;
   end Clear;

   -----------
   -- Close --
   -----------

   procedure Close (Reader : in out File_Reader) is
   begin
      Reader.Reader.Close;
      Reader.Tree := null;
      Reader.Opened := False;
   end Close;

   -------------
   -- Created --
   -------------

   function Created
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Time
   is (Tree.Nodes (Node).Created);

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Tree : in out Zip_Tree) is
   begin
      Clear (Tree);
   end Finalize;

   ----------
   -- Find --
   ----------

   function Find
     (Tree      : Zip_Tree;
      Directory : Valid_Node_Id;
      Name      : String)
      return Node_Id
   is
      Index : constant Natural := Tree.Child_Index (Directory, Name);
   begin
      return (if Index = 0 then No_Node else Tree.Child (Directory, Index));
   end Find;

   ------------------
   -- Is_Directory --
   ------------------

   function Is_Directory
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Boolean
   is (Tree.Nodes (Node).Directory);

   ---------------
   -- Is_Loaded --
   ---------------

   function Is_Loaded (Tree : Zip_Tree) return Boolean is (Tree.Loaded);

   -------------
   -- Is_Open --
   -------------

   function Is_Open (Reader : File_Reader) return Boolean is (Reader.Opened);

   ---------------
   -- Last_Node --
   ---------------

   function Last_Node (Tree : Zip_Tree) return Node_Id is
     (Tree.Nodes.Last_Index);

   ------------------------
   -- Last_Seek_Inflated --
   ------------------------

   function Last_Seek_Inflated (Reader : File_Reader) return Size_Type is
     (Reader.Reader.Last_Seek_Inflated);

   ----------
   -- Load --
   ----------

   procedure Load
     (Tree             : in out Zip_Tree;
      Source           : not null DCF.Streams.Zipstream_Class_Access;
      Restart_Interval : Ada.Streams.Stream_Element_Count :=
        Default_Restart_Interval)
   is
      Zip64_Message : constant String :=
        "a ZIP64 archive, which can't be read yet";

      Paths : Path_Maps.Map;

      procedure Add_Entry (File : DCF.Zip.Archived_File);
      --  Check File's name and local header, and add it to the tree

      procedure Add_Node
        (Parent    : Node_Id;
         Name      : String;
         Directory : Boolean;
         Id        : out Valid_Node_Id);

      procedure Fail (Message : String)
        with No_Return;
      --  Leave Tree empty and raise Not_A_Tree

      ---------------
      -- Add_Entry --
      ---------------

      procedure Add_Entry (File : DCF.Zip.Archived_File) is
         Raw       : constant String := File.Name;
         Name      : constant String :=
           (if File.Name_Encoding = DCF.Zip.UTF_8 then Raw
            else Encoding.From_Code_Page_437 (Raw));
         Directory : constant Boolean :=
           Name'Length > 0 and then Name (Name'Last) = '/';
         Path      : constant String :=
           (if Directory then Name (Name'First .. Name'Last - 1) else Name);

         Local_Header : DCF.Zip.Headers.Local_File_Header;
         Data_Index   : DCF.Streams.Zs_Index_Type;
         Created      : Time;
         Modified     : Time;
         Parent       : Valid_Node_Id := Root;
         Start        : Positive := Path'First;
      begin
         if File.Name_Encoding = DCF.Zip.UTF_8
           and then not Encoding.Valid_UTF_8 (Raw)
         then
            Fail ("an entry's name isn't UTF-8, though its entry says it is");
         end if;

         if Path = "" then
            Fail ("an entry has an empty name");
         elsif Path (Path'First) = '/' then
            Fail (Quote (Name) & " is an absolute name");
         end if;

         --  Its local header, which must not be ZIP64 or damaged, and its
         --  extra field there, for its times. A file that can be read must
         --  be readable by its local header too, so that opening it can't
         --  fail for the archive's reason; one that can't is only listed.

         begin
            DCF.Zip.Headers.Read_Local_Header
              (Source.all, File.File_Index, Local_Header, Data_Index,
               Check_Features => File.Readable);
         exception
            when DCF.Zip.Zip64_Archive =>
               Fail (Zip64_Message & " (" & Quote (Name)
                     & "'s local header)");
            when DCF.Zip.Headers.Bad_Local_Header
               | Ada.IO_Exceptions.End_Error
               =>
               Fail (Quote (Name) & "'s local header is damaged");
         end;

         declare
            Local_Extra : Stream_Element_Array
              (1 .. Stream_Element_Offset
                      (Local_Header.Extra_Field_Length));
         begin
            DCF.Streams.Set_Index
              (Source.all,
               Data_Index
               - DCF.Streams.Zs_Size_Type (Local_Header.Extra_Field_Length));
            DCF.Zip.Blockread (Source.all, Local_Extra);
            Times.Entry_Times
              (Central   => File.Extra_Field,
               Local     => Local_Extra,
               Date_Time =>
                 Interfaces.Unsigned_32
                   (DCF.Streams.Convert (File.Date_Time)),
               Created   => Created,
               Modified  => Modified);
         exception
            when Ada.IO_Exceptions.End_Error =>
               Fail (Quote (Name) & "'s local header is damaged");
         end;

         --  Each component of its path

         for Index in Path'Range loop
            if Index = Path'Last or else Path (Index + 1) = '/' then
               declare
                  Component : constant String := Path (Start .. Index);
                  Prefix    : constant String := Path (Path'First .. Index);
                  Last      : constant Boolean := Index = Path'Last;
                  Position  : constant Path_Maps.Cursor :=
                    Paths.Find (Prefix);
                  Id        : Valid_Node_Id;
               begin
                  if Component = "" then
                     Fail (Quote (Name) & " has an empty component");
                  elsif Component = "." or else Component = ".." then
                     Fail (Quote (Name) & " has a " & Quote (Component)
                           & " component");
                  end if;

                  if Path_Maps.Has_Element (Position) then
                     Id := Path_Maps.Element (Position);
                     if Last and then not Directory then
                        if Tree.Nodes (Id).Directory then
                           Fail (Quote (Prefix)
                                 & " is both a file and a directory");
                        else
                           Fail (Quote (Prefix) & " appears twice");
                        end if;
                     elsif not Tree.Nodes (Id).Directory then
                        Fail (Quote (Prefix)
                              & " is both a file and a directory");
                     elsif Last and then Tree.Nodes (Id).Explicit then
                        Fail (Quote (Prefix & "/") & " appears twice");
                     end if;
                  else
                     Add_Node
                       (Parent, Component, not Last or else Directory, Id);
                     Paths.Insert (Prefix, Id);
                  end if;

                  if Last then
                     declare
                        Node : Node_Record renames
                          Tree.Nodes.Reference (Id).Element.all;
                     begin
                        Node.Explicit := Directory;
                        Node.Created := Created;
                        Node.Modified := Modified;
                        Node.Newest := Modified;
                        if not Directory then
                           Node.Size :=
                             Size_Type (File.Uncompressed_Size);
                           Node.Readable := File.Readable;
                           Tree.Entries.Replace_Element (Id, Raw);
                           if not File.Readable then
                              Tree.Reasons.Replace_Element
                                (Id, File.Unreadable_Reason);
                           end if;
                        end if;
                     end;
                  end if;

                  Parent := Id;
                  Start := Index + 2;
               end;
            end if;
         end loop;
      end Add_Entry;

      --------------
      -- Add_Node --
      --------------

      procedure Add_Node
        (Parent    : Node_Id;
         Name      : String;
         Directory : Boolean;
         Id        : out Valid_Node_Id)
      is
         Node : Node_Record;
      begin
         Node.Parent := Parent;
         Node.Directory := Directory;
         Tree.Nodes.Append (Node);
         Tree.Names.Append (Name);
         Tree.Entries.Append ("");
         Tree.Reasons.Append ("");
         Id := Tree.Nodes.Last_Index;
      end Add_Node;

      ----------
      -- Fail --
      ----------

      procedure Fail (Message : String) is
      begin
         Clear (Tree);
         raise Not_A_Tree with Message;
      end Fail;

      procedure Add_Entries is new DCF.Zip.Traverse (Add_Entry);

      Root_Id : Valid_Node_Id;

   begin
      Clear (Tree);
      Tree.Info := new DCF.Zip.Zip_Info;

      begin
         DCF.Zip.Load (Tree.Info.all, Source.all, Case_Sensitive => True);
      exception
         when E : DCF.Zip.Archive_Corrupted =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when E : DCF.Zip.Zip64_Archive =>
            Fail (Zip64_Message & " ("
                  & Ada.Exceptions.Exception_Message (E) & ")");
         when E : DCF.Zip.Duplicate_Name =>
            Fail (Ada.Exceptions.Exception_Message (E));
         when Ada.IO_Exceptions.End_Error =>
            Fail ("the archive ends inside its central directory");
      end;

      Tree.Source := Source;
      Tree.Interval := Restart_Interval;
      Add_Node (No_Node, "", True, Root_Id);
      pragma Assert (Root_Id = Root);
      Paths.Insert ("", Root);

      Add_Entries (Tree.Info.all);

      --  A directory without an entry of its own takes the newest time
      --  beneath it. A parent's id is lower than its children's, so going
      --  down the ids reaches every child before its parent.

      for Id in reverse Root + 1 .. Tree.Nodes.Last_Index loop
         declare
            Child  : constant Node_Record := Tree.Nodes (Id);
            Parent : Node_Record renames
              Tree.Nodes.Reference (Child.Parent).Element.all;
         begin
            Parent.Newest := Time'Max (Parent.Newest, Child.Newest);
         end;
      end loop;

      for Node of Tree.Nodes loop
         if Node.Directory and then not Node.Explicit then
            Node.Modified :=
              (if Node.Newest = Time'First then 0 else Node.Newest);
            Node.Created := Node.Modified;
         end if;
      end loop;

      --  Each directory's children, in order of their names

      declare
         function Before (Left, Right : Valid_Node_Id) return Boolean is
           (if Tree.Nodes (Left).Parent /= Tree.Nodes (Right).Parent
            then Tree.Nodes (Left).Parent < Tree.Nodes (Right).Parent
            else Tree.Names (Left) < Tree.Names (Right));

         package Sorting is new Child_Vectors.Generic_Sorting (Before);
      begin
         for Id in Root + 1 .. Tree.Nodes.Last_Index loop
            Tree.Children.Append (Id);
         end loop;
         Sorting.Sort (Tree.Children);

         for Index in 1 .. Tree.Children.Last_Index loop
            declare
               Parent : Node_Record renames
                 Tree.Nodes.Reference
                   (Tree.Nodes (Tree.Children (Index)).Parent).Element.all;
            begin
               if Parent.Child_Count = 0 then
                  Parent.First_Child := Index;
               end if;
               Parent.Child_Count := Parent.Child_Count + 1;
            end;
         end loop;
      end;

      Tree.Loaded := True;
   end Load;

   --------------
   -- Modified --
   --------------

   function Modified
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Time
   is (Tree.Nodes (Node).Modified);

   ----------
   -- Name --
   ----------

   function Name
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return String
   is (Tree.Names (Node));

   ----------
   -- Open --
   ----------

   procedure Open
     (Reader : in out File_Reader;
      Tree   : in out Zip_Tree'Class;
      File   : Valid_Node_Id)
   is
      Table : Table_Access;

      procedure Open_Entry (Archived : DCF.Zip.Archived_File);

      ----------------
      -- Open_Entry --
      ----------------

      procedure Open_Entry (Archived : DCF.Zip.Archived_File) is
      begin
         Reader.Reader.Open (Tree.Info.all, Archived, Table);
      end Open_Entry;

      procedure Open_Named is new DCF.Zip.Traverse_One_File (Open_Entry);

   begin
      Close (Reader);

      if not Tree.Nodes (File).Readable then
         raise Unreadable_File with
           Tree.Path (File) & ": " & Tree.Reasons (File);
      end if;

      if Tree.Nodes (File).Table = null then
         Tree.Nodes (File).Table :=
           new DCF.Unzip.Entry_Readers.Restart_Table;
         Tree.Nodes (File).Table.Set_Interval (Tree.Interval);
      end if;
      Table := Tree.Nodes (File).Table;

      begin
         Open_Named (Tree.Info.all, Tree.Entries (File));
      exception
         when E : DCF.Zip.Archive_Corrupted
            | DCF.Zip.Zip64_Archive
            | DCF.Zip.Unsupported_Entry
            =>
            raise Damaged_File with
              Tree.Path (File) & ": " & Ada.Exceptions.Exception_Message (E);
      end;

      Reader.Tree := Tree'Unchecked_Access;
      Reader.Generation := Tree.Generation;
      Reader.Opened := True;
   end Open;

   ------------
   -- Parent --
   ------------

   function Parent
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return Node_Id
   is (Tree.Nodes (Node).Parent);

   ----------
   -- Path --
   ----------

   function Path
     (Tree : Zip_Tree;
      Node : Valid_Node_Id)
      return String
   is
      Parent : constant Node_Id := Tree.Nodes (Node).Parent;
   begin
      if Parent = No_Node then
         return "";
      elsif Parent = Root then
         return Tree.Names (Node);
      else
         return Tree.Path (Parent) & "/" & Tree.Names (Node);
      end if;
   end Path;

   --------------
   -- Position --
   --------------

   function Position (Reader : File_Reader) return Size_Type is
     (Reader.Reader.Position);

   -----------
   -- Quote --
   -----------

   function Quote (Name : String) return String is ("""" & Name & """");

   ----------
   -- Read --
   ----------

   procedure Read
     (Reader : in out File_Reader;
      Buffer :    out Ada.Streams.Stream_Element_Array;
      Last   :    out Ada.Streams.Stream_Element_Offset)
   is
   begin
      Check (Reader);
      Reader.Reader.Read (Buffer, Last);
   exception
      when E : DCF.Unzip.CRC_Error
         | DCF.Unzip.Uncompressed_Size_Error
         | DCF.Zip.Archive_Corrupted
         =>
         raise Damaged_File with Ada.Exceptions.Exception_Message (E);
   end Read;

   --------------
   -- Readable --
   --------------

   function Readable
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Boolean
   is (Tree.Nodes (File).Readable);

   --------------------
   -- Restart_Points --
   --------------------

   function Restart_Points
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Natural
   is (if Tree.Nodes (File).Table = null then 0
       else Tree.Nodes (File).Table.Points);

   ----------
   -- Seek --
   ----------

   procedure Seek
     (Reader : in out File_Reader;
      To     : Size_Type)
   is
   begin
      Check (Reader);
      Reader.Reader.Seek (To);
   exception
      when E : DCF.Unzip.CRC_Error
         | DCF.Unzip.Uncompressed_Size_Error
         | DCF.Zip.Archive_Corrupted
         =>
         raise Damaged_File with Ada.Exceptions.Exception_Message (E);
   end Seek;

   ----------
   -- Size --
   ----------

   function Size
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return Size_Type
   is (Tree.Nodes (File).Size);

   function Size (Reader : File_Reader) return Size_Type is
     (Reader.Reader.Size);

   -----------------------
   -- Unreadable_Reason --
   -----------------------

   function Unreadable_Reason
     (Tree : Zip_Tree;
      File : Valid_Node_Id)
      return String
   is (Tree.Reasons (File));

end Zip_Trees;
