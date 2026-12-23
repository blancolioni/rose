with Ada.Unchecked_Deallocation;

with Rose.Capabilities;

with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Kinded_Directory.Server;
with Rose.Interfaces.Streams.Readable.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;
with Rose.Interfaces.Text.Lines.Server;

package body Read_Only_Trees.Services is

   use type Rose.Words.Word_64;

   package Directory_Server renames
     Rose.Interfaces.Files.Kinded_Directory.Server;
   package Directories renames Rose.Interfaces.Files.Kinded_Directory;
   package Lines_Server renames Rose.Interfaces.Text.Lines.Server;
   package Lines renames Rose.Interfaces.Text.Lines;
   package Reader_Server renames
     Rose.Interfaces.Streams.Seekable_Reader.Server;
   package Readers renames Rose.Interfaces.Streams.Seekable_Reader;

   subtype Releasable_Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;
   subtype Seekable_Reader_Class is Readers.Seekable_Reader_Object'Class;
   subtype Tree_Entry_Kind is Rose.Interfaces.Common.Tree.Entry_Kind;
   subtype File_Kind is Rose.Interfaces.Files.Directory.File_Kind;

   Text_Kind : constant Rose.Objects.Endpoint_Id := Lines.Lines_Interface;
   --  The kind of every file in the tree, which is served as text, as an
   --  ordinary file is (ADR 0047, section 6).

   Line_Feed       : constant Stream_Element := 10;
   Carriage_Return : constant Stream_Element := 13;

   procedure Free is
     new Ada.Unchecked_Deallocation (File_Reader'Class, File_Reader_Access);

   procedure Ensure (Service : in out Tree_Service'Class);
   --  Refresh, then raise Constraint_Error, with the reason, if there is
   --  no tree.

   function Root_Of (Service : not null Service_Access) return Valid_Node_Id;
   --  The root, after Ensure.

   procedure New_Epoch (Service : in out Tree_Service'Class);
   --  Close the readers, drop the objects of the old epoch from the maps,
   --  and start a new epoch.

   procedure Free_Readers (Service : in out Tree_Service'Class);
   --  Free the service's readers, which are closed, since the model that
   --  made them is no longer its.

   function Valid
     (Service  : not null Service_Access;
      Node     : Node_Id;
      Of_Epoch : Epoch_Number)
      return Valid_Node_Id;
   --  Node, after Ensure, if it is of the current epoch. Raise
   --  Constraint_Error if it isn't.

   function Lookup
     (Service : not null Service_Access;
      Path    : String)
      return Node_Id;
   --  The node at Path from the root, or No_Node.

   procedure Check_Readable
     (Service : not null Service_Access;
      File    : Valid_Node_Id);
   --  Raise Constraint_Error, with the reason, if File can't be read.

   function To_Time (T : Read_Only_Trees.Time) return Time
   is (if T <= 0 then 0 else Time (T));

   --  Of a node of the current epoch, once Valid has said so, which is
   --  why each takes the node as an argument: the model is read only
   --  after Valid has refreshed the tree.

   function Created_Of
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Time
   is (To_Time (Service.Model.Created (Node)));

   function Modified_Of
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Time
   is (To_Time (Service.Model.Modified (Node)));

   function Size_Of
     (Service : not null Service_Access;
      File    : Valid_Node_Id)
      return Storage_Count
   is (Storage_Count (Service.Model.Size (File)));

   --  The entries of a directory of the tree, by index, as the directory
   --  command gives them, for the root and for each directory object.

   function Node_Count
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id)
      return Natural
   is (Service.Model.Child_Count (Directory));

   function Node_Name
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return String;

   function Node_Kind
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Entry_Kind;

   function Node_Find
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Name      : String)
      return Natural
   is (Service.Model.Find (Directory, Name));

   function Node_Branch
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Class;

   function Node_Leaf
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Readable_Class;

   function Node_File_Kind
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Kind;

   function Node_Size
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Storage_Count;

   function Node_Created
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Time;

   function Node_Modified
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Time;

   function Node_Ordinary_File
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Class;

   function Node_Directory
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Directory_Class;

   function Node_Special_Reader
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Special_Reader_Class;

   function Node_Kind_Id
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id;

   function Child_Of
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id;
   --  Raises Constraint_Error if Directory has no entry Index.

   function Is_File
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Boolean
   is (Index <= Service.Model.Child_Count (Directory)
       and then not Service.Model.Is_Directory
         (Service.Model.Child (Directory, Index)));

   function Is_Directory
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Boolean
   is (Index <= Service.Model.Child_Count (Directory)
       and then Service.Model.Is_Directory
         (Service.Model.Child (Directory, Index)));

   --  A directory of the tree below the root is an object served through
   --  Files.Kinded_Directory, as the directory command's directories are,
   --  read-only.

   type Directory_Object is
     limited new Directory_Server.Kinded_Directory_Interface with
      record
         Service : Service_Access;
         Node    : Node_Id := No_Node;
         Epoch   : Epoch_Number := 0;
      end record;

   overriding function Tree_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Item.Service.Context.all, Item, Directories.Tree_Interface));

   overriding function Timestamped_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Item.Service.Context.all, Item, Directories.Timestamped_Interface));

   overriding function Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of
         (Item.Service.Context.all, Item, Directories.Directory_Interface));

   overriding function Kinded_Directory_Cap
     (Item : in out Directory_Object)
      return Rose.Capabilities.Capability
   is (Directory_Server.Cap_Of (Item.Service.Context.all, Item));

   overriding function Created
     (Item : in out Directory_Object)
      return Time
   is (Created_Of
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Modified
     (Item : in out Directory_Object)
      return Time
   is (Modified_Of
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Entry_Count
     (Item : in out Directory_Object)
      return Natural
   is (Node_Count
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Entry_Name
     (Item  : in out Directory_Object;
      Index : Positive)
      return String
   is (Node_Name
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_Kind_Of
     (Item  : in out Directory_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Node_Kind
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Find_Entry
     (Item : in out Directory_Object;
      Name : String)
      return Natural
   is (Node_Find
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Name));

   overriding function Get_Branch
     (Item  : in out Directory_Object;
      Index : Positive)
      return Tree_Class
   is (Node_Branch
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Get_Leaf
     (Item  : in out Directory_Object;
      Index : Positive)
      return Readable_Class
   is (Node_Leaf
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_File_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return File_Kind
   is (Node_File_Kind
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_Size
     (Item  : in out Directory_Object;
      Index : Positive)
      return Storage_Count
   is (Node_Size
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_Created
     (Item  : in out Directory_Object;
      Index : Positive)
      return Time
   is (Node_Created
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_Modified
     (Item  : in out Directory_Object;
      Index : Positive)
      return Time
   is (Node_Modified
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Get_Ordinary_File
     (Item  : in out Directory_Object;
      Index : Positive)
      return File_Class
   is (Node_Ordinary_File
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Get_Directory
     (Item  : in out Directory_Object;
      Index : Positive)
      return Directory_Class
   is (Node_Directory
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Get_Special_Reader
     (Item  : in out Directory_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Node_Special_Reader
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   overriding function Entry_Kind
     (Item  : in out Directory_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Node_Kind_Id
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch), Index));

   --  A file of the tree is an object served through Text.Lines, as an
   --  ordinary file is (ADR 0047, section 6). Its lines are found as the
   --  file command finds them: a line ends after a line feed, which isn't
   --  part of it, nor is a carriage return before it, and a last line
   --  needs no line feed. Its index keeps where every Line_Step'th line
   --  starts, made the first time a line is asked for, by reading the
   --  whole file once.

   Line_Step : constant := 64;

   package Offset_Vectors is
     new Ada.Containers.Vectors (Positive, Size_Type);

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Stream_Element);

   type Entry_Object is
     limited new Lines_Server.Lines_Interface with
      record
         Service : Service_Access;
         Node    : Node_Id := No_Node;
         Epoch   : Epoch_Number := 0;
         Indexed : Boolean := False;
         Count   : Natural := 0;
         Starts  : Offset_Vectors.Vector;
         --  Element N is where line (N - 1) * Line_Step + 1 starts.
      end record;

   overriding function Readable_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of
         (Item.Service.Context.all, Item, Lines.Readable_Interface));

   overriding function Timestamped_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of
         (Item.Service.Context.all, Item, Lines.Timestamped_Interface));

   overriding function File_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of
         (Item.Service.Context.all, Item, Lines.Lines_Interface));

   overriding function Lines_Cap
     (Item : in out Entry_Object)
      return Rose.Capabilities.Capability
   is (Lines_Server.Cap_Of (Item.Service.Context.all, Item));

   overriding function Size
     (Item : in out Entry_Object)
      return Storage_Count
   is (Size_Of (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Created
     (Item : in out Entry_Object)
      return Time
   is (Created_Of
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Modified
     (Item : in out Entry_Object)
      return Time
   is (Modified_Of
         (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch)));

   overriding function Open_Reader
     (Item : in out Entry_Object)
      return Releasable_Reader_Class;

   overriding function Open_Seekable_Reader
     (Item : in out Entry_Object)
      return Seekable_Reader_Class;

   overriding function Line_Count
     (Item : in out Entry_Object)
      return Natural;

   overriding function Get_Line
     (Item  : in out Entry_Object;
      Index : Positive)
      return String;

   procedure Index_Lines (Item : in out Entry_Object'Class);
   --  Make Item's index of lines if it hasn't one.

   --  The reader of lines is the service's.

   function Line_Reader_Open
     (Service : not null Service_Access)
      return Boolean
   is (Service.Line_Reader /= null and then Service.Line_Reader.Is_Open);

   procedure Open_Line_Reader
     (Service : not null Service_Access;
      File    : Valid_Node_Id;
      Start   : Size_Type);
   --  Start the reader of lines at Start of File, with nothing pending.

   procedure Next_Byte
     (Service : not null Service_Access;
      Element : out Stream_Element;
      Found   : out Boolean);
   --  The next byte of the reader of lines, if there is one.

   --  A reader of a file of the tree is a resource, as File_Store's
   --  readers are, from a pool, and served through the same package, so a
   --  server that serves File_Store's readers has its endpoints already
   --  (Attach_Endpoints). Its position is its own, and its model's reader
   --  is made, opened, and moved there, when it is read.

   type Entry_Reader_Object is
     limited new Reader_Server.Seekable_Reader_Interface with
      record
         Service    : Service_Access;
         Open       : Boolean := False;
         Node       : Node_Id := No_Node;
         Epoch      : Epoch_Number := 0;
         Position   : Size_Type := 0;
         Reader     : File_Reader_Access;
         Identifier : Rose.Objects.Capability_Identifier := 0;
         --  The identifier it had in the version that this one took over
         --  from, which Attach_Restored attaches it with, or 0.
         Next       : Entry_Reader_Access;
      end record;

   overriding function Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Item.Service.Context.all, Item, Readers.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Item.Service.Context.all, Item, Readers.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Item.Service.Context.all, Item,
          Readers.Releasable_Reader_Interface));

   overriding function Seekable_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Item.Service.Context.all, Item, Readers.Seekable_Interface));

   overriding function Seekable_Reader_Cap
     (Item : in out Entry_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Item.Service.Context.all, Item));

   overriding procedure Read
     (Item   : in out Entry_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Release (Item : in out Entry_Reader_Object);

   overriding procedure Seek
     (Item              : in out Entry_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64);
   --  A reader's position is capped at the end of its file (#215).

   function Open_Entry_Reader
     (Service : not null Service_Access;
      File    : Valid_Node_Id)
      return Entry_Reader_Access;
   --  A reader at the start of File, attached. Raises if File can't be
   --  read.

   function Directory_For
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Directory_Access;

   function Entry_For
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Entry_Access;
   --  The object of Node, made and attached if it hasn't one.

   Endpoints_Attached : Boolean := False;
   Endpoint_Directory : aliased Directory_Object;
   Endpoint_Entry     : aliased Entry_Object;
   Endpoint_Reader    : aliased Entry_Reader_Object;
   --  Objects attached for their packages' endpoints, and never given
   --  out (#866). They are of no epoch, so a call to one of them fails.

   procedure Write_Path
     (Stream : not null access Root_Stream_Type'Class;
      Path   : String);

   function Read_Path
     (Stream : not null access Root_Stream_Type'Class)
      return String_Access;

   ----------------------
   -- Attach_Endpoints --
   ----------------------

   procedure Attach_Endpoints
     (Service     : in out Tree_Service'Class;
      With_Reader : Boolean)
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      if Endpoints_Attached then
         raise Program_Error with "the endpoints are already attached";
      end if;
      Endpoints_Attached := True;

      Endpoint_Directory.Service := This;
      Endpoint_Entry.Service := This;
      Endpoint_Reader.Service := This;

      Directory_Server.Attach
        (Service.Context.all, Endpoint_Directory'Access);
      Lines_Server.Attach (Service.Context.all, Endpoint_Entry'Access);
      if With_Reader then
         Reader_Server.Attach
           (Service.Context.all, Endpoint_Reader'Access);
      end if;
   end Attach_Endpoints;

   ---------------------
   -- Attach_Restored --
   ---------------------

   --  The tree's objects are attached again only if the tree still has
   --  them; the caps of the others fail.

   procedure Attach_Restored (Service : in out Tree_Service'Class) is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      if Service.Restored.Is_Empty then
         return;
      end if;

      begin
         Ensure (Service);
         for Object of Service.Restored loop
            declare
               Node : constant Node_Id := Lookup (This, Object.Path.all);
            begin
               if Node = No_Node then
                  null;
               elsif Service.Model.Is_Directory (Node) then
                  if Object.Kind = Restored_Directory then
                     declare
                        Directory : constant Directory_Access :=
                          new Directory_Object'
                            (Service => This,
                             Node    => Node,
                             Epoch   => Service.Epoch);
                     begin
                        Directory_Server.Attach
                          (Service.Context.all, Directory,
                           Object.Identifier);
                        Service.Directory_Map.Insert (Node, Directory);
                     end;
                  end if;
               elsif Object.Kind = Restored_Entry then
                  declare
                     File : constant Entry_Access := new Entry_Object;
                  begin
                     File.Service := This;
                     File.Node := Node;
                     File.Epoch := Service.Epoch;
                     Lines_Server.Attach
                       (Service.Context.all, File, Object.Identifier);
                     Service.Entry_Map.Insert (Node, File);
                  end;
               elsif Object.Kind = Restored_Reader then
                  declare
                     Reader : constant Entry_Reader_Access :=
                       new Entry_Reader_Object;
                     Size   : constant Size_Type :=
                       Service.Model.Size (Node);
                  begin
                     Reader.Service := This;
                     Reader.Open := True;
                     Reader.Node := Node;
                     Reader.Epoch := Service.Epoch;
                     Reader.Position :=
                       (if Object.Position > Rose.Words.Word_64 (Size)
                        then Size
                        else Size_Type (Object.Position));
                     Reader.Identifier := Object.Identifier;
                     Reader.Next := Service.Entry_Readers;
                     Service.Entry_Readers := Reader;
                     Reader_Server.Attach
                       (Service.Context.all, Reader, Object.Identifier);
                  end;
               end if;
            end;
         end loop;
      exception
         when Constraint_Error =>
            null;
      end;
      Service.Restored.Clear;
   end Attach_Restored;

   --------------------
   -- Check_Readable --
   --------------------

   procedure Check_Readable
     (Service : not null Service_Access;
      File    : Valid_Node_Id)
   is
   begin
      if not Service.Model.Readable (File) then
         raise Constraint_Error with Service.Model.Unreadable_Reason (File);
      end if;
   end Check_Readable;

   --------------
   -- Child_Of --
   --------------

   function Child_Of
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Valid_Node_Id
   is
   begin
      if Index > Service.Model.Child_Count (Directory) then
         raise Constraint_Error with "no such entry";
      end if;
      return Service.Model.Child (Directory, Index);
   end Child_Of;

   -------------------
   -- Directory_For --
   -------------------

   function Directory_For
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Directory_Access
   is
   begin
      if Service.Directory_Map.Contains (Node) then
         return Service.Directory_Map.Element (Node);
      end if;

      declare
         Directory : constant Directory_Access :=
           new Directory_Object'
             (Service => Service,
              Node    => Node,
              Epoch   => Service.Epoch);
      begin
         Directory_Server.Attach (Service.Context.all, Directory);
         Service.Directory_Map.Insert (Node, Directory);
         return Directory;
      end;
   end Directory_For;

   ------------
   -- Ensure --
   ------------

   procedure Ensure (Service : in out Tree_Service'Class) is
   begin
      Service.Refresh;
      if Service.Model = null then
         raise Constraint_Error with
           Service.Reason (1 .. Service.Reason_Last);
      end if;
   end Ensure;

   -----------------
   -- Entry_Count --
   -----------------

   function Entry_Count (Service : in out Tree_Service'Class) return Natural
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Count (This, Root_Of (This));
   end Entry_Count;

   -------------------
   -- Entry_Created --
   -------------------

   function Entry_Created
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Time
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Created (This, Root_Of (This), Index);
   end Entry_Created;

   ---------------------
   -- Entry_File_Kind --
   ---------------------

   function Entry_File_Kind
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Interfaces.Files.Directory.File_Kind
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_File_Kind (This, Root_Of (This), Index);
   end Entry_File_Kind;

   ---------------
   -- Entry_For --
   ---------------

   function Entry_For
     (Service : not null Service_Access;
      Node    : Valid_Node_Id)
      return Entry_Access
   is
   begin
      if Service.Entry_Map.Contains (Node) then
         return Service.Entry_Map.Element (Node);
      end if;

      declare
         File : constant Entry_Access := new Entry_Object;
      begin
         File.Service := Service;
         File.Node := Node;
         File.Epoch := Service.Epoch;
         Lines_Server.Attach (Service.Context.all, File);
         Service.Entry_Map.Insert (Node, File);
         return File;
      end;
   end Entry_For;

   ----------------
   -- Entry_Kind --
   ----------------

   function Entry_Kind
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Objects.Endpoint_Id
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Kind_Id (This, Root_Of (This), Index);
   end Entry_Kind;

   -------------------
   -- Entry_Kind_Of --
   -------------------

   function Entry_Kind_Of
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Kind (This, Root_Of (This), Index);
   end Entry_Kind_Of;

   --------------------
   -- Entry_Modified --
   --------------------

   function Entry_Modified
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Time
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Modified (This, Root_Of (This), Index);
   end Entry_Modified;

   ----------------
   -- Entry_Name --
   ----------------

   function Entry_Name
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return String
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Name (This, Root_Of (This), Index);
   end Entry_Name;

   ----------------
   -- Entry_Size --
   ----------------

   function Entry_Size
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Storage_Count
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Size (This, Root_Of (This), Index);
   end Entry_Size;

   ----------------
   -- Find_Entry --
   ----------------

   function Find_Entry
     (Service : in out Tree_Service'Class;
      Name    : String)
      return Natural
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Find (This, Root_Of (This), Name);
   end Find_Entry;

   ------------------
   -- Free_Readers --
   ------------------

   procedure Free_Readers (Service : in out Tree_Service'Class) is
      Reader : Entry_Reader_Access := Service.Entry_Readers;
   begin
      while Reader /= null loop
         if Reader.Reader /= null then
            Free (Reader.Reader);
         end if;
         Reader := Reader.Next;
      end loop;

      if Service.Line_Reader /= null then
         Free (Service.Line_Reader);
      end if;
   end Free_Readers;

   ----------------
   -- Get_Branch --
   ----------------

   function Get_Branch
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Tree_Class
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Branch (This, Root_Of (This), Index);
   end Get_Branch;

   -------------------
   -- Get_Directory --
   -------------------

   function Get_Directory
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Directory_Class
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Directory (This, Root_Of (This), Index);
   end Get_Directory;

   --------------
   -- Get_Leaf --
   --------------

   function Get_Leaf
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Readable_Class
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Leaf (This, Root_Of (This), Index);
   end Get_Leaf;

   --------------
   -- Get_Line --
   --------------

   --  The reader of lines goes on from where it is if it is before the
   --  line in the same block of lines, and otherwise starts from the
   --  index.

   overriding function Get_Line
     (Item  : in out Entry_Object;
      Index : Positive)
      return String
   is
      Service : constant Service_Access := Item.Service;
      Node    : Valid_Node_Id;
      Text    : Byte_Vectors.Vector;
      Ended   : Boolean := False;
      Element : Stream_Element;
      Found   : Boolean;
   begin
      Index_Lines (Item);
      Node := Valid (Service, Item.Node, Item.Epoch);

      if Index > Item.Count then
         raise Constraint_Error with "no such line";
      end if;

      if not Line_Reader_Open (Service)
        or else Service.Line_Node /= Node
        or else Index < Service.Line_Next
        or else Index - Service.Line_Next >= Line_Step
      then
         declare
            Block : constant Positive := (Index - 1) / Line_Step + 1;
         begin
            Open_Line_Reader (Service, Node, Item.Starts.Element (Block));
            Service.Line_Next := (Block - 1) * Line_Step + 1;
         end;
      end if;

      --  If reading fails, the reader of lines is started again.

      Service.Line_Node := No_Node;
      loop
         Next_Byte (Service, Element, Found);
         exit when not Found;
         if Service.Line_Next = Index then
            if Element = Line_Feed then
               Ended := True;
               exit;
            end if;
            Text.Append (Element);
         elsif Element = Line_Feed then
            Service.Line_Next := Service.Line_Next + 1;
         end if;
      end loop;
      Service.Line_Node := Node;
      Service.Line_Next := Index + 1;

      declare
         Length : Natural := Natural (Text.Length);
      begin
         if Ended and then Length > 0
           and then Text.Last_Element = Carriage_Return
         then
            Length := Length - 1;
         end if;

         return Result : String (1 .. Length) do
            for I in Result'Range loop
               Result (I) := Character'Val (Text.Element (I));
            end loop;
         end return;
      end;
   end Get_Line;

   -----------------------
   -- Get_Ordinary_File --
   -----------------------

   function Get_Ordinary_File
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return File_Class
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Ordinary_File (This, Root_Of (This), Index);
   end Get_Ordinary_File;

   ------------------------
   -- Get_Special_Reader --
   ------------------------

   function Get_Special_Reader
     (Service : in out Tree_Service'Class;
      Index   : Positive)
      return Special_Reader_Class
   is
      This : constant Service_Access := Service'Unchecked_Access;
   begin
      return Node_Special_Reader (This, Root_Of (This), Index);
   end Get_Special_Reader;

   -----------------
   -- Index_Lines --
   -----------------

   procedure Index_Lines (Item : in out Entry_Object'Class) is
      Service : constant Service_Access := Item.Service;
      Node    : constant Valid_Node_Id :=
        Valid (Service, Item.Node, Item.Epoch);
      Size    : constant Size_Type := Service.Model.Size (Node);
      Offset  : Size_Type := 0;
      Element : Stream_Element;
      Found   : Boolean;
   begin
      if Item.Indexed then
         return;
      end if;

      Open_Line_Reader (Service, Node, 0);
      Service.Line_Next := 1;
      Item.Starts.Clear;
      Item.Count := 0;
      if Size > 0 then
         Item.Count := 1;
         Item.Starts.Append (0);
         loop
            Next_Byte (Service, Element, Found);
            exit when not Found;
            Offset := Offset + 1;
            if Element = Line_Feed and then Offset < Size then
               Item.Count := Item.Count + 1;
               if Item.Count mod Line_Step = 1 then
                  Item.Starts.Append (Offset);
               end if;
            end if;
         end loop;
      end if;

      Service.Line_Reader.Close;
      Service.Line_Node := No_Node;
      Item.Indexed := True;
   end Index_Lines;

   ----------------
   -- Invalidate --
   ----------------

   procedure Invalidate
     (Service : in out Tree_Service'Class;
      Reason  : String)
   is
   begin
      New_Epoch (Service);
      Service.Model := null;
      Service.Reason_Last := Natural'Min (Reason'Length, Reason_Length);
      Service.Reason (1 .. Service.Reason_Last) :=
        Reason (Reason'First .. Reason'First + Service.Reason_Last - 1);
   end Invalidate;

   ----------------
   -- Line_Count --
   ----------------

   overriding function Line_Count
     (Item : in out Entry_Object)
      return Natural
   is
   begin
      Index_Lines (Item);
      return Item.Count;
   end Line_Count;

   ------------
   -- Lookup --
   ------------

   function Lookup
     (Service : not null Service_Access;
      Path    : String)
      return Node_Id
   is
      Node  : Node_Id := Service.Model.Root;
      First : Positive := Path'First;
   begin
      if Path'Length = 0 then
         return Node;
      end if;

      for Last in Path'Range loop
         if Last = Path'Last or else Path (Last + 1) = '/' then
            if not Service.Model.Is_Directory (Node) then
               return No_Node;
            end if;
            declare
               Index : constant Natural :=
                 Service.Model.Find (Node, Path (First .. Last));
            begin
               if Index = 0 then
                  return No_Node;
               end if;
               Node := Service.Model.Child (Node, Index);
            end;
            First := Last + 2;
         end if;
      end loop;

      return Node;
   end Lookup;

   ---------------
   -- New_Epoch --
   ---------------

   --  The objects of the old epoch are dropped from the maps, and their
   --  readers closed, before the tree they read can be cleared.

   procedure New_Epoch (Service : in out Tree_Service'Class) is
      Reader : Entry_Reader_Access := Service.Entry_Readers;
   begin
      while Reader /= null loop
         if Reader.Reader /= null and then Reader.Reader.Is_Open then
            Reader.Reader.Close;
         end if;
         Reader := Reader.Next;
      end loop;

      if Service.Line_Reader /= null and then Service.Line_Reader.Is_Open
      then
         Service.Line_Reader.Close;
      end if;
      Service.Line_Node := No_Node;

      Service.Directory_Map.Clear;
      Service.Entry_Map.Clear;
      Service.Epoch :=
        (if Service.Epoch = Epoch_Number'Last then 1
         else Service.Epoch + 1);
   end New_Epoch;

   ---------------
   -- Next_Byte --
   ---------------

   procedure Next_Byte
     (Service : not null Service_Access;
      Element : out Stream_Element;
      Found   : out Boolean)
   is
   begin
      if Service.Pending_First > Service.Pending_Last then
         Service.Line_Reader.Read (Service.Pending, Service.Pending_Last);
         Service.Pending_First := Service.Pending'First;
         if Service.Pending_Last < Service.Pending'First then
            Element := 0;
            Found := False;
            return;
         end if;
      end if;

      Element := Service.Pending (Service.Pending_First);
      Service.Pending_First := Service.Pending_First + 1;
      Found := True;
   end Next_Byte;

   -----------------
   -- Node_Branch --
   -----------------

   function Node_Branch
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Class
   is
   begin
      if not Is_Directory (Service, Directory, Index) then
         raise Constraint_Error with "get branch: not a directory";
      end if;

      return Rose.Interfaces.Common.Tree.Client.From_Cap
        (Directory_For
           (Service, Service.Model.Child (Directory, Index)).Tree_Cap);
   end Node_Branch;

   ------------------
   -- Node_Created --
   ------------------

   function Node_Created
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Time
   is
   begin
      return Created_Of (Service, Child_Of (Service, Directory, Index));
   end Node_Created;

   --------------------
   -- Node_Directory --
   --------------------

   function Node_Directory
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Directory_Class
   is
   begin
      if not Is_Directory (Service, Directory, Index) then
         return Rose.Interfaces.Files.Directory.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      return Rose.Interfaces.Files.Directory.Client.From_Cap
        (Directory_For
           (Service, Service.Model.Child (Directory, Index)).Directory_Cap);
   end Node_Directory;

   --------------------
   -- Node_File_Kind --
   --------------------

   function Node_File_Kind
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Kind
   is
   begin
      if Service.Model.Is_Directory (Child_Of (Service, Directory, Index))
      then
         return Rose.Interfaces.Files.Directory.Directory;
      else
         return Rose.Interfaces.Files.Directory.Ordinary_File;
      end if;
   end Node_File_Kind;

   ---------------
   -- Node_Kind --
   ---------------

   function Node_Kind
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Tree_Entry_Kind
   is
   begin
      if Index > Service.Model.Child_Count (Directory) then
         return Rose.Interfaces.Common.Tree.Other;
      elsif Service.Model.Is_Directory
        (Service.Model.Child (Directory, Index))
      then
         return Rose.Interfaces.Common.Tree.Branch;
      else
         return Rose.Interfaces.Common.Tree.Leaf;
      end if;
   end Node_Kind;

   ------------------
   -- Node_Kind_Id --
   ------------------

   function Node_Kind_Id
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Rose.Objects.Endpoint_Id
   is
   begin
      if not Is_File (Service, Directory, Index) then
         raise Constraint_Error with "entry kind: not a file";
      end if;
      return Text_Kind;
   end Node_Kind_Id;

   ---------------
   -- Node_Leaf --
   ---------------

   function Node_Leaf
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Readable_Class
   is
   begin
      if not Is_File (Service, Directory, Index) then
         raise Constraint_Error with "get leaf: not a file";
      end if;

      return Rose.Interfaces.Streams.Readable.Client.From_Cap
        (Entry_For
           (Service, Service.Model.Child (Directory, Index)).Readable_Cap);
   end Node_Leaf;

   -------------------
   -- Node_Modified --
   -------------------

   function Node_Modified
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Time
   is
   begin
      return Modified_Of (Service, Child_Of (Service, Directory, Index));
   end Node_Modified;

   ---------------
   -- Node_Name --
   ---------------

   function Node_Name
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return String
   is
   begin
      if Index > Service.Model.Child_Count (Directory) then
         return "";
      end if;
      return Service.Model.Name (Service.Model.Child (Directory, Index));
   end Node_Name;

   ------------------------
   -- Node_Ordinary_File --
   ------------------------

   function Node_Ordinary_File
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return File_Class
   is
   begin
      if not Is_File (Service, Directory, Index) then
         return Rose.Interfaces.Files.File.Client.From_Cap
           (Rose.Capabilities.Null_Capability);
      end if;

      return Rose.Interfaces.Files.File.Client.From_Cap
        (Entry_For
           (Service, Service.Model.Child (Directory, Index)).File_Cap);
   end Node_Ordinary_File;

   ---------------
   -- Node_Size --
   ---------------

   function Node_Size
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Storage_Count
   is
   begin
      if not Is_File (Service, Directory, Index) then
         return 0;
      end if;
      return Size_Of (Service, Service.Model.Child (Directory, Index));
   end Node_Size;

   -------------------------
   -- Node_Special_Reader --
   -------------------------

   function Node_Special_Reader
     (Service   : not null Service_Access;
      Directory : Valid_Node_Id;
      Index     : Positive)
      return Special_Reader_Class
   is
      pragma Unreferenced (Service, Directory, Index);
   begin
      return raise Constraint_Error with
        "get special reader: not a special file";
   end Node_Special_Reader;

   -----------------------
   -- Open_Entry_Reader --
   -----------------------

   function Open_Entry_Reader
     (Service : not null Service_Access;
      File    : Valid_Node_Id)
      return Entry_Reader_Access
   is
      Reader : Entry_Reader_Access := Service.Entry_Readers;
   begin
      Check_Readable (Service, File);

      while Reader /= null and then Reader.Open loop
         Reader := Reader.Next;
      end loop;

      if Reader = null then
         Reader := new Entry_Reader_Object;
         Reader.Service := Service;
         Reader.Next := Service.Entry_Readers;
         Service.Entry_Readers := Reader;
      end if;

      Reader.Open := True;
      Reader.Node := File;
      Reader.Epoch := Service.Epoch;
      Reader.Position := 0;
      Reader_Server.Attach (Service.Context.all, Reader);
      return Reader;
   end Open_Entry_Reader;

   ----------------------
   -- Open_Line_Reader --
   ----------------------

   procedure Open_Line_Reader
     (Service : not null Service_Access;
      File    : Valid_Node_Id;
      Start   : Size_Type)
   is
   begin
      Check_Readable (Service, File);
      if Line_Reader_Open (Service) then
         Service.Line_Reader.Close;
      end if;
      Service.Line_Node := No_Node;

      if Service.Line_Reader = null then
         Service.Line_Reader := Service.Model.New_Reader;
      end if;
      Service.Line_Reader.Open (File);
      if Start > 0 then
         Service.Line_Reader.Seek (Start);
      end if;
      Service.Line_Node := File;
      Service.Pending_First := Service.Pending'First;
      Service.Pending_Last := Service.Pending'First - 1;
   end Open_Line_Reader;

   -----------------
   -- Open_Reader --
   -----------------

   overriding function Open_Reader
     (Item : in out Entry_Object)
      return Releasable_Reader_Class
   is
      Reader : constant Entry_Reader_Access :=
        Open_Entry_Reader
          (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch));
   begin
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Reader.Releasable_Reader_Cap);
   end Open_Reader;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   overriding function Open_Seekable_Reader
     (Item : in out Entry_Object)
      return Seekable_Reader_Class
   is
      Reader : constant Entry_Reader_Access :=
        Open_Entry_Reader
          (Item.Service, Valid (Item.Service, Item.Node, Item.Epoch));
   begin
      return Readers.Client.From_Cap (Reader.Seekable_Reader_Cap);
   end Open_Seekable_Reader;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Entry_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Service : constant Service_Access := Item.Service;
      Node    : constant Valid_Node_Id :=
        Valid (Service, Item.Node, Item.Epoch);
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      if Item.Reader = null then
         Item.Reader := Service.Model.New_Reader;
      end if;
      if not Item.Reader.Is_Open then
         Item.Reader.Open (Node);
      end if;
      if Item.Reader.Position /= Item.Position then
         Item.Reader.Seek (Item.Position);
      end if;

      Item.Reader.Read (Buffer, Last);
      Item.Position := Item.Reader.Position;
   end Read;

   ---------------
   -- Read_Path --
   ---------------

   function Read_Path
     (Stream : not null access Root_Stream_Type'Class)
      return String_Access
   is
      Length : Natural;
   begin
      Natural'Read (Stream, Length);
      return Path : constant String_Access := new String (1 .. Length) do
         for Ch of Path.all loop
            Character'Read (Stream, Ch);
         end loop;
      end return;
   end Read_Path;

   ---------------------
   -- Read_Tree_State --
   ---------------------

   procedure Read_Tree_State
     (Service : in out Tree_Service'Class;
      Stream  : not null access Ada.Streams.Root_Stream_Type'Class)
   is
      Count : Natural;
   begin
      for Kind in Restored_Kind loop
         Natural'Read (Stream, Count);
         for I in 1 .. Count loop
            declare
               Object : Restored_Object;
            begin
               Object.Kind := Kind;
               Rose.Objects.Capability_Identifier'Read
                 (Stream, Object.Identifier);
               Object.Path := Read_Path (Stream);
               Object.Position := 0;
               if Kind = Restored_Reader then
                  Rose.Words.Word_64'Read (Stream, Object.Position);
               end if;
               Service.Restored.Append (Object);
            end;
         end loop;
      end loop;
   end Read_Tree_State;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the reader.

   overriding procedure Release (Item : in out Entry_Reader_Object) is
   begin
      Item.Open := False;
      if Item.Reader /= null and then Item.Reader.Is_Open then
         Item.Reader.Close;
      end if;
   end Release;

   -------------
   -- Root_Of --
   -------------

   function Root_Of (Service : not null Service_Access) return Valid_Node_Id
   is
   begin
      Ensure (Service.all);
      return Service.Model.Root;
   end Root_Of;

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Item              : in out Entry_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64)
   is
      Service : constant Service_Access := Item.Service;
      Node    : constant Valid_Node_Id :=
        Valid (Service, Item.Node, Item.Epoch);
      Size    : constant Size_Type := Service.Model.Size (Node);
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Item.Position :=
        (if Offset_From_Start > Rose.Words.Word_64 (Size) then Size
         else Size_Type (Offset_From_Start));
   end Seek;

   --------------
   -- Set_Tree --
   --------------

   procedure Set_Tree
     (Service : in out Tree_Service'Class;
      Model   : not null Tree_Access)
   is
   begin
      New_Epoch (Service);
      if Service.Reader_Model /= Model then
         Free_Readers (Service);
         Service.Reader_Model := Model;
      end if;
      Service.Model := Model;
   end Set_Tree;

   -----------
   -- Valid --
   -----------

   function Valid
     (Service  : not null Service_Access;
      Node     : Node_Id;
      Of_Epoch : Epoch_Number)
      return Valid_Node_Id
   is
   begin
      Ensure (Service.all);
      if Node = No_Node or else Of_Epoch /= Service.Epoch then
         raise Constraint_Error with Service.Changed_Reason;
      end if;
      return Node;
   end Valid;

   ----------------
   -- Write_Path --
   ----------------

   procedure Write_Path
     (Stream : not null access Root_Stream_Type'Class;
      Path   : String)
   is
   begin
      Natural'Write (Stream, Path'Length);
      for Ch of Path loop
         Character'Write (Stream, Ch);
      end loop;
   end Write_Path;

   ----------------------
   -- Write_Tree_State --
   ----------------------

   --  The tree's objects of the current epoch, by path, which a restored
   --  server finds again in the tree. Those of older epochs fail already,
   --  so they aren't kept.

   procedure Write_Tree_State
     (Service : in out Tree_Service'Class;
      Stream  : not null access Ada.Streams.Root_Stream_Type'Class)
   is
      Current : constant Boolean := Service.Is_Current;
      Count   : Natural := 0;
      Reader  : Entry_Reader_Access;
   begin
      if not Current then
         Natural'Write (Stream, 0);  --  directories
         Natural'Write (Stream, 0);  --  files
         Natural'Write (Stream, 0);  --  readers
         return;
      end if;

      Natural'Write (Stream, Natural (Service.Directory_Map.Length));
      for Directory of Service.Directory_Map loop
         Rose.Objects.Capability_Identifier'Write
           (Stream,
            Directory_Server.Identifier_Of (Service.Context.all, Directory));
         Write_Path (Stream, Service.Model.Path (Directory.Node));
      end loop;

      Natural'Write (Stream, Natural (Service.Entry_Map.Length));
      for File of Service.Entry_Map loop
         Rose.Objects.Capability_Identifier'Write
           (Stream, Lines_Server.Identifier_Of (Service.Context.all, File));
         Write_Path (Stream, Service.Model.Path (File.Node));
      end loop;

      Reader := Service.Entry_Readers;
      while Reader /= null loop
         if Reader.Open and then Reader.Epoch = Service.Epoch then
            Count := Count + 1;
         end if;
         Reader := Reader.Next;
      end loop;
      Natural'Write (Stream, Count);

      Reader := Service.Entry_Readers;
      while Reader /= null loop
         if Reader.Open and then Reader.Epoch = Service.Epoch then
            Rose.Objects.Capability_Identifier'Write
              (Stream,
               Reader_Server.Identifier_Of (Service.Context.all, Reader));
            Write_Path (Stream, Service.Model.Path (Reader.Node));
            Rose.Words.Word_64'Write
              (Stream, Rose.Words.Word_64 (Reader.Position));
         end if;
         Reader := Reader.Next;
      end loop;
   end Write_Tree_State;

end Read_Only_Trees.Services;
