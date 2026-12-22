with Ada.Streams;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive.Server;
with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;

with Zip_Tree_Service;

package body Zip_View_Server is

   use Ada.Streams;
   use System.Storage_Elements;

   use type Rose.Words.Word_64;

   package Archive_Server renames Rose.Interfaces.Archives.Zip_Archive.Server;
   package Archives renames Rose.Interfaces.Archives.Zip_Archive;
   package Reader_Server renames
     Rose.Interfaces.Streams.Seekable_Reader.Server;
   package Readers renames Rose.Interfaces.Streams.Seekable_Reader;
   package Reader_Clients renames Readers.Client;

   subtype Releasable_Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;
   subtype Seekable_Reader_Class is Readers.Seekable_Reader_Object'Class;
   subtype Tree_Entry_Kind is Rose.Interfaces.Common.Tree.Entry_Kind;
   subtype File_Kind is Rose.Interfaces.Files.Directory.File_Kind;

   Context : aliased Rose.Server.Server_Context;

   Source : Rose.Interfaces.Files.File.Client.File_Client;

   --  The source's bytes change when its time of change or its size does.
   --  Until files are observable (ADR 0061), the view asks for both before
   --  each tree operation (ADR 0074, section 9).

   type Generation_Number is
      record
         Modified : Rose.Interfaces.Core.Units.Time;
         Size     : Storage_Count;
      end record;

   function Source_Generation return Generation_Number;
   --  The source's, which empties the block if it isn't the last one seen.

   function Source_Length return Storage_Count;
   --  The size of the last generation seen, which the tree asks for after
   --  it asks for the generation.

   procedure Read_Bytes
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  The source's bytes, for the tree, through the block.

   procedure Read_Source
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  The source's bytes from Offset, as many as Item holds, or fewer only
   --  if they end first, read through a reader opened for them and
   --  released after.

   --  The tree reads an archive's headers a few bytes at a time, so it is
   --  read through a block of the source's bytes, which is kept until the
   --  tree reads outside it, or the source changes.

   Block_Size : constant := 8192;

   Block       : Stream_Element_Array (1 .. Block_Size);
   Block_Start : Storage_Count := 0;
   Block_Last  : Stream_Element_Offset := 0;
   --  Block (1 .. Block_Last) are the source's bytes from Block_Start.

   Last_Seen : Generation_Number := (0, 0);

   package Tree_Service is
     new Zip_Tree_Service
       (Context           => Context,
        Generation_Number => Generation_Number,
        Generation        => Source_Generation,
        Length            => Source_Length,
        Read_Bytes        => Read_Bytes);

   use Tree_Service;

   --  The view is an object served through Archives.Zip_Archive. Its
   --  bytes, size and times are the source's, and its directory
   --  operations are those of the tree's root.

   type Root_Object is
     limited new Archive_Server.Zip_Archive_Interface
   with null record;

   overriding function Readable_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Readable_Interface));

   overriding function Timestamped_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Timestamped_Interface));

   overriding function File_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item));

   overriding function Tree_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Tree_Interface));

   overriding function Directory_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Directory_Interface));

   overriding function Kinded_Directory_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of
         (Context, Item, Archives.Kinded_Directory_Interface));

   overriding function Archive_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item, Archives.Archive_Interface));

   overriding function Zip_Archive_Cap
     (Item : in out Root_Object)
      return Rose.Capabilities.Capability
   is (Archive_Server.Cap_Of (Context, Item));

   overriding function Size
     (Item : in out Root_Object)
      return Storage_Count
   is (Source.Size);

   overriding function Open_Reader
     (Item : in out Root_Object)
      return Releasable_Reader_Class;

   overriding function Open_Seekable_Reader
     (Item : in out Root_Object)
      return Seekable_Reader_Class;

   overriding function Created
     (Item : in out Root_Object)
      return Time
   is (Source.Created);

   overriding function Modified
     (Item : in out Root_Object)
      return Time
   is (Source.Modified);

   overriding function Entry_Count
     (Item : in out Root_Object)
      return Natural
   is (Node_Count (Root_Node));

   overriding function Entry_Name
     (Item  : in out Root_Object;
      Index : Positive)
      return String
   is (Node_Name (Root_Node, Index));

   overriding function Entry_Kind_Of
     (Item  : in out Root_Object;
      Index : Positive)
      return Tree_Entry_Kind
   is (Node_Kind (Root_Node, Index));

   overriding function Find_Entry
     (Item : in out Root_Object;
      Name : String)
      return Natural
   is (Node_Find (Root_Node, Name));

   overriding function Get_Branch
     (Item  : in out Root_Object;
      Index : Positive)
      return Tree_Class
   is (Node_Branch (Root_Node, Index));

   overriding function Get_Leaf
     (Item  : in out Root_Object;
      Index : Positive)
      return Readable_Class
   is (Node_Leaf (Root_Node, Index));

   overriding function Entry_File_Kind
     (Item  : in out Root_Object;
      Index : Positive)
      return File_Kind
   is (Node_File_Kind (Root_Node, Index));

   overriding function Entry_Size
     (Item  : in out Root_Object;
      Index : Positive)
      return Storage_Count
   is (Node_Size (Root_Node, Index));

   overriding function Entry_Created
     (Item  : in out Root_Object;
      Index : Positive)
      return Time
   is (Node_Created (Root_Node, Index));

   overriding function Entry_Modified
     (Item  : in out Root_Object;
      Index : Positive)
      return Time
   is (Node_Modified (Root_Node, Index));

   overriding function Get_Ordinary_File
     (Item  : in out Root_Object;
      Index : Positive)
      return File_Class
   is (Node_Ordinary_File (Root_Node, Index));

   overriding function Get_Directory
     (Item  : in out Root_Object;
      Index : Positive)
      return Directory_Class
   is (Node_Directory (Root_Node, Index));

   overriding function Get_Special_Reader
     (Item  : in out Root_Object;
      Index : Positive)
      return Special_Reader_Class
   is (Node_Special_Reader (Root_Node, Index));

   overriding function Entry_Kind
     (Item  : in out Root_Object;
      Index : Positive)
      return Rose.Objects.Endpoint_Id
   is (Node_Kind_Id (Root_Node, Index));

   The_Root : aliased Root_Object;

   --  A reader of the view's bytes is a resource, from a pool, served
   --  through the package that serves the tree's readers. It reads the
   --  source directly, not through the block, so it never reads bytes
   --  that the source no longer has.

   type Root_Reader_Object;

   type Root_Reader_Access is access Root_Reader_Object;

   type Root_Reader_Object is
     limited new Reader_Server.Seekable_Reader_Interface with
      record
         Open     : Boolean := False;
         Position : Storage_Count := 0;
         Next     : Root_Reader_Access;
      end record;

   overriding function Reader_Cap
     (Item : in out Root_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Root_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Root_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item, Readers.Releasable_Reader_Interface));

   overriding function Seekable_Cap
     (Item : in out Root_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Seekable_Interface));

   overriding function Seekable_Reader_Cap
     (Item : in out Root_Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Root_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Release (Item : in out Root_Reader_Object);

   overriding procedure Seek
     (Item              : in out Root_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64);
   --  A reader's position is capped at the end of its file (#215).

   Root_Readers : Root_Reader_Access;

   function Open_Root_Reader return Root_Reader_Access;
   --  A reader at the start of the view, attached.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Source : Rose.Capabilities.Capability;
      View   : out Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Files.File.Client.Open
        (Zip_View_Server.Source, Source);
      Archive_Server.Attach (Context, The_Root'Access);
      Attach_Endpoints (With_Reader => True);
      View := The_Root.File_Cap;
   end Create_Server;

   -----------------
   -- Open_Reader --
   -----------------

   --  A sequential reader is reached through the Releasable_Reader
   --  interface of the reader, which has no Seek, as File_Store's is.

   overriding function Open_Reader
     (Item : in out Root_Object)
      return Releasable_Reader_Class
   is
      pragma Unreferenced (Item);
      Reader : constant Root_Reader_Access := Open_Root_Reader;
   begin
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Reader.Releasable_Reader_Cap);
   end Open_Reader;

   ----------------------
   -- Open_Root_Reader --
   ----------------------

   function Open_Root_Reader return Root_Reader_Access is
      Reader : Root_Reader_Access := Root_Readers;
   begin
      while Reader /= null and then Reader.Open loop
         Reader := Reader.Next;
      end loop;

      if Reader = null then
         Reader := new Root_Reader_Object;
         Reader.Next := Root_Readers;
         Root_Readers := Reader;
      end if;

      Reader.Open := True;
      Reader.Position := 0;
      Reader_Server.Attach (Context, Reader);
      return Reader;
   end Open_Root_Reader;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   overriding function Open_Seekable_Reader
     (Item : in out Root_Object)
      return Seekable_Reader_Class
   is
      pragma Unreferenced (Item);
      Reader : constant Root_Reader_Access := Open_Root_Reader;
   begin
      return Reader_Clients.From_Cap (Reader.Seekable_Reader_Cap);
   end Open_Seekable_Reader;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Root_Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Read_Source (Item.Position, Buffer, Last);
      Item.Position := Item.Position + Storage_Count (Last - Buffer'First + 1);
   end Read;

   ----------------
   -- Read_Bytes --
   ----------------

   procedure Read_Bytes
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Next      : Stream_Element_Offset := Item'First;
      At_Offset : Storage_Count := Offset;
   begin
      while Next <= Item'Last loop
         if At_Offset < Block_Start
           or else At_Offset >= Block_Start + Storage_Count (Block_Last)
         then
            Block_Start := At_Offset - At_Offset mod Block_Size;
            Block_Last := 0;
            Read_Source (Block_Start, Block, Block_Last);
            exit when
              At_Offset >= Block_Start + Storage_Count (Block_Last);
         end if;

         declare
            From  : constant Stream_Element_Offset :=
              Stream_Element_Offset (At_Offset - Block_Start) + 1;
            Count : constant Stream_Element_Offset :=
              Stream_Element_Offset'Min
                (Block_Last - From + 1, Item'Last - Next + 1);
         begin
            Item (Next .. Next + Count - 1) :=
              Block (From .. From + Count - 1);
            Next := Next + Count;
            At_Offset := At_Offset + Storage_Count (Count);
         end;
      end loop;
      Last := Next - 1;
   end Read_Bytes;

   -----------------
   -- Read_Source --
   -----------------

   procedure Read_Source
     (Offset : Storage_Count;
      Item   : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Opened : Seekable_Reader_Class := Source.Open_Seekable_Reader;
      Next   : Stream_Element_Offset := Item'First;
      Got    : Stream_Element_Offset;
   begin
      begin
         Opened.Seek (Rose.Words.Word_64 (Offset));
         while Next <= Item'Last loop
            Opened.Read (Item (Next .. Item'Last), Got);
            exit when Got < Next;
            Next := Got + 1;
         end loop;
      exception
         when others =>
            Reader_Clients.Close
              (Reader_Clients.Seekable_Reader_Client (Opened));
            raise;
      end;
      Reader_Clients.Close (Reader_Clients.Seekable_Reader_Client (Opened));
      Last := Next - 1;
   end Read_Source;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the reader.

   overriding procedure Release (Item : in out Root_Reader_Object) is
   begin
      Item.Open := False;
   end Release;

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Item              : in out Root_Reader_Object;
      Offset_From_Start : Rose.Words.Word_64)
   is
      Size : constant Storage_Count := Source.Size;
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Item.Position :=
        (if Offset_From_Start > Rose.Words.Word_64 (Size) then Size
         else Storage_Count (Offset_From_Start));
   end Seek;

   -----------------------
   -- Source_Generation --
   -----------------------

   function Source_Generation return Generation_Number is
      Current : constant Generation_Number :=
        (Modified => Source.Modified, Size => Source.Size);
   begin
      if Current /= Last_Seen then
         Block_Last := 0;
         Last_Seen := Current;
      end if;
      return Current;
   end Source_Generation;

   -------------------
   -- Source_Length --
   -------------------

   function Source_Length return Storage_Count is
   begin
      return Last_Seen.Size;
   end Source_Length;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Zip_View_Server;
