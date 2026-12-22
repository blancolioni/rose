with Ada.Streams;
with System.Storage_Elements;

with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Counted_File.Server;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;

package body Count_File_Server is

   use Ada.Streams;
   use System.Storage_Elements;

   use type Rose.Words.Word_64;

   package Counted_Server renames Rose.Interfaces.Counted_File.Server;
   package Counted renames Rose.Interfaces.Counted_File;
   package Reader_Server renames
     Rose.Interfaces.Streams.Seekable_Reader.Server;
   package Readers renames Rose.Interfaces.Streams.Seekable_Reader;
   package Reader_Clients renames Readers.Client;

   subtype Releasable_Reader_Class is
     Rose.Interfaces.Streams.Releasable_Reader.Releasable_Reader_Object'Class;
   subtype Seekable_Reader_Class is Readers.Seekable_Reader_Object'Class;
   subtype Time is Rose.Interfaces.Core.Units.Time;

   Context : aliased Rose.Server.Server_Context;

   Source : Rose.Interfaces.Files.File.Client.File_Client;

   Total : Rose.Words.Word_64 := 0;
   --  The bytes that every reader has read.

   type Counted_Object is
     limited new Counted_Server.Counted_File_Interface
   with null record;

   overriding function Readable_Cap
     (Item : in out Counted_Object)
      return Rose.Capabilities.Capability
   is (Counted_Server.Cap_Of (Context, Item, Counted.Readable_Interface));

   overriding function Timestamped_Cap
     (Item : in out Counted_Object)
      return Rose.Capabilities.Capability
   is (Counted_Server.Cap_Of (Context, Item, Counted.Timestamped_Interface));

   overriding function File_Cap
     (Item : in out Counted_Object)
      return Rose.Capabilities.Capability
   is (Counted_Server.Cap_Of (Context, Item, Counted.File_Interface));

   overriding function Counted_File_Cap
     (Item : in out Counted_Object)
      return Rose.Capabilities.Capability
   is (Counted_Server.Cap_Of (Context, Item));

   overriding function Size
     (Item : in out Counted_Object)
      return Storage_Count
   is (Source.Size);

   overriding function Created
     (Item : in out Counted_Object)
      return Time
   is (Source.Created);

   overriding function Modified
     (Item : in out Counted_Object)
      return Time
   is (Source.Modified);

   overriding function Open_Reader
     (Item : in out Counted_Object)
      return Releasable_Reader_Class;

   overriding function Open_Seekable_Reader
     (Item : in out Counted_Object)
      return Seekable_Reader_Class;

   overriding function Bytes_Read
     (Item : in out Counted_Object)
      return Rose.Words.Word_64
   is (Total);

   The_File : aliased Counted_Object;

   --  A reader is a resource, from a pool, which reads the source
   --  through a seekable reader of the source's own.

   type Counting_Reader;

   type Counting_Reader_Access is access Counting_Reader;

   type Counting_Reader is
     limited new Reader_Server.Seekable_Reader_Interface with
      record
         Open   : Boolean := False;
         Client : Reader_Clients.Seekable_Reader_Client;
         Next   : Counting_Reader_Access;
      end record;

   overriding function Reader_Cap
     (Item : in out Counting_Reader)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Counting_Reader)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Counting_Reader)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item, Readers.Releasable_Reader_Interface));

   overriding function Seekable_Cap
     (Item : in out Counting_Reader)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item, Readers.Seekable_Interface));

   overriding function Seekable_Reader_Cap
     (Item : in out Counting_Reader)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Counting_Reader;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Release (Item : in out Counting_Reader);

   overriding procedure Seek
     (Item              : in out Counting_Reader;
      Offset_From_Start : Rose.Words.Word_64);

   Pool : Counting_Reader_Access;

   function New_Reader return Counting_Reader_Access;
   --  A reader on a new seekable reader of the source, attached.

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Source  : Rose.Capabilities.Capability;
      Counted : out Rose.Capabilities.Capability)
   is
   begin
      Rose.Interfaces.Files.File.Client.Open
        (Count_File_Server.Source, Source);
      Counted_Server.Attach (Context, The_File'Access);
      Counted := The_File.Counted_File_Cap;
   end Create_Server;

   ----------------
   -- New_Reader --
   ----------------

   function New_Reader return Counting_Reader_Access is
      Reader : Counting_Reader_Access := Pool;
      Opened : constant Seekable_Reader_Class :=
        Source.Open_Seekable_Reader;
   begin
      while Reader /= null and then Reader.Open loop
         Reader := Reader.Next;
      end loop;

      if Reader = null then
         Reader := new Counting_Reader;
         Reader.Next := Pool;
         Pool := Reader;
      end if;

      Reader.Open := True;
      Reader_Clients.Open (Reader.Client, Opened.Seekable_Reader_Cap);
      Reader_Server.Attach (Context, Reader);
      return Reader;
   end New_Reader;

   -----------------
   -- Open_Reader --
   -----------------

   overriding function Open_Reader
     (Item : in out Counted_Object)
      return Releasable_Reader_Class
   is
      pragma Unreferenced (Item);
      Reader : constant Counting_Reader_Access := New_Reader;
   begin
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Reader.Releasable_Reader_Cap);
   end Open_Reader;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   overriding function Open_Seekable_Reader
     (Item : in out Counted_Object)
      return Seekable_Reader_Class
   is
      pragma Unreferenced (Item);
      Reader : constant Counting_Reader_Access := New_Reader;
   begin
      return Reader_Clients.From_Cap (Reader.Seekable_Reader_Cap);
   end Open_Seekable_Reader;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Counting_Reader;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Item.Client.Read (Buffer, Last);
      if Last >= Buffer'First then
         Total := Total + Rose.Words.Word_64 (Last - Buffer'First + 1);
      end if;
   end Read;

   -------------
   -- Release --
   -------------

   --  Closing the client releases the source's reader. The generated
   --  handler then detaches this one.

   overriding procedure Release (Item : in out Counting_Reader) is
   begin
      if Item.Open then
         Item.Open := False;
         Reader_Clients.Close (Item.Client);
      end if;
   end Release;

   ----------
   -- Seek --
   ----------

   overriding procedure Seek
     (Item              : in out Counting_Reader;
      Offset_From_Start : Rose.Words.Word_64)
   is
   begin
      if not Item.Open then
         raise Constraint_Error with "the reader has been released";
      end if;

      Item.Client.Seek (Offset_From_Start);
   end Seek;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Count_File_Server;
