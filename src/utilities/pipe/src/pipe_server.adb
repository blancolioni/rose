with Ada.Containers.Vectors;
with Ada.Streams;

with Rose.Server;

with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Server;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Server;

package body Pipe_Server is

   use Ada.Streams;

   package Reader_Server renames
     Rose.Interfaces.Streams.Releasable_Reader.Server;

   package Writer_Server renames
     Rose.Interfaces.Streams.Releasable_Writer.Server;

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Stream_Element);

   Context : aliased Rose.Server.Server_Context;

   Held : Byte_Vectors.Vector;
   Head : Positive := 1;
   --  The bytes written and not yet read are Held (Head .. Held.Last).
   --  Reading moves Head on, and the bytes before it are dropped once
   --  they are most of Held.

   Writer_Gone : Boolean := False;
   --  The writer was released: the stream ends once Held is read.

   Reader_Gone : Boolean := False;
   --  The reader was released: the pipe is closed.

   function Used return Natural
   is (Natural (Held.Length) - (Head - 1));
   --  How many bytes are held and not yet read.

   procedure Take
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
     with Pre => Used > 0;
   --  Move as many held bytes as Buffer holds, or as are held, into it.

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with null record;

   overriding function Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Writer_Interface));

   overriding function Resource_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Resource_Interface));

   overriding function Releasable_Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Context, Item));

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array);
   --  Hold Buffer, if it fits, and let a waiting read have it. Otherwise
   --  wait until the reader has made room.

   overriding procedure Release (Item : in out Writer_Object);
   --  End the stream. A read that is waiting on an empty pipe then
   --  returns nothing. The generated handler then detaches the writer.

   type Reader_Object is
     limited new Reader_Server.Releasable_Reader_Interface with null record;

   overriding function Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  Give the bytes held, as many as fit, and let a waiting write go on.
   --  With nothing held, return nothing if the stream has ended, and
   --  wait for a write otherwise.

   overriding procedure Release (Item : in out Reader_Object);
   --  Close the pipe: drop what is held, and detach the writer, so that a
   --  write that is waiting fails with Closed, and a later one fails too.
   --  The generated handler then detaches the reader.

   The_Writer : aliased Writer_Object;
   The_Reader : aliased Reader_Object;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Input  : out Rose.Capabilities.Capability;
      Output : out Rose.Capabilities.Capability)
   is
   begin
      Writer_Server.Attach (Context, The_Writer'Access);
      Reader_Server.Attach (Context, The_Reader'Access);
      Input := The_Writer.Releasable_Writer_Cap;
      Output := The_Reader.Releasable_Reader_Cap;
   end Create_Server;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
   begin
      if Used > 0 then
         Take (Buffer, Last);

         --  A write that didn't fit may fit now.

         Rose.Server.Unblock_Endpoint
           (Context, Rose.Interfaces.Streams.Releasable_Writer.Write_Endpoint);
      else
         Buffer := (others => 0);
         Last := Buffer'First - 1;
         if not Writer_Gone then
            Rose.Server.Block_Current_Request (Context);
         end if;
      end if;
   end Read;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Writer_Object) is
      pragma Unreferenced (Item);
   begin
      Writer_Gone := True;

      --  A read waiting on an empty pipe now returns nothing.

      Rose.Server.Unblock_Endpoint
        (Context, Rose.Interfaces.Streams.Releasable_Reader.Read_Endpoint);
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Reader_Object) is
      pragma Unreferenced (Item);
   begin
      Reader_Gone := True;
      Held.Clear;
      Head := 1;

      --  Detaching the writer fails the writes that are waiting with
      --  Closed (Rose.Server.Close_Deferred_Calls), and a later write
      --  finds no writer.

      if not Writer_Gone then
         Writer_Gone := True;
         Writer_Server.Detach (Context, The_Writer'Access);
      end if;
   end Release;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------
   -- Take --
   ----------

   procedure Take
     (Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Count : constant Natural := Natural'Min (Buffer'Length, Used);
   begin
      Buffer := (others => 0);
      for I in 1 .. Count loop
         Buffer (Buffer'First + Stream_Element_Offset (I - 1)) :=
           Held (Head + I - 1);
      end loop;
      Last := Buffer'First + Stream_Element_Offset (Count) - 1;
      Head := Head + Count;

      if Used = 0 then
         Held.Clear;
         Head := 1;
      elsif Head > Capacity / 2 and then Head > Natural (Held.Length) / 2
      then
         Held.Delete_First (Ada.Containers.Count_Type (Head - 1));
         Head := 1;
      end if;
   end Take;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      if Reader_Gone then
         raise Program_Error with "the pipe is closed";
      elsif Used = 0 or else Used + Buffer'Length <= Capacity then
         for Byte of Buffer loop
            Held.Append (Byte);
         end loop;

         --  A read waiting on an empty pipe can have it.

         if Buffer'Length > 0 then
            Rose.Server.Unblock_Endpoint
              (Context,
               Rose.Interfaces.Streams.Releasable_Reader.Read_Endpoint);
         end if;
      else
         Rose.Server.Block_Current_Request (Context);
      end if;
   end Write;

end Pipe_Server;
