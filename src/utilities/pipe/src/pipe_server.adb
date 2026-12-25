with Ada.Streams;

with Rose.Pipe_Buffers;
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

   Context : aliased Rose.Server.Server_Context;

   Held : Rose.Pipe_Buffers.Pipe_Buffer;
   --  The bytes written and not yet read (#2054: petal's pipes use the
   --  same buffer).

   Writer_Attached : Boolean := True;
   --  The writer is attached: neither end has been released.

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
      if Held.Used > 0 then
         Held.Take (Buffer, Last);

         --  A write that didn't fit may fit now.

         Rose.Server.Unblock_Endpoint
           (Context, Rose.Interfaces.Streams.Releasable_Writer.Write_Endpoint);
      else
         Buffer := (others => 0);
         Last := Buffer'First - 1;
         if not Held.Ended then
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
      Held.End_Stream;
      Writer_Attached := False;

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
      Held.Close;

      --  Detaching the writer fails the writes that are waiting with
      --  Closed (Rose.Server.Close_Deferred_Calls), and a later write
      --  finds no writer.

      if Writer_Attached then
         Writer_Attached := False;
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

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      if Held.Closed then
         raise Program_Error with "the pipe is closed";
      elsif Held.Fits (Buffer'Length) then
         Held.Put (Buffer);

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
