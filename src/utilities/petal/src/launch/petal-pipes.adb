with Rose.Pipe_Buffers;
with Rose.Server;

with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Server;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Server;

with Petal.Serving;

package body Petal.Pipes is

   use Ada.Streams;

   package Reader_Server renames
     Rose.Interfaces.Streams.Releasable_Reader.Server;

   package Writer_Server renames
     Rose.Interfaces.Streams.Releasable_Writer.Server;

   subtype Pipe_Index is Pipe_Id range 1 .. Max_Pipes;

   type Boolean_Array is array (Pipe_Index) of Boolean;

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with
      record
         Index : Pipe_Id := No_Pipe;
      end record;

   overriding function Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Petal.Serving.Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Writer_Interface));

   overriding function Resource_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of
         (Petal.Serving.Context, Item,
          Rose.Interfaces.Streams.Releasable_Writer.Resource_Interface));

   overriding function Releasable_Writer_Cap
     (Item : in out Writer_Object)
      return Rose.Capabilities.Capability
   is (Writer_Server.Cap_Of (Petal.Serving.Context, Item));

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array);
   --  Hold Buffer, if it fits, and let a waiting read have it. Otherwise
   --  wait until the reader has made room.

   overriding procedure Release (Item : in out Writer_Object);
   --  End the stream. A read that is waiting on an empty pipe then
   --  returns nothing. The generated handler then detaches the writer.

   type Reader_Object is
     limited new Reader_Server.Releasable_Reader_Interface with
      record
         Index : Pipe_Id := No_Pipe;
      end record;

   overriding function Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Petal.Serving.Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Petal.Serving.Context, Item,
          Rose.Interfaces.Streams.Releasable_Reader.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Petal.Serving.Context, Item));

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);
   --  Give the bytes held, as many as fit, and let a waiting write go on.
   --  With nothing held, return nothing if the stream has ended, and
   --  wait for a write otherwise.

   overriding procedure Release (Item : in out Reader_Object);
   --  Close the pipe. The generated handler then detaches the reader.

   type Pipe_Record is limited
      record
         In_Use          : Boolean := False;
         Buffer          : Rose.Pipe_Buffers.Pipe_Buffer;
         Writer_Attached : Boolean := False;
         Reader_Attached : Boolean := False;
         --  Petal serves the end: it hasn't been released, nor
         --  detached.
         End_Pending     : Boolean := False;
         Close_Pending   : Boolean := False;
         Discard_Pending : Boolean := False;
         --  End_Input, Close_Reader or Discard was called, and the server
         --  task is to finish it (Serve_Pending).
      end record;

   Pipes   : array (Pipe_Index) of Pipe_Record;
   Writers : array (Pipe_Index) of aliased Writer_Object;
   Readers : array (Pipe_Index) of aliased Reader_Object;

   Unblock_Pending : Boolean := False
     with Atomic;
   --  Write or End_Input changed a pipe: the server task is to run the
   --  deferred reads and writes again.

   protected Gates is
      procedure Open (Pipe : Pipe_Index);
      --  Something was read from Pipe, or its reader has gone: a Write
      --  that waits checks again.
      procedure Shut (Pipe : Pipe_Index);
      --  A Write is about to wait for Pipe.
      entry Wait (Pipe_Index);
      --  Wait until Open.
   private
      Room : Boolean_Array := (others => True);
   end Gates;

   procedure Close_Now (Index : Pipe_Index);
   --  In the server task: the reader has gone. Drop what is held, and
   --  detach the writer, so that a write that is waiting fails with
   --  Closed (Rose.Server.Close_Deferred_Calls), and a later one finds no
   --  writer.

   procedure Serve_Pending;
   --  In the server task, the stream hook: finish what Close_Reader and
   --  Discard began.

   ---------------
   -- Close_Now --
   ---------------

   procedure Close_Now (Index : Pipe_Index) is
      P : Pipe_Record renames Pipes (Index);
   begin
      P.Buffer.Close;
      Gates.Open (Index);
      if P.Writer_Attached then
         P.Writer_Attached := False;
         Writer_Server.Detach (Petal.Serving.Context, Writers (Index)'Access);
      end if;
   end Close_Now;

   ------------------
   -- Close_Reader --
   ------------------

   procedure Close_Reader (Pipe : Pipe_Id) is
   begin
      Pipes (Pipe).Close_Pending := True;
      Petal.Serving.Wake_Streams;
   end Close_Reader;

   ------------
   -- Create --
   ------------

   procedure Create
     (Pipe          : out Pipe_Id;
      Write         : out Rose.Capabilities.Capability;
      Write_Release : out Rose.Capabilities.Capability;
      Read          : out Rose.Capabilities.Capability;
      Read_Release  : out Rose.Capabilities.Capability)
   is
      Writer : Rose.Interfaces.Streams.Releasable_Writer.Client
        .Releasable_Writer_Client;
      Reader : Rose.Interfaces.Streams.Releasable_Reader.Client
        .Releasable_Reader_Client;
   begin
      Pipe := No_Pipe;
      Write := Rose.Capabilities.Null_Capability;
      Write_Release := Rose.Capabilities.Null_Capability;
      Read := Rose.Capabilities.Null_Capability;
      Read_Release := Rose.Capabilities.Null_Capability;

      for Index in Pipe_Index loop
         if not Pipes (Index).In_Use then
            Pipe := Index;
            exit;
         end if;
      end loop;

      if Pipe = No_Pipe then
         return;
      end if;

      declare
         P : Pipe_Record renames Pipes (Pipe);
      begin
         P.In_Use := True;
         P.Buffer.Reset;
         P.End_Pending := False;
         P.Close_Pending := False;
         P.Discard_Pending := False;
         Writers (Pipe).Index := Pipe;
         Readers (Pipe).Index := Pipe;
         Writer_Server.Attach (Petal.Serving.Context, Writers (Pipe)'Access);
         Reader_Server.Attach (Petal.Serving.Context, Readers (Pipe)'Access);
         P.Writer_Attached := True;
         P.Reader_Attached := True;

         --  Opening an interface cap gives new caps of its subprograms,
         --  which are petal's; the interface caps stay the server's.

         Writer.Open (Writers (Pipe).Releasable_Writer_Cap);
         Reader.Open (Readers (Pipe).Releasable_Reader_Cap);
         Write := Writer.Get_Write_Cap;
         Write_Release := Writer.Get_Release_Cap;
         Read := Reader.Get_Read_Cap;
         Read_Release := Reader.Get_Release_Cap;
      end;
   end Create;

   -------------
   -- Discard --
   -------------

   procedure Discard (Pipe : Pipe_Id) is
   begin
      Pipes (Pipe).Discard_Pending := True;
      Petal.Serving.Wake_Streams;
   end Discard;

   ---------------
   -- End_Input --
   ---------------

   procedure End_Input
     (Pipe   : Pipe_Id;
      Closed : out Boolean)
   is
      P : Pipe_Record renames Pipes (Pipe);
   begin
      Closed := P.Buffer.Closed or else P.Buffer.Ended;
      if not P.Buffer.Ended then
         P.Buffer.End_Stream;
      end if;
      P.End_Pending := True;
      Unblock_Pending := True;
      Petal.Serving.Wake_Streams;
   end End_Input;

   -----------
   -- Gates --
   -----------

   protected body Gates is

      ----------
      -- Open --
      ----------

      procedure Open (Pipe : Pipe_Index) is
      begin
         Room (Pipe) := True;
      end Open;

      ----------
      -- Shut --
      ----------

      procedure Shut (Pipe : Pipe_Index) is
      begin
         Room (Pipe) := False;
      end Shut;

      ----------
      -- Wait --
      ----------

      entry Wait (for Pipe in Pipe_Index) when Room (Pipe) is
      begin
         null;
      end Wait;

   end Gates;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      P : Pipe_Record renames Pipes (Item.Index);
   begin
      if P.Buffer.Used > 0 then
         P.Buffer.Take (Buffer, Last);

         --  A write that didn't fit may fit now, whether it came through
         --  the writer, or is a task's of petal's own (Write).

         Gates.Open (Item.Index);

         Rose.Server.Unblock_Endpoint
           (Petal.Serving.Context,
            Rose.Interfaces.Streams.Releasable_Writer.Write_Endpoint);
      else
         Buffer := (others => 0);
         Last := Buffer'First - 1;
         if not P.Buffer.Ended then
            Rose.Server.Block_Current_Request (Petal.Serving.Context);
         end if;
      end if;
   end Read;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Writer_Object) is
      P : Pipe_Record renames Pipes (Item.Index);
   begin
      P.Buffer.End_Stream;
      P.Writer_Attached := False;

      --  A read waiting on an empty pipe now returns nothing.

      Rose.Server.Unblock_Endpoint
        (Petal.Serving.Context,
         Rose.Interfaces.Streams.Releasable_Reader.Read_Endpoint);
   end Release;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Reader_Object) is
   begin
      Pipes (Item.Index).Reader_Attached := False;
      Close_Now (Item.Index);
   end Release;

   -------------------
   -- Serve_Pending --
   -------------------

   procedure Serve_Pending is
   begin
      for Index in Pipe_Index loop
         declare
            P : Pipe_Record renames Pipes (Index);
         begin
            if P.In_Use and then P.End_Pending then
               P.End_Pending := False;
               if P.Writer_Attached then
                  P.Writer_Attached := False;
                  Writer_Server.Detach
                    (Petal.Serving.Context, Writers (Index)'Access);
               end if;
            end if;

            if P.In_Use and then P.Close_Pending then
               P.Close_Pending := False;
               if P.Reader_Attached then
                  P.Reader_Attached := False;
                  Reader_Server.Detach
                    (Petal.Serving.Context, Readers (Index)'Access);
               end if;
               Close_Now (Index);
            end if;

            if P.In_Use and then P.Discard_Pending then
               P.Discard_Pending := False;
               if P.Reader_Attached then
                  P.Reader_Attached := False;
                  Reader_Server.Detach
                    (Petal.Serving.Context, Readers (Index)'Access);
               end if;
               if P.Writer_Attached then
                  P.Writer_Attached := False;
                  Writer_Server.Detach
                    (Petal.Serving.Context, Writers (Index)'Access);
               end if;
               P.Buffer.Reset;
               Gates.Open (Index);
               P.In_Use := False;
            end if;
         end;
      end loop;

      if Unblock_Pending then
         Unblock_Pending := False;
         Rose.Server.Unblock_Endpoint
           (Petal.Serving.Context,
            Rose.Interfaces.Streams.Releasable_Reader.Read_Endpoint);
         Rose.Server.Unblock_Endpoint
           (Petal.Serving.Context,
            Rose.Interfaces.Streams.Releasable_Writer.Write_Endpoint);
      end if;
   end Serve_Pending;

   -----------
   -- Write --
   -----------

   procedure Write
     (Pipe   : Pipe_Id;
      Bytes  : Stream_Element_Array;
      Closed : out Boolean)
   is
      P : Pipe_Record renames Pipes (Pipe);
   begin
      loop
         if not P.In_Use or else P.Buffer.Closed or else P.Buffer.Ended
         then
            Closed := True;
            return;
         elsif P.Buffer.Fits (Bytes'Length) then
            P.Buffer.Put (Bytes);
            Closed := False;
            if Bytes'Length > 0 then
               Unblock_Pending := True;
               Petal.Serving.Wake_Streams;
            end if;
            return;
         end if;

         --  Threads switch only when one blocks (Rose.Threads), so the
         --  reader can't make room between Shut and Wait.

         Gates.Shut (Pipe);
         Gates.Wait (Pipe);
      end loop;
   end Write;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      P : Pipe_Record renames Pipes (Item.Index);
   begin
      if P.Buffer.Closed then
         raise Program_Error with "the pipe is closed";
      elsif P.Buffer.Fits (Buffer'Length) then
         P.Buffer.Put (Buffer);

         --  A read waiting on an empty pipe can have it.

         if Buffer'Length > 0 then
            Rose.Server.Unblock_Endpoint
              (Petal.Serving.Context,
               Rose.Interfaces.Streams.Releasable_Reader.Read_Endpoint);
         end if;
      else
         Rose.Server.Block_Current_Request (Petal.Serving.Context);
      end if;
   end Write;

begin
   Petal.Serving.Add_Stream_Hook (Serve_Pending'Access);
end Petal.Pipes;
