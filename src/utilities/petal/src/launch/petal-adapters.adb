with Ada.Containers.Vectors;
with Ada.Streams;
with System.Storage_Elements;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Server;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Invocation;
with Rose.Lists.Renderers;
with Rose.Server;
with Rose.System_Calls;

with Petal.Serving;

package body Petal.Adapters is

   use type Petal.Pipes.Pipe_Id;

   use Ada.Streams;
   use System.Storage_Elements;
   use type Ada.Containers.Count_Type;
   use type Rose.Capabilities.Capability;

   package Writer_Server renames
     Rose.Interfaces.Streams.Releasable_Writer.Server;

   subtype Adapter_Index is Adapter_Id range 1 .. Max_Adapters;

   Queue_Limit : constant := 16 * 1024;
   --  The bytes that an adapter queues before a write waits. A write is
   --  taken whenever the queue is empty, however long it is.

   Text_Chunk : constant := 4096;
   --  The most text written to the output at once.

   package Byte_Vectors is
     new Ada.Containers.Vectors
       (Positive, Storage_Element, System.Storage_Elements."=");

   type Slot_State is (Free, Assigned, Running, Done);
   --  Free: the adapter can be started. Assigned: its task can take it.
   --  Running: its task renders what is written. Done: its task has
   --  written the rest and released the output, and Finish can end it.

   type Byte_Queues is array (Adapter_Index) of Byte_Vectors.Vector;
   type State_Array is array (Adapter_Index) of Slot_State;
   type Flag_Array is array (Adapter_Index) of Boolean;

   protected Slots is

      procedure Claim (Adapter : out Adapter_Id);
      --  Reserve a free adapter, or set Adapter to No_Adapter.

      procedure Assign (Adapter : Adapter_Index);
      --  The adapter is ready for its task.

      entry Next (Adapter_Index);
      --  For an adapter's task: wait until the adapter is assigned.

      procedure Put
        (Adapter  : Adapter_Index;
         Bytes    : Stream_Element_Array;
         Accepted : out Boolean);
      --  Queue Bytes, if the queue is empty or they fit; otherwise the
      --  write is to wait, and Accepted is False.

      entry Take (Adapter_Index)
        (Bytes : out Byte_Vectors.Vector;
         Ended : out Boolean;
         Wake  : out Boolean);
      --  For an adapter's task: wait for bytes, or the list's end, and
      --  take what is queued. Ended once the list has ended and nothing
      --  is left; Wake if a write is waiting for room.

      procedure End_Input (Adapter : Adapter_Index);
      --  The list has ended.

      procedure Finish (Adapter : Adapter_Index);
      --  For an adapter's task: the rest is written.

      entry Wait_Done (Adapter_Index);
      --  Wait until the adapter's task is done.

      procedure Free (Adapter : Adapter_Index);

   private
      State   : State_Array := (others => Free);
      Queued  : Byte_Queues;
      Ending  : Flag_Array := (others => False);
      Waiting : Flag_Array := (others => False);
   end Slots;

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with
      record
         Index : Adapter_Index := 1;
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
   --  In the server task: queue Buffer, or defer the call until there is
   --  room.

   overriding procedure Release (Item : in out Writer_Object);
   --  End the list. Petal keeps the Release cap, and Finish ends the list
   --  itself, so this is only for a caller that releases anyway.

   type Adapter_Record is
      record
         Renderer    : Rose.Lists.Renderers.Renderer;
         Output      : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
         Release     : Rose.Capabilities.Capability :=
                         Rose.Capabilities.Null_Capability;
         Owns_Caps   : Boolean := False;
         Pipe        : Petal.Pipes.Pipe_Id := Petal.Pipes.No_Pipe;
         Out_Failed  : Boolean := False;
         Error_Shown : Boolean := False;
         Closed      : Boolean := False;
         Client      : Rose.Interfaces.Streams.Releasable_Writer.Client
                         .Releasable_Writer_Client;
         --  Petal's caps of the adapter: its Write, which the command
         --  gets, and its Release.
      end record;

   Adapters : array (Adapter_Index) of Adapter_Record;
   Objects  : array (Adapter_Index) of aliased Writer_Object;

   task type Output_Task (Index : Adapter_Index)
     with Storage_Size => 64 * 1024;
   --  An adapter's task: it renders what is written, writes the text to
   --  the output, and, when the list ends, releases the output.

   type Output_Task_Access is access Output_Task;

   Tasks : array (Adapter_Index) of Output_Task_Access := (others => null);

   procedure Emit (Adapter : Adapter_Index);
   --  Write the text that the renderer has made to the output, after the
   --  renderer's error, if it has one and hasn't shown it.

   procedure Put_Text
     (Adapter : Adapter_Index;
      Text    : String);
   --  Write Text to the output, unless a write has failed already.

   procedure Run (Adapter : Adapter_Index);
   --  The work of an adapter's task, until the list has ended and the
   --  output is released.

   procedure Unblock_Writes;
   --  In the server task: run the deferred writes again.

   ----------
   -- Emit --
   ----------

   procedure Emit (Adapter : Adapter_Index) is
      A : Adapter_Record renames Adapters (Adapter);
   begin
      if not A.Error_Shown and then A.Renderer.Error /= "" then
         A.Error_Shown := True;
         Put_Text (Adapter, "petal: " & A.Renderer.Error & ASCII.LF);
      end if;
      if A.Renderer.Has_Output then
         Put_Text (Adapter, A.Renderer.Take_Output);
      end if;
   end Emit;

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Adapter : Adapter_Id;
      Closed  : out Boolean)
   is
      A : Adapter_Record renames Adapters (Adapter);
   begin
      Slots.End_Input (Adapter);
      Slots.Wait_Done (Adapter);
      Closed := A.Closed;

      --  A write that waits still, as one the command made after petal
      --  gave up on it, fails: the adapter is gone.

      Writer_Server.Detach (Petal.Serving.Context, Objects (Adapter)'Access);
      A.Client.Forget;
      Slots.Free (Adapter);
   end Finish;

   --------------
   -- Put_Text --
   --------------

   procedure Put_Text
     (Adapter : Adapter_Index;
      Text    : String)
   is
      A      : Adapter_Record renames Adapters (Adapter);
      Writer : Rose.Interfaces.Streams.Writer.Client.Writer_Client;
      Next   : Natural := Text'First;
   begin
      if A.Out_Failed or else Text'Length = 0 then
         return;
      end if;

      if A.Pipe /= Petal.Pipes.No_Pipe then
         while Next <= Text'Last and then not A.Out_Failed loop
            declare
               Last  : constant Natural :=
                 Natural'Min (Next + Text_Chunk - 1, Text'Last);
               Bytes : Stream_Element_Array
                 (1 .. Stream_Element_Offset (Last - Next + 1));
            begin
               for I in Bytes'Range loop
                  Bytes (I) :=
                    Character'Pos (Text (Next + Natural (I) - 1));
               end loop;
               Petal.Pipes.Write (A.Pipe, Bytes, A.Out_Failed);
            end;
            Next := Next + Text_Chunk;
         end loop;
         return;
      end if;

      Writer.Open_Cap_Set (A.Output);
      while Next <= Text'Last loop
         declare
            Last  : constant Natural :=
              Natural'Min (Next + Text_Chunk - 1, Text'Last);
            Bytes : Stream_Element_Array
              (1 .. Stream_Element_Offset (Last - Next + 1));
         begin
            for I in Bytes'Range loop
               Bytes (I) :=
                 Character'Pos (Text (Next + Natural (I) - 1));
            end loop;
            Writer.Write (Bytes);
         end;
         Next := Next + Text_Chunk;
      end loop;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         A.Out_Failed := True;
   end Put_Text;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Writer_Object) is
   begin
      Slots.End_Input (Item.Index);
   end Release;

   ---------
   -- Run --
   ---------

   procedure Run (Adapter : Adapter_Index) is
      A     : Adapter_Record renames Adapters (Adapter);
      Bytes : Byte_Vectors.Vector;
      Ended : Boolean;
      Wake  : Boolean;
   begin
      loop
         Slots.Take (Adapter) (Bytes, Ended, Wake);
         if Wake then
            Petal.Serving.Wake_Streams;
         end if;
         if Bytes.Length > 0 then
            declare
               Data : Storage_Array (1 .. Storage_Offset (Bytes.Length));
            begin
               for I in Data'Range loop
                  Data (I) := Bytes (Positive (I));
               end loop;
               A.Renderer.Write (Data);
            end;
            Emit (Adapter);
         end if;
         exit when Ended;
      end loop;

      A.Renderer.Finish;
      Emit (Adapter);

      --  The output's writer is released once the text is all written, so
      --  that the stage after the pipe reads it to the end. A release
      --  that fails means that the stream is gone already (ADR 0055,
      --  section 4).

      A.Closed := A.Out_Failed;
      if A.Pipe /= Petal.Pipes.No_Pipe then
         declare
            Closed : Boolean;
         begin
            Petal.Pipes.End_Input (A.Pipe, Closed);
            A.Closed := A.Closed or else Closed;
         end;
      elsif A.Release /= Rose.Capabilities.Null_Capability then
         declare
            Params : aliased Rose.Invocation.Invocation_Record;
         begin
            Rose.System_Calls.Initialize_Send (Params, A.Release);
            Rose.System_Calls.Invoke_Capability (Params);
            A.Closed := Params.Control.Flags (Rose.Invocation.Error);
         end;
      end if;
      if A.Owns_Caps then
         Rose.System_Calls.Delete_Cap (A.Output);
         if A.Release /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (A.Release);
         end if;
      end if;
   end Run;

   -----------
   -- Slots --
   -----------

   protected body Slots is

      ------------
      -- Assign --
      ------------

      procedure Assign (Adapter : Adapter_Index) is
      begin
         Queued (Adapter).Clear;
         Ending (Adapter) := False;
         Waiting (Adapter) := False;
         State (Adapter) := Assigned;
      end Assign;

      -----------
      -- Claim --
      -----------

      procedure Claim (Adapter : out Adapter_Id) is
      begin
         Adapter := No_Adapter;
         for Index in State'Range loop
            if State (Index) = Free then
               State (Index) := Done;
               Adapter := Index;
               return;
            end if;
         end loop;
      end Claim;

      ---------------
      -- End_Input --
      ---------------

      procedure End_Input (Adapter : Adapter_Index) is
      begin
         Ending (Adapter) := True;
      end End_Input;

      ------------
      -- Finish --
      ------------

      procedure Finish (Adapter : Adapter_Index) is
      begin
         State (Adapter) := Done;
      end Finish;

      ----------
      -- Free --
      ----------

      procedure Free (Adapter : Adapter_Index) is
      begin
         Queued (Adapter).Clear;
         State (Adapter) := Free;
      end Free;

      ----------
      -- Next --
      ----------

      entry Next (for Adapter in Adapter_Index)
        when State (Adapter) = Assigned
      is
      begin
         State (Adapter) := Running;
      end Next;

      ---------
      -- Put --
      ---------

      procedure Put
        (Adapter  : Adapter_Index;
         Bytes    : Stream_Element_Array;
         Accepted : out Boolean)
      is
         Used : constant Ada.Containers.Count_Type := Queued (Adapter).Length;
      begin
         Accepted :=
           Used = 0
           or else Used + Bytes'Length <= Queue_Limit;
         if Accepted then
            for Byte of Bytes loop
               Queued (Adapter).Append (Storage_Element (Byte));
            end loop;
         else
            Waiting (Adapter) := True;
         end if;
      end Put;

      ----------
      -- Take --
      ----------

      entry Take (for Adapter in Adapter_Index)
        (Bytes : out Byte_Vectors.Vector;
         Ended : out Boolean;
         Wake  : out Boolean)
        when Queued (Adapter).Length > 0 or else Ending (Adapter)
      is
      begin
         Bytes := Queued (Adapter);
         Queued (Adapter).Clear;
         Ended := Ending (Adapter);
         Wake := Waiting (Adapter);
         Waiting (Adapter) := False;
      end Take;

      ---------------
      -- Wait_Done --
      ---------------

      entry Wait_Done (for Adapter in Adapter_Index)
        when State (Adapter) = Done
      is
      begin
         null;
      end Wait_Done;

   end Slots;

   -----------------
   -- Output_Task --
   -----------------

   task body Output_Task is
   begin
      loop
         Slots.Next (Index);
         begin
            Run (Index);
         exception
            when others =>
               Adapters (Index).Closed := True;
         end;
         Slots.Finish (Index);
      end loop;
   end Output_Task;

   -----------
   -- Start --
   -----------

   function Start
     (Canonical : Boolean;
      Columns   : String;
      Defaults  : String;
      Now       : Interfaces.Integer_64;
      Output    : Rose.Capabilities.Capability;
      Release   : Rose.Capabilities.Capability;
      Owns_Caps : Boolean;
      Offset    : Rose.Moments.Offset_Function := null;
      Zone      : String := "";
      Pipe      : Petal.Pipes.Pipe_Id := Petal.Pipes.No_Pipe)
      return Adapter_Id
   is
      Adapter : Adapter_Id;
   begin
      Slots.Claim (Adapter);
      if Adapter = No_Adapter then
         return No_Adapter;
      end if;

      declare
         A : Adapter_Record renames Adapters (Adapter);
      begin
         A.Renderer.Start (Canonical, Columns, Defaults, Now, Offset, Zone);
         A.Output := Output;
         A.Release := Release;
         A.Owns_Caps := Owns_Caps;
         A.Pipe := Pipe;
         A.Out_Failed := False;
         A.Error_Shown := False;
         A.Closed := False;

         Objects (Adapter).Index := Adapter;
         Writer_Server.Attach
           (Petal.Serving.Context, Objects (Adapter)'Access);

         --  Petal keeps the caps of Write and Release that opening the
         --  interface cap gives, and not the interface cap, which is the
         --  server's: Detach deletes it.

         declare
            Opened : Rose.Interfaces.Streams.Releasable_Writer.Client
              .Releasable_Writer_Client;
         begin
            Opened.Open
              (Writer_Server.Cap_Of
                 (Petal.Serving.Context, Objects (Adapter)));
            A.Client.Open_Cap_Set
              (Write   => Opened.Get_Write_Cap,
               Release => Opened.Get_Release_Cap);
         end;
      end;

      Slots.Assign (Adapter);
      if Tasks (Adapter) = null then
         Tasks (Adapter) := new Output_Task (Adapter);
      end if;
      return Adapter;
   end Start;

   --------------------
   -- Unblock_Writes --
   --------------------

   procedure Unblock_Writes is
   begin
      Rose.Server.Unblock_Endpoint
        (Petal.Serving.Context,
         Rose.Interfaces.Streams.Releasable_Writer.Write_Endpoint);
   end Unblock_Writes;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
      Accepted : Boolean;
   begin
      Slots.Put (Item.Index, Buffer, Accepted);
      if not Accepted then
         Rose.Server.Block_Current_Request (Petal.Serving.Context);
      end if;
   end Write;

   ---------------
   -- Write_Cap --
   ---------------

   function Write_Cap
     (Adapter : Adapter_Id)
      return Rose.Capabilities.Capability
   is
   begin
      return Adapters (Adapter).Client.Get_Write_Cap;
   end Write_Cap;

begin
   Petal.Serving.Add_Stream_Hook (Unblock_Writes'Access);
end Petal.Adapters;
