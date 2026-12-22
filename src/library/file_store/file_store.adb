with Rose.Clock;
with Rose.Lists.Appends;
with Rose.Words;

with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Server;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;

package body File_Store is

   use type Ada.Containers.Count_Type;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;
   use type Rose.Interfaces.Core.Units.Time;

   package Reader_Server renames Rose.Interfaces.Streams.Seekable_Reader
     .Server;
   package Writer_Server renames Rose.Interfaces.Streams.Releasable_Writer
     .Server;

   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;

   Format : constant Rose.Words.Word_32 := 3;
   --  The version of the state (#867):
   --
   --    the file's identifier
   --    for the file, then the version: its length, then its contents
   --    whether the version is open, and if it is, its identifier
   --
   --  Format 3 adds to each writer how it appends, and the bytes of the
   --  list's header that it holds (#1755). A format 2 writer appends
   --  bytes as they are.
   --    the number of open readers, then for each, its identifier,
   --      buffer, whether it has ended, and position
   --    the number of open writers, then for each, its identifier,
   --      buffer, and whether it has ended
   --
   --  The version's contents are written only while it is open, since
   --  nothing reads them otherwise: a reader of a released version has
   --  ended.
   --
   --  Format 2 follows those with the times (ADR 0053): when the file was
   --  created, when it last changed, and when the version was last
   --  written into, or 0. A state of format 1 is read with every time 0.

   Service_Name : constant String := "Cap_Set_Service";
   --  The name of its argument, so that a restore finds it.

   Buffers : array (Buffer_Index) of Byte_Vectors.Vector;

   Generations : array (Buffer_Index) of Generation_Number :=
     (others => 0);

   Chunk_Length : constant := 4096;
   --  How much of a buffer the state is written and read in at a time.

   Taken_Over : Boolean := False;
   --  The state was read, from an old version or a saved one.

   Created_Time  : Rose.Interfaces.Core.Units.Time := 0;
   Modified_Time : Rose.Interfaces.Core.Units.Time := 0;
   Written_Time  : Rose.Interfaces.Core.Units.Time := 0;
   --  When the file was created and last changed, and when its version
   --  was last written into, or 0 if it hasn't been since it was copied
   --  from the file.

   function Now return Rose.Interfaces.Core.Units.Time;
   --  The clock's real time, or 0 if there is no clock or it can't be
   --  read.

   procedure Touch (Buffer : Buffer_Index);
   --  Buffer was written: record the time.

   procedure Changed (Buffer : Buffer_Index);
   --  Buffer's contents have changed: it has a new generation, and a
   --  reader past its end moves back to it.

   procedure Empty (Buffer : Buffer_Index);
   --  Make Buffer empty, and give its memory back to the heap.

   procedure Grow
     (Buffer : Buffer_Index;
      Length : Ada.Containers.Count_Type);
   --  Make room in Buffer for Length elements at least, at least
   --  doubling its capacity when it grows, so that a file written a piece
   --  at a time is copied only a few times. Raise Storage_Error if there
   --  is no memory, and Buffer is as it was.

   procedure Write
     (Buffer : Buffer_Index;
      Data   : Stream_Element_Array);
   --  A write goes at the end, since a writer has no position (ADR 0009,
   --  section 4). A write that would make the file too long for a vector,
   --  or that there is no memory for, raises, and writes nothing.

   --  Readers (ADR 0009). Each has its own position. A reader is a
   --  resource: releasing it detaches it, and its object goes back to the
   --  pool, to be attached again by the next open, with a new identifier
   --  (ADR 0010, section 3). The process has no cap to rescind with, since
   --  rescinding one object's caps can't be done yet (#769), so a released
   --  reader's slot and identifier are never used again, and a call
   --  through its caps fails.

   type Reader_Object;

   type Reader_Access is access Reader_Object;

   type Reader_Object is
     limited new Reader_Server.Seekable_Reader_Interface with
      record
         Open       : Boolean := False;
         Buffer     : Buffer_Index := File_Buffer;
         --  What the reader reads.
         Ended      : Boolean := False;
         --  The reader read a version that has been released.
         Position   : Storage_Count := 0;
         --  The number of bytes before the next one to read.
         Identifier : Rose.Objects.Capability_Identifier := 0;
         --  The identifier it had in the version that this one took
         --  over from, which Attach_Streams attaches it with, or 0.
         Next       : Reader_Access;
         --  The next reader in the pool.
      end record;

   overriding function Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Seekable_Reader.Reader_Interface));

   overriding function Resource_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Seekable_Reader.Resource_Interface));

   overriding function Releasable_Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Streams.Seekable_Reader
           .Releasable_Reader_Interface));

   overriding function Seekable_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Streams.Seekable_Reader.Seekable_Interface));

   overriding function Seekable_Reader_Cap
     (Item : in out Reader_Object)
      return Rose.Capabilities.Capability
   is (Reader_Server.Cap_Of (Context, Item));

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Release (Item : in out Reader_Object);

   overriding procedure Seek
     (Item              : in out Reader_Object;
      Offset_From_Start : Rose.Words.Word_64);

   function Open (Buffer : Buffer_Index) return Reader_Access;
   --  A reader at the start of Buffer, attached.

   procedure Check (Item : Reader_Object'Class);
   --  Raise Ended_Version if Item read a version that has been released.

   --  Writers (ADR 0009, section 4). A writer has no position, since it
   --  writes at the end, so any number can be open at once. A writer is a
   --  resource, and comes from a pool, as a reader does.

   type Writer_Object;

   type Writer_Access is access Writer_Object;

   type Append_Mode is (Plain, Header_Pending, Refused);
   --  How a writer writes (#1755). Plain writes what it is given. A
   --  writer that appends a list is Header_Pending until it has the
   --  whole of its list's header, and then Plain, or Refused if the
   --  header isn't the buffer's, when it writes nothing more.

   type Writer_Object is
     limited new Writer_Server.Releasable_Writer_Interface with
      record
         Open       : Boolean := False;
         Buffer     : Buffer_Index := File_Buffer;
         --  What the writer writes.
         Ended      : Boolean := False;
         --  The writer wrote a version that has been released.
         Identifier : Rose.Objects.Capability_Identifier := 0;
         --  As a reader's.
         Next       : Writer_Access;
         --  The next writer in the pool.
         Mode       : Append_Mode := Plain;
         Pending    : Byte_Vectors.Vector;
         --  What a Header_Pending writer has been given so far.
      end record;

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

   overriding procedure Release (Item : in out Writer_Object);

   procedure Check (Item : Writer_Object'Class);
   --  Raise Ended_Version if Item wrote a version that has been released.

   procedure Write_List
     (Item : in out Writer_Object'Class;
      Data : Stream_Element_Array);
   --  Write Data as a Header_Pending writer does (Open_Writer).

   Ended_Version : exception;

   List_Refused : exception;
   --  A writer appended a list whose header isn't its buffer's.

   List_Header : List_Header_Function;

   Readers : Reader_Access;
   --  Every reader that has been opened, open or not.
   Writers : Writer_Access;
   --  Every writer that has been opened, open or not.

   Endpoint_Reader : aliased Reader_Object;
   Endpoint_Writer : aliased Writer_Object;
   --  Attach_Stream_Endpoints' objects.

   procedure Read_Contents
     (Stream : not null access Root_Stream_Type'Class;
      Buffer : Buffer_Index);
   --  Read the length and the contents of Buffer, as Write_Contents
   --  wrote them.

   procedure Write_Contents
     (Stream : not null access Root_Stream_Type'Class;
      Buffer : Buffer_Index;
      Length : Storage_Count);
   --  Write Length, then the first Length bytes of Buffer, in one piece.

   -----------------------------
   -- Attach_Stream_Endpoints --
   -----------------------------

   procedure Attach_Stream_Endpoints is
   begin
      Endpoint_Reader.Ended := True;
      Endpoint_Writer.Ended := True;
      Reader_Server.Attach (Context, Endpoint_Reader'Access);
      Writer_Server.Attach (Context, Endpoint_Writer'Access);
   end Attach_Stream_Endpoints;

   --------------------
   -- Attach_Streams --
   --------------------

   procedure Attach_Streams is
      Reader : Reader_Access := Readers;
      Writer : Writer_Access := Writers;
   begin
      while Reader /= null loop
         if Reader.Open then
            Reader_Server.Attach (Context, Reader, Reader.Identifier);
         end if;
         Reader := Reader.Next;
      end loop;

      while Writer /= null loop
         if Writer.Open then
            Writer_Server.Attach (Context, Writer, Writer.Identifier);
         end if;
         Writer := Writer.Next;
      end loop;
   end Attach_Streams;

   -------------
   -- Changed --
   -------------

   procedure Changed (Buffer : Buffer_Index) is
      Length : constant Storage_Count := Length_Of (Buffer);
      Reader : Reader_Access := Readers;
   begin
      Generations (Buffer) := Generations (Buffer) + 1;
      while Reader /= null loop
         if Reader.Open
           and then Reader.Buffer = Buffer
           and then Reader.Position > Length
         then
            Reader.Position := Length;
         end if;
         Reader := Reader.Next;
      end loop;
   end Changed;

   -----------
   -- Check --
   -----------

   procedure Check (Item : Reader_Object'Class) is
   begin
      if Item.Ended then
         raise Ended_Version;
      end if;
   end Check;

   -----------
   -- Check --
   -----------

   procedure Check (Item : Writer_Object'Class) is
   begin
      if Item.Ended then
         raise Ended_Version;
      end if;
   end Check;

   ----------
   -- Copy --
   ----------

   --  The copy is made first, so that To changes only once it has
   --  succeeded, and then moved into To, which frees what To had.

   --  A copy into the file is a commit, which changes the file (ADR 0053,
   --  section 3). A copy into the version makes it the file's again, so
   --  it answers with the file's time until it is next written.

   procedure Copy (From, To : Buffer_Index) is
      Copied : Byte_Vectors.Vector := Buffers (From);
   begin
      Buffers (To).Move (Copied);
      Changed (To);
      case To is
         when File_Buffer =>
            Touch (File_Buffer);
         when Version_Buffer =>
            Written_Time := 0;
      end case;
   end Copy;

   -------------
   -- Created --
   -------------

   function Created return Rose.Interfaces.Core.Units.Time
   is (Created_Time);

   -------------
   -- Element --
   -------------

   function Element
     (Buffer   : Buffer_Index;
      Position : Positive)
      return Stream_Element
   is (Buffers (Buffer).Element (Position));

   -----------
   -- Empty --
   -----------

   procedure Empty (Buffer : Buffer_Index) is
   begin
      Buffers (Buffer) := Byte_Vectors.Empty_Vector;
      Generations (Buffer) := Generations (Buffer) + 1;
   end Empty;

   -----------------
   -- End_Version --
   -----------------

   procedure End_Version is
      Reader : Reader_Access := Readers;
      Writer : Writer_Access := Writers;
   begin
      while Reader /= null loop
         if Reader.Open and then Reader.Buffer = Version_Buffer then
            Reader.Ended := True;
         end if;
         Reader := Reader.Next;
      end loop;
      while Writer /= null loop
         if Writer.Open and then Writer.Buffer = Version_Buffer then
            Writer.Ended := True;
         end if;
         Writer := Writer.Next;
      end loop;
      Empty (Version_Buffer);
      Written_Time := 0;
   end End_Version;

   ----------------
   -- Generation --
   ----------------

   function Generation (Buffer : Buffer_Index) return Generation_Number
   is (Generations (Buffer));

   ----------
   -- Grow --
   ----------

   --  Reserve_Capacity makes the new elements before it frees the old,
   --  so if there is no memory, the buffer is as it was.

   procedure Grow
     (Buffer : Buffer_Index;
      Length : Ada.Containers.Count_Type)
   is
      use Ada.Containers;
      Target   : Byte_Vectors.Vector renames Buffers (Buffer);
      Capacity : constant Count_Type := Target.Capacity;
      Doubled  : constant Count_Type :=
        (if Capacity > Count_Type'Last / 2 then Length
         else Count_Type'Max (2 * Capacity, Chunk_Length));
   begin
      if Length > Capacity then
         Target.Reserve_Capacity (Count_Type'Max (Length, Doubled));
      end if;
   end Grow;

   ---------------
   -- Length_Of --
   ---------------

   function Length_Of (Buffer : Buffer_Index) return Storage_Count
   is (Storage_Count (Buffers (Buffer).Length));

   --------------
   -- Modified --
   --------------

   function Modified
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Core.Units.Time
   is (case Buffer is
          when File_Buffer    => Modified_Time,
          when Version_Buffer =>
            (if Written_Time = 0 then Modified_Time else Written_Time));

   ---------
   -- Now --
   ---------

   --  A clock that can't be read gives 0, as no clock does, rather than
   --  failing the write that wanted the time.

   function Now return Rose.Interfaces.Core.Units.Time is
   begin
      if not Rose.Clock.Is_Open then
         return 0;
      end if;
      return Rose.Interfaces.Core.Units.Time (Rose.Clock.Realtime);
   exception
      when Program_Error =>
         return 0;
   end Now;

   ----------
   -- Open --
   ----------

   function Open (Buffer : Buffer_Index) return Reader_Access is
      Reader : Reader_Access := Readers;
   begin
      while Reader /= null and then Reader.Open loop
         Reader := Reader.Next;
      end loop;

      if Reader = null then
         Reader := new Reader_Object;
         Reader.Next := Readers;
         Readers := Reader;
      end if;

      Reader.Open := True;
      Reader.Buffer := Buffer;
      Reader.Ended := False;
      Reader.Position := 0;
      Reader_Server.Attach (Context, Reader);
      return Reader;
   end Open;

   -----------------
   -- Open_Reader --
   -----------------

   --  A sequential reader is reached through the Releasable_Reader
   --  interface of the reader, which has no Seek.

   function Open_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class
   is
      Reader : constant Reader_Access := Open (Buffer);
   begin
      return Rose.Interfaces.Streams.Releasable_Reader.Client.From_Cap
        (Reader.Releasable_Reader_Cap);
   end Open_Reader;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   function Open_Seekable_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class
   is
      Reader : constant Reader_Access := Open (Buffer);
   begin
      return Rose.Interfaces.Streams.Seekable_Reader.Client.From_Cap
        (Reader.Seekable_Reader_Cap);
   end Open_Seekable_Reader;

   -----------------
   -- Open_Writer --
   -----------------

   function Open_Writer
     (Buffer      : Buffer_Index;
      Empty       : Boolean;
      List_Append : Boolean := False)
      return Writer_Class
   is
      Writer : Writer_Access := Writers;
   begin
      if Empty then
         File_Store.Empty (Buffer);
         Touch (Buffer);
         declare
            Reader : Reader_Access := Readers;
         begin
            while Reader /= null loop
               if Reader.Open and then Reader.Buffer = Buffer then
                  Reader.Position := 0;
               end if;
               Reader := Reader.Next;
            end loop;
         end;
      end if;

      while Writer /= null and then Writer.Open loop
         Writer := Writer.Next;
      end loop;

      if Writer = null then
         Writer := new Writer_Object;
         Writer.Next := Writers;
         Writers := Writer;
      end if;

      Writer.Open := True;
      Writer.Buffer := Buffer;
      Writer.Ended := False;
      Writer.Mode :=
        (if List_Append and then not Empty then Header_Pending else Plain);
      Writer.Pending.Clear;
      Writer_Server.Attach (Context, Writer);
      return Rose.Interfaces.Streams.Releasable_Writer.Client.From_Cap
        (Writer.Releasable_Writer_Cap);
   end Open_Writer;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Reader_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      Length   : constant Storage_Count := Length_Of (Item.Buffer);
      Position : Storage_Count renames Item.Position;
      Count    : constant Storage_Count :=
        (if Position >= Length then 0
         else Storage_Count'Min (Buffer'Length, Length - Position));
      Source   : Byte_Vectors.Vector renames Buffers (Item.Buffer);
   begin
      Check (Item);
      Last := Buffer'First + Stream_Element_Offset (Count) - 1;
      for I in 1 .. Count loop
         Buffer (Buffer'First + Stream_Element_Offset (I) - 1) :=
           Source.Element (Positive (Position + I));
      end loop;
      Position := Position + Count;
   end Read;

   -------------------
   -- Read_Contents --
   -------------------

   procedure Read_Contents
     (Stream : not null access Root_Stream_Type'Class;
      Buffer : Buffer_Index)
   is
      Length : Storage_Count;
      Left   : Storage_Count;
      Chunk  : Stream_Element_Array (1 .. Chunk_Length);
      Last   : Stream_Element_Offset;
   begin
      Storage_Count'Read (Stream, Length);

      Empty (Buffer);
      begin
         Grow (Buffer, Ada.Containers.Count_Type (Length));
      exception
         when Storage_Error =>
            raise Rose.Replacement.Bad_State with "file: too long";
      end;

      Left := Length;
      while Left > 0 loop
         Read
           (Stream.all,
            Chunk (1 .. Stream_Element_Offset
                          (Storage_Count'Min (Left, Chunk_Length))),
            Last);
         if Last < Chunk'First then
            raise Rose.Replacement.Bad_State with "file: state ends";
         end if;
         for Element of Chunk (1 .. Last) loop
            Buffers (Buffer).Append (Element);
         end loop;
         Left := Left - Storage_Count (Last);
      end loop;
      Generations (Buffer) := Generations (Buffer) + 1;
   end Read_Contents;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream       : not null access Root_Stream_Type'Class;
      Named        : Rose.Replacement.Named_Caps;
      File_Id      : out Rose.Objects.Capability_Identifier;
      Version_Open : out Boolean;
      Version_Id   : out Rose.Objects.Capability_Identifier)
   is
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version not in 1 .. Format then
         raise Rose.Replacement.Bad_State with "file: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, File_Id);
      Read_Contents (Stream, File_Buffer);
      Read_Contents (Stream, Version_Buffer);
      Boolean'Read (Stream, Version_Open);
      Version_Id := 0;
      if Version_Open then
         Rose.Objects.Capability_Identifier'Read (Stream, Version_Id);
      end if;

      Natural'Read (Stream, Count);
      for I in 1 .. Count loop
         declare
            Reader : constant Reader_Access := new Reader_Object;
         begin
            Rose.Objects.Capability_Identifier'Read
              (Stream, Reader.Identifier);
            Buffer_Index'Read (Stream, Reader.Buffer);
            Boolean'Read (Stream, Reader.Ended);
            Storage_Count'Read (Stream, Reader.Position);
            Reader.Position :=
              Storage_Count'Min (Reader.Position, Length_Of (Reader.Buffer));
            Reader.Open := True;
            Reader.Next := Readers;
            Readers := Reader;
         end;
      end loop;

      Natural'Read (Stream, Count);
      for I in 1 .. Count loop
         declare
            Writer : constant Writer_Access := new Writer_Object;
         begin
            Rose.Objects.Capability_Identifier'Read
              (Stream, Writer.Identifier);
            Buffer_Index'Read (Stream, Writer.Buffer);
            Boolean'Read (Stream, Writer.Ended);
            if Version >= 3 then
               declare
                  Held    : Natural;
                  Element : Stream_Element;
               begin
                  Append_Mode'Read (Stream, Writer.Mode);
                  Natural'Read (Stream, Held);
                  for J in 1 .. Held loop
                     Stream_Element'Read (Stream, Element);
                     Writer.Pending.Append (Element);
                  end loop;
               end;
            end if;
            Writer.Open := True;
            Writer.Next := Writers;
            Writers := Writer;
         end;
      end loop;

      if Version >= 2 then
         Rose.Interfaces.Core.Units.Time'Read (Stream, Created_Time);
         Rose.Interfaces.Core.Units.Time'Read (Stream, Modified_Time);
         Rose.Interfaces.Core.Units.Time'Read (Stream, Written_Time);
      end if;

      Service_Cap := Named.Cap (Service_Name);
      if Service_Cap = Rose.Capabilities.Null_Capability then
         raise Rose.Replacement.Bad_State with "file: no " & Service_Name;
      end if;

      --  A saved state is read by a new process, which no cap to the
      --  readers, writers or version reaches: they are dropped, and the
      --  file keeps its bytes and times (ADR 0074, section 8).

      if Rose.Replacement.Started_From_Saved then
         declare
            Reader : Reader_Access := Readers;
            Writer : Writer_Access := Writers;
         begin
            while Reader /= null loop
               Reader.Open := False;
               Reader := Reader.Next;
            end loop;
            while Writer /= null loop
               Writer.Open := False;
               Writer := Writer.Next;
            end loop;
         end;
         Version_Open := False;
         Version_Id := 0;
      end if;

      Taken_Over := True;
   end Read_State;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the reader.

   overriding procedure Release (Item : in out Reader_Object) is
   begin
      Item.Open := False;
   end Release;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the writer.

   overriding procedure Release (Item : in out Writer_Object) is
   begin
      Item.Open := False;
      Item.Pending.Clear;
   end Release;

   ----------
   -- Seek --
   ----------

   --  A reader's position is capped at the end of the file (#215).

   overriding procedure Seek
     (Item              : in out Reader_Object;
      Offset_From_Start : Rose.Words.Word_64)
   is
      use type Rose.Words.Word_64;
      Length : constant Storage_Count := Length_Of (Item.Buffer);
   begin
      Check (Item);
      Item.Position :=
        (if Offset_From_Start > Rose.Words.Word_64 (Length)
         then Length
         else Storage_Count (Offset_From_Start));
   end Seek;

   ---------------------
   -- Set_List_Header --
   ---------------------

   procedure Set_List_Header (Header : List_Header_Function) is
   begin
      List_Header := Header;
   end Set_List_Header;

   -----------------
   -- Set_Service --
   -----------------

   procedure Set_Service (Cap : Rose.Capabilities.Capability) is
   begin
      if not Taken_Over then
         Service_Cap := Cap;
      end if;
   end Set_Service;

   -----------
   -- Slice --
   -----------

   function Slice
     (Buffer : Buffer_Index;
      First  : Positive;
      Length : Storage_Count)
      return Storage_Array
   is
      Source : Byte_Vectors.Vector renames Buffers (Buffer);
      Count  : constant Storage_Count :=
        Storage_Count'Max
          (0, Storage_Count'Min
                (Length, Storage_Count (Source.Length)
                           - Storage_Count (First) + 1));
   begin
      return Result : Storage_Array (1 .. Count) do
         for I in Result'Range loop
            Result (I) :=
              Storage_Element (Source.Element (First + Natural (I) - 1));
         end loop;
      end return;
   end Slice;

   ------------
   -- Splice --
   ------------

   procedure Splice
     (Buffer : Buffer_Index;
      First  : Positive;
      Count  : Natural;
      Piece  : Byte_Vectors.Vector)
   is
      use Ada.Containers;
      Target : Byte_Vectors.Vector renames Buffers (Buffer);
      Added  : constant Count_Type := Piece.Length;
   begin
      if Added > Count_Type (Count)
        and then Added - Count_Type (Count)
                   > Count_Type'Last - Target.Length
      then
         raise Constraint_Error with "the file is too long";
      end if;
      Grow (Buffer, Target.Length - Count_Type (Count) + Added);

      if Count > 0 then
         Target.Delete (First, Count_Type (Count));
      end if;
      if Added > 0 then
         Target.Insert (First, Piece);
      end if;
      Changed (Buffer);
      Touch (Buffer);
   end Splice;

   -----------------
   -- Start_Times --
   -----------------

   procedure Start_Times (Clock : Rose.Capabilities.Capability) is
   begin
      if Clock /= Rose.Capabilities.Null_Capability
        and then not Rose.Clock.Is_Open
      then
         Rose.Clock.Open (Clock);
      end if;

      if not Taken_Over then
         Created_Time := Now;
         Modified_Time := Created_Time;
      end if;
   end Start_Times;

   -----------
   -- Touch --
   -----------

   procedure Touch (Buffer : Buffer_Index) is
   begin
      case Buffer is
         when File_Buffer =>
            Modified_Time := Now;
         when Version_Buffer =>
            Written_Time := Now;
      end case;
   end Touch;

   -----------
   -- Write --
   -----------

   --  Room is made for all of Data before any of it is appended, so a
   --  write that fails leaves the buffer as it was.

   procedure Write
     (Buffer : Buffer_Index;
      Data   : Stream_Element_Array)
   is
      Target : Byte_Vectors.Vector renames Buffers (Buffer);
   begin
      if Data'Length > Ada.Containers.Count_Type'Last - Target.Length then
         raise Constraint_Error with "the file is too long";
      end if;

      Grow (Buffer, Target.Length + Data'Length);
      for Element of Data loop
         Target.Append (Element);
      end loop;
      Generations (Buffer) := Generations (Buffer) + 1;
      Touch (Buffer);
   end Write;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Writer_Object;
      Buffer : Stream_Element_Array)
   is
   begin
      Check (Item);
      case Item.Mode is
         when Plain =>
            Write (Item.Buffer, Buffer);
         when Header_Pending =>
            Write_List (Item, Buffer);
         when Refused =>
            raise List_Refused;
      end case;
   end Write;

   --------------------
   -- Write_Contents --
   --------------------

   procedure Write_Contents
     (Stream : not null access Root_Stream_Type'Class;
      Buffer : Buffer_Index;
      Length : Storage_Count)
   is
      Source : Byte_Vectors.Vector renames Buffers (Buffer);
      Chunk  : Stream_Element_Array (1 .. Chunk_Length);
      Done   : Storage_Count := 0;
   begin
      Storage_Count'Write (Stream, Length);
      while Done < Length loop
         declare
            Count : constant Storage_Count :=
              Storage_Count'Min (Length - Done, Chunk_Length);
         begin
            for I in 1 .. Count loop
               Chunk (Stream_Element_Offset (I)) :=
                 Source.Element (Positive (Done + I));
            end loop;
            Write (Stream.all, Chunk (1 .. Stream_Element_Offset (Count)));
            Done := Done + Count;
         end;
      end loop;
   end Write_Contents;

   ----------------
   -- Write_List --
   ----------------

   --  What the writer holds and Data are written only once they are
   --  known to be the list's header and records after it, so a write
   --  that is refused writes nothing. The buffer's header is asked for
   --  at each write until then, since another writer can change it.

   procedure Write_List
     (Item : in out Writer_Object'Class;
      Data : Stream_Element_Array)
   is
      Held     : constant Stream_Element_Offset :=
        Stream_Element_Offset (Item.Pending.Length);
      Incoming : Stream_Element_Array (1 .. Held + Data'Length);
      Header   : constant Stream_Element_Array :=
        (if List_Header = null then (1 .. 0 => 0)
         else List_Header (Item.Buffer));
   begin
      for I in 1 .. Held loop
         Incoming (I) := Item.Pending.Element (Positive (I));
      end loop;
      Incoming (Held + 1 .. Incoming'Last) := Data;

      if Header'Length = 0 then
         Write (Item.Buffer, Incoming);
         Item.Pending.Clear;
         Item.Mode := Plain;
         return;
      end if;

      case Rose.Lists.Appends.Match (Header, Incoming) is
         when Rose.Lists.Appends.Partial =>
            for Element of Data loop
               Item.Pending.Append (Element);
            end loop;
         when Rose.Lists.Appends.Matched =>
            if Incoming'Length > Header'Length then
               Write
                 (Item.Buffer,
                  Incoming (Header'Length + 1 .. Incoming'Last));
            end if;
            Item.Pending.Clear;
            Item.Mode := Plain;
         when Rose.Lists.Appends.Different =>
            Item.Pending.Clear;
            Item.Mode := Refused;
            raise List_Refused;
      end case;
   end Write_List;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream       : not null access Root_Stream_Type'Class;
      File_Id      : Rose.Objects.Capability_Identifier;
      Version_Open : Boolean;
      Version_Id   : Rose.Objects.Capability_Identifier)
   is
      Count  : Natural := 0;
      Reader : Reader_Access := Readers;
      Writer : Writer_Access := Writers;
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write (Stream, File_Id);
      Write_Contents (Stream, File_Buffer, Length_Of (File_Buffer));
      Write_Contents
        (Stream, Version_Buffer,
         (if Version_Open then Length_Of (Version_Buffer) else 0));
      Boolean'Write (Stream, Version_Open);
      if Version_Open then
         Rose.Objects.Capability_Identifier'Write (Stream, Version_Id);
      end if;

      while Reader /= null loop
         if Reader.Open then
            Count := Count + 1;
         end if;
         Reader := Reader.Next;
      end loop;
      Natural'Write (Stream, Count);
      Reader := Readers;
      while Reader /= null loop
         if Reader.Open then
            Rose.Objects.Capability_Identifier'Write
              (Stream, Reader_Server.Identifier_Of (Context, Reader));
            Buffer_Index'Write (Stream, Reader.Buffer);
            Boolean'Write (Stream, Reader.Ended);
            Storage_Count'Write (Stream, Reader.Position);
         end if;
         Reader := Reader.Next;
      end loop;

      Count := 0;
      while Writer /= null loop
         if Writer.Open then
            Count := Count + 1;
         end if;
         Writer := Writer.Next;
      end loop;
      Natural'Write (Stream, Count);
      Writer := Writers;
      while Writer /= null loop
         if Writer.Open then
            Rose.Objects.Capability_Identifier'Write
              (Stream, Writer_Server.Identifier_Of (Context, Writer));
            Buffer_Index'Write (Stream, Writer.Buffer);
            Boolean'Write (Stream, Writer.Ended);
            Append_Mode'Write (Stream, Writer.Mode);
            Natural'Write (Stream, Natural (Writer.Pending.Length));
            for Element of Writer.Pending loop
               Stream_Element'Write (Stream, Element);
            end loop;
         end if;
         Writer := Writer.Next;
      end loop;

      Rose.Interfaces.Core.Units.Time'Write (Stream, Created_Time);
      Rose.Interfaces.Core.Units.Time'Write (Stream, Modified_Time);
      Rose.Interfaces.Core.Units.Time'Write (Stream, Written_Time);
   end Write_State;

end File_Store;
