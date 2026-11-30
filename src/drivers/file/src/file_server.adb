with Ada.Containers.Vectors;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Server;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Client;
with Rose.Interfaces.Streams.Seekable_Reader.Server;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Text.Transactional_Lines;
with Rose.Interfaces.Text.Transactional_Lines.Server;
with Rose.Interfaces.Text.Writable_Lines;
with Rose.Interfaces.Text.Writable_Lines.Server;

package body File_Server is

   use Ada.Streams;
   use System.Storage_Elements;
   use type Ada.Containers.Count_Type;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_32;

   package Reader_Server renames Rose.Interfaces.Streams.Seekable_Reader
     .Server;
   package Writer_Server renames Rose.Interfaces.Streams.Releasable_Writer
     .Server;
   package File_Interfaces renames Rose.Interfaces.Text.Writable_Lines.Server;
   package Files renames Rose.Interfaces.Text.Writable_Lines;
   package Version_Server renames
     Rose.Interfaces.Text.Transactional_Lines.Server;
   package Versions renames Rose.Interfaces.Text.Transactional_Lines;

   subtype Version_Class is
     Rose.Interfaces.Files.Transactional_Writable_File
       .Transactional_Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#867):
   --
   --    the file's identifier
   --    for the file, then the version: its length, then its contents
   --    whether the version is open, and if it is, its identifier
   --    the number of open readers, then for each, its identifier,
   --      buffer, whether it has ended, and position
   --    the number of open writers, then for each, its identifier,
   --      buffer, and whether it has ended
   --
   --  The version's contents are written only while it is open, since
   --  nothing reads them otherwise: a reader of a released version has
   --  ended.

   Service_Name : constant String := "Cap_Set_Service";
   --  The name of its argument, so that a restore finds it.

   --  The file and its version (ADR 0026) each have a buffer, a vector on
   --  the heap, which grows as it is written (#760). The heap is a private
   --  segment of the process, so the contents persist as the rest of its
   --  memory does.

   type Buffer_Index is (File_Buffer, Version_Buffer);

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Stream_Element);

   Contents : array (Buffer_Index) of Byte_Vectors.Vector;

   function Length_Of (Buffer : Buffer_Index) return Storage_Count
   is (Storage_Count (Contents (Buffer).Length));

   Chunk_Length : constant := 4096;
   --  How much of a buffer the state is written and read in at a time.

   procedure Copy (From, To : Buffer_Index);
   --  Make the contents of To those of From, and move a reader of To that
   --  is past its new end back to it. If there is no memory for the copy,
   --  raise Storage_Error, and To is as it was.

   procedure Empty (Buffer : Buffer_Index);
   --  Make Buffer empty, and give its memory back to the heap.

   procedure Grow
     (Buffer : Buffer_Index;
      Length : Ada.Containers.Count_Type);
   --  Make room in Buffer for Length elements at least, at least
   --  doubling its capacity when it grows, so that a file written a piece
   --  at a time is copied only a few times. Raise Storage_Error if there
   --  is no memory, and Buffer is as it was.

   function Open_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class;

   function Open_Seekable_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class;

   function Open_Writer
     (Buffer : Buffer_Index;
      Empty  : Boolean)
      return Writer_Class;
   --  A writer of Buffer, which is emptied first if Empty is True, and
   --  a reader past its new end moves back to it, as a seek past the end
   --  does (#215).

   procedure Write
     (Buffer : Buffer_Index;
      Data   : Stream_Element_Array);
   --  A write goes at the end, since a writer has no position (ADR 0009,
   --  section 4). A write that would make the file too long for a vector,
   --  or that there is no memory for, raises, and writes nothing.

   --  Lines (ADR 0047, section 6). Each buffer has an index of where its
   --  lines start, made the first time a line is asked for after the
   --  buffer changes, so a line is found without reading the file. The
   --  index isn't part of the state: it is made again from the contents.

   package Start_Vectors is
     new Ada.Containers.Vectors (Positive, Positive);

   type Line_Index is
      record
         Valid  : Boolean := False;
         Starts : Start_Vectors.Vector;
         --  The position in the buffer of each line's first byte.
      end record;

   Lines : array (Buffer_Index) of Line_Index;

   Line_Feed       : constant Stream_Element := 10;
   Carriage_Return : constant Stream_Element := 13;

   procedure Changed (Buffer : Buffer_Index);
   --  Buffer's contents have changed, so its index is made again when a
   --  line is next asked for, and a reader past its end moves back to it.

   function Line_Count (Buffer : Buffer_Index) return Natural;

   procedure Find_Line
     (Buffer : Buffer_Index;
      Index  : Positive;
      First  : out Positive;
      Last   : out Natural;
      Next   : out Positive);
   --  Line Index of Buffer is First .. Last, without its line feed or
   --  carriage return and line feed, and the next line, or the end, is at
   --  Next. Raise Constraint_Error if there is no line Index.

   function Get_Line
     (Buffer : Buffer_Index;
      Index  : Positive)
      return String;

   procedure Splice
     (Buffer : Buffer_Index;
      First  : Positive;
      Count  : Natural;
      Text   : String;
      Ending : Boolean);
   --  Replace the Count bytes of Buffer from First with Text, followed by
   --  a line feed if Ending is True. Room is made first, so a splice that
   --  fails leaves the buffer as it was.

   procedure Check_Line (Text : String);
   --  Raise Constraint_Error if Text has a line feed.

   --  The file is an object served through Text.Writable_Lines, so that
   --  every ordinary file is text (ADR 0047, section 6). Its File_Cap is
   --  that of its Text.Lines interface, which the directory gives readers.

   Context : aliased Rose.Server.Server_Context;

   type File_Object is
     limited new File_Interfaces.Writable_Lines_Interface with null record;

   overriding function Readable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Readable_Interface));

   overriding function File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Lines_Interface));

   overriding function Lines_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Lines_Interface));

   overriding function Writable_File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item));

   overriding function Writable_Lines_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item));

   overriding function Line_Count
     (Item : in out File_Object)
      return Natural
   is (Line_Count (File_Buffer));

   overriding function Get_Line
     (Item  : in out File_Object;
      Index : Positive)
      return String
   is (Get_Line (File_Buffer, Index));

   overriding function Size
     (Item : in out File_Object)
      return Storage_Count
   is (Length_Of (File_Buffer));

   overriding function Open_Reader
     (Item : in out File_Object)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class
   is (Open_Reader (File_Buffer));

   overriding function Open_Seekable_Reader
     (Item : in out File_Object)
      return Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class
   is (Open_Seekable_Reader (File_Buffer));

   overriding function Append
     (Item : in out File_Object)
      return Writer_Class
   is (Open_Writer (File_Buffer, Empty => False));

   overriding function Rewrite
     (Item : in out File_Object)
      return Writer_Class
   is (Open_Writer (File_Buffer, Empty => True));

   overriding function New_Version
     (Item : in out File_Object)
      return Version_Class;

   --  The version is an object served through Text.Transactional_Lines
   --  (ADR 0026, ADR 0047 section 6). The file has at most one at a time.
   --  Releasing it detaches it, and New_Version attaches the same object
   --  again, with a new identifier, so that the caps of a released version
   --  fail.

   type Version_Object is
     limited new Version_Server.Transactional_Lines_Interface with
      record
         Open : Boolean := False;
      end record;

   overriding function Readable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Readable_Interface));

   overriding function File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Lines_Interface));

   overriding function Lines_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Lines_Interface));

   overriding function Writable_File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Writable_Lines_Interface));

   overriding function Writable_Lines_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Writable_Lines_Interface));

   overriding function Transactional_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Transactional_Interface));

   overriding function Resource_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Resource_Interface));

   overriding function Transactional_Writable_File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item));

   overriding function Transactional_Lines_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item));

   overriding function Line_Count
     (Item : in out Version_Object)
      return Natural
   is (Line_Count (Version_Buffer));

   overriding function Get_Line
     (Item  : in out Version_Object;
      Index : Positive)
      return String
   is (Get_Line (Version_Buffer, Index));

   overriding procedure Replace_Line
     (Item  : in out Version_Object;
      Index : Positive;
      Text  : String);

   overriding procedure Insert_Line
     (Item   : in out Version_Object;
      Before : Positive;
      Text   : String);

   overriding procedure Delete_Line
     (Item  : in out Version_Object;
      Index : Positive);

   overriding function Size
     (Item : in out Version_Object)
      return Storage_Count
   is (Length_Of (Version_Buffer));

   overriding function Open_Reader
     (Item : in out Version_Object)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class
   is (Open_Reader (Version_Buffer));

   overriding function Open_Seekable_Reader
     (Item : in out Version_Object)
      return Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class
   is (Open_Seekable_Reader (Version_Buffer));

   overriding function Append
     (Item : in out Version_Object)
      return Writer_Class
   is (Open_Writer (Version_Buffer, Empty => False));

   overriding function Rewrite
     (Item : in out Version_Object)
      return Writer_Class
   is (Open_Writer (Version_Buffer, Empty => True));

   overriding function New_Version
     (Item : in out Version_Object)
      return Version_Class;

   overriding procedure Commit (Item : in out Version_Object);

   overriding procedure Rollback (Item : in out Version_Object);

   overriding procedure Release (Item : in out Version_Object);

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
         --  over from, which Create_Server attaches it with, or 0.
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

   Ended_Version : exception;

   The_File    : aliased File_Object;
   The_Version : aliased Version_Object;
   Readers     : Reader_Access;
   --  Every reader that has been opened, open or not.
   Writers     : Writer_Access;
   --  Every writer that has been opened, open or not.

   Endpoint_Version : aliased Version_Object;
   Endpoint_Reader  : aliased Reader_Object;
   Endpoint_Writer  : aliased Writer_Object;
   --  Objects that are attached when the server starts, and never given
   --  out. A server package registers its endpoints when its first object
   --  is attached, so without them, a version that had opened a version,
   --  a reader or a writer, would have endpoints that a new version that
   --  hasn't lacks, and the kernel would refuse to swap them (#866). The
   --  reader and writer have ended, so a call to them fails.

   Service_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   File_Id     : Rose.Objects.Capability_Identifier := 0;
   Version_Id  : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the file and its version had in the version
   --  of the program that this one took over from, or 0.
   Taken_Over  : Boolean := False;
   --  The state was read, from an old version or a saved one.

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

   -------------
   -- Changed --
   -------------

   procedure Changed (Buffer : Buffer_Index) is
      Length : constant Storage_Count := Length_Of (Buffer);
      Reader : Reader_Access := Readers;
   begin
      Lines (Buffer).Valid := False;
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

   ----------------
   -- Check_Line --
   ----------------

   procedure Check_Line (Text : String) is
   begin
      if (for some Ch of Text => Character'Pos (Ch) = 10) then
         raise Constraint_Error with "a line has no line feed";
      end if;
   end Check_Line;

   ------------
   -- Commit --
   ------------

   --  The version stays open, as a copy of what was committed.

   overriding procedure Commit (Item : in out Version_Object) is
   begin
      Copy (From => Version_Buffer, To => File_Buffer);
   end Commit;

   ----------
   -- Copy --
   ----------

   --  The copy is made first, so that To changes only once it has
   --  succeeded, and then moved into To, which frees what To had.

   procedure Copy (From, To : Buffer_Index) is
      Length : constant Storage_Count := Length_Of (From);
      Reader : Reader_Access := Readers;
      Copied : Byte_Vectors.Vector := Contents (From);
   begin
      Contents (To).Move (Copied);
      Lines (To).Valid := False;
      while Reader /= null loop
         if Reader.Open
           and then Reader.Buffer = To
           and then Reader.Position > Length
         then
            Reader.Position := Length;
         end if;
         Reader := Reader.Next;
      end loop;
   end Copy;

   -------------------
   -- Create_Server --
   -------------------

   --  The file is attached first, so that a fresh one gets the first
   --  identifier. A server that took over attaches each object with the
   --  identifier it had, which the caps that clients hold name.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      Reader : Reader_Access := Readers;
      Writer : Writer_Access := Writers;
   begin
      if not Taken_Over then
         Service_Cap := Cap_Set_Service;
      end if;

      File_Interfaces.Attach (Context, The_File'Access, File_Id);
      if The_Version.Open then
         Version_Server.Attach (Context, The_Version'Access, Version_Id);
      end if;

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

      Endpoint_Reader.Ended := True;
      Endpoint_Writer.Ended := True;
      Version_Server.Attach (Context, Endpoint_Version'Access);
      Reader_Server.Attach (Context, Endpoint_Reader'Access);
      Writer_Server.Attach (Context, Endpoint_Writer'Access);

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Service_Cap);

      Served := The_File.Writable_File_Cap;
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -----------------
   -- Delete_Line --
   -----------------

   overriding procedure Delete_Line
     (Item  : in out Version_Object;
      Index : Positive)
   is
      First, Next : Positive;
      Last        : Natural;
   begin
      Find_Line (Version_Buffer, Index, First, Last, Next);
      Splice (Version_Buffer, First, Next - First, "", Ending => False);
   end Delete_Line;

   -----------
   -- Empty --
   -----------

   procedure Empty (Buffer : Buffer_Index) is
   begin
      Contents (Buffer) := Byte_Vectors.Empty_Vector;
      Lines (Buffer).Valid := False;
   end Empty;

   ---------------
   -- Find_Line --
   ---------------

   procedure Find_Line
     (Buffer : Buffer_Index;
      Index  : Positive;
      First  : out Positive;
      Last   : out Natural;
      Next   : out Positive)
   is
      Source : Byte_Vectors.Vector renames Contents (Buffer);
      Count  : constant Natural := Line_Count (Buffer);
      Starts : Start_Vectors.Vector renames Lines (Buffer).Starts;
   begin
      if Index > Count then
         raise Constraint_Error with "no such line";
      end if;

      First := Starts.Element (Index);
      Next :=
        (if Index < Count then Starts.Element (Index + 1)
         else Natural (Source.Length) + 1);
      Last := Next - 1;
      if Last >= First and then Source.Element (Last) = Line_Feed then
         Last := Last - 1;
         if Last >= First and then Source.Element (Last) = Carriage_Return
         then
            Last := Last - 1;
         end if;
      end if;
   end Find_Line;

   --------------
   -- Get_Line --
   --------------

   function Get_Line
     (Buffer : Buffer_Index;
      Index  : Positive)
      return String
   is
      Source      : Byte_Vectors.Vector renames Contents (Buffer);
      First, Next : Positive;
      Last        : Natural;
   begin
      Find_Line (Buffer, Index, First, Last, Next);
      return Result : String (1 .. Last - First + 1) do
         for I in Result'Range loop
            Result (I) :=
              Character'Val (Source.Element (First + I - 1));
         end loop;
      end return;
   end Get_Line;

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
      Target   : Byte_Vectors.Vector renames Contents (Buffer);
      Capacity : constant Count_Type := Target.Capacity;
      Doubled  : constant Count_Type :=
        (if Capacity > Count_Type'Last / 2 then Length
         else Count_Type'Max (2 * Capacity, Chunk_Length));
   begin
      if Length > Capacity then
         Target.Reserve_Capacity (Count_Type'Max (Length, Doubled));
      end if;
   end Grow;

   -----------------
   -- Insert_Line --
   -----------------

   --  A line added after a last line that has no line feed gives that
   --  line one first.

   overriding procedure Insert_Line
     (Item   : in out Version_Object;
      Before : Positive;
      Text   : String)
   is
      Source : Byte_Vectors.Vector renames Contents (Version_Buffer);
      Count  : constant Natural := Line_Count (Version_Buffer);
   begin
      Check_Line (Text);
      if Before <= Count then
         Splice
           (Version_Buffer, Lines (Version_Buffer).Starts.Element (Before),
            0, Text, Ending => True);
      elsif Before = Count + 1 then
         if not Source.Is_Empty
           and then Source.Last_Element /= Line_Feed
         then
            Splice
              (Version_Buffer, Natural (Source.Length) + 1, 0, "",
               Ending => True);
         end if;
         Splice
           (Version_Buffer, Natural (Source.Length) + 1, 0, Text,
            Ending => True);
      else
         raise Constraint_Error with "no such line";
      end if;
   end Insert_Line;

   ----------------
   -- Line_Count --
   ----------------

   function Line_Count (Buffer : Buffer_Index) return Natural is
      Index  : Line_Index renames Lines (Buffer);
      Source : Byte_Vectors.Vector renames Contents (Buffer);
   begin
      if not Index.Valid then
         Index.Starts.Clear;
         if not Source.Is_Empty then
            Index.Starts.Append (1);
            for Position in 1 .. Natural (Source.Length) - 1 loop
               if Source.Element (Position) = Line_Feed then
                  Index.Starts.Append (Position + 1);
               end if;
            end loop;
         end if;
         Index.Valid := True;
      end if;
      return Natural (Index.Starts.Length);
   end Line_Count;

   -----------------
   -- New_Version --
   -----------------

   --  A version starts as a copy of the file.

   overriding function New_Version
     (Item : in out File_Object)
      return Version_Class
   is
   begin
      if The_Version.Open then
         raise Constraint_Error with "the file already has a version";
      end if;

      Copy (From => File_Buffer, To => Version_Buffer);
      The_Version.Open := True;
      Version_Server.Attach (Context, The_Version'Access);

      --  The result is a Transactional_Writable_File client of the
      --  version's own cap, which is a Text.Transactional_Lines cap. The
      --  generated handler sends the result's Transactional_Writable_File
      --  cap, which a Transactional_Lines client would ask this server
      --  for, as an ancestor's, while it is still handling this call.

      return Rose.Interfaces.Files.Transactional_Writable_File.Client.From_Cap
        (The_Version.Transactional_Lines_Cap);
   end New_Version;

   -----------------
   -- New_Version --
   -----------------

   overriding function New_Version
     (Item : in out Version_Object)
      return Version_Class
   is (raise Constraint_Error with "a version has no versions");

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
     (Buffer : Buffer_Index;
      Empty  : Boolean)
      return Writer_Class
   is
      Writer : Writer_Access := Writers;
   begin
      if Empty then
         File_Server.Empty (Buffer);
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
      Source   : Byte_Vectors.Vector renames Contents (Item.Buffer);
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
            Contents (Buffer).Append (Element);
         end loop;
         Left := Left - Storage_Count (Last);
      end loop;
      Lines (Buffer).Valid := False;
   end Read_Contents;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      Version : Rose.Words.Word_32;
      Count   : Natural;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "file: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, File_Id);
      Read_Contents (Stream, File_Buffer);
      Read_Contents (Stream, Version_Buffer);
      Boolean'Read (Stream, The_Version.Open);
      if The_Version.Open then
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
            Writer.Open := True;
            Writer.Next := Writers;
            Writers := Writer;
         end;
      end loop;

      Service_Cap := Named.Cap (Service_Name);
      if Service_Cap = Rose.Capabilities.Null_Capability then
         raise Rose.Replacement.Bad_State with "file: no " & Service_Name;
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

   --  What wasn't committed is dropped, and the version's readers and
   --  writers end with it: their caps still reach them until their
   --  holders release them, but they raise Ended_Version. The generated
   --  handler then detaches the version.

   overriding procedure Release (Item : in out Version_Object) is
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
      Item.Open := False;
   end Release;

   -------------
   -- Release --
   -------------

   --  The generated handler then detaches the writer.

   overriding procedure Release (Item : in out Writer_Object) is
   begin
      Item.Open := False;
   end Release;

   ------------------
   -- Replace_Line --
   ------------------

   --  The line keeps its ending, a line feed or a carriage return and a
   --  line feed, or none for a last line without one.

   overriding procedure Replace_Line
     (Item  : in out Version_Object;
      Index : Positive;
      Text  : String)
   is
      First, Next : Positive;
      Last        : Natural;
   begin
      Check_Line (Text);
      Find_Line (Version_Buffer, Index, First, Last, Next);
      Splice (Version_Buffer, First, Last - First + 1, Text,
              Ending => False);
   end Replace_Line;

   --------------
   -- Rollback --
   --------------

   overriding procedure Rollback (Item : in out Version_Object) is
   begin
      Copy (From => File_Buffer, To => Version_Buffer);
   end Rollback;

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

   ------------
   -- Splice --
   ------------

   procedure Splice
     (Buffer : Buffer_Index;
      First  : Positive;
      Count  : Natural;
      Text   : String;
      Ending : Boolean)
   is
      use Ada.Containers;
      Target : Byte_Vectors.Vector renames Contents (Buffer);
      Added  : constant Count_Type :=
        Count_Type (Text'Length) + (if Ending then 1 else 0);
      Piece  : Byte_Vectors.Vector;
   begin
      Piece.Reserve_Capacity (Added);
      for Ch of Text loop
         Piece.Append (Stream_Element (Character'Pos (Ch)));
      end loop;
      if Ending then
         Piece.Append (Line_Feed);
      end if;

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
   end Splice;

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

   --  Room is made for all of Data before any of it is appended, so a
   --  write that fails leaves the buffer as it was.

   procedure Write
     (Buffer : Buffer_Index;
      Data   : Stream_Element_Array)
   is
      Target : Byte_Vectors.Vector renames Contents (Buffer);
   begin
      if Data'Length > Ada.Containers.Count_Type'Last - Target.Length then
         raise Constraint_Error with "the file is too long";
      end if;

      Grow (Buffer, Target.Length + Data'Length);
      for Element of Data loop
         Target.Append (Element);
      end loop;
      Lines (Buffer).Valid := False;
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
      Write (Item.Buffer, Buffer);
   end Write;

   --------------------
   -- Write_Contents --
   --------------------

   procedure Write_Contents
     (Stream : not null access Root_Stream_Type'Class;
      Buffer : Buffer_Index;
      Length : Storage_Count)
   is
      Source : Byte_Vectors.Vector renames Contents (Buffer);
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

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      --  Its one cap, Cap_Set_Service, is its command's argument, which
      --  Rose.Replacement hands over (#901).
      Count  : Natural := 0;
      Reader : Reader_Access := Readers;
      Writer : Writer_Access := Writers;
   begin
      Rose.Words.Word_32'Write (Stream, Format);
      Rose.Objects.Capability_Identifier'Write
        (Stream, File_Interfaces.Identifier_Of (Context, The_File'Access));
      Write_Contents (Stream, File_Buffer, Length_Of (File_Buffer));
      Write_Contents
        (Stream, Version_Buffer,
         (if The_Version.Open then Length_Of (Version_Buffer) else 0));
      Boolean'Write (Stream, The_Version.Open);
      if The_Version.Open then
         Rose.Objects.Capability_Identifier'Write
           (Stream, Version_Server.Identifier_Of
              (Context, The_Version'Access));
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
         end if;
         Writer := Writer.Next;
      end loop;

   end Write_State;

end File_Server;
