with Ada.Containers.Vectors;
with System.Storage_Elements;

with Rose.Objects;
with Rose.Server;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Text.Transactional_Lines;
with Rose.Interfaces.Text.Transactional_Lines.Server;
with Rose.Interfaces.Text.Writable_Lines;
with Rose.Interfaces.Text.Writable_Lines.Server;

with File_Store;

package body File_Server is

   --  The file's bytes, its version's, and its readers and writers are
   --  File_Store's, which the records command shares (ADR 0047, section
   --  1). What is here is the text: the file's and the version's objects,
   --  and an index of each buffer's lines.

   use Ada.Streams;
   use System.Storage_Elements;
   use File_Store;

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

   --  Lines (ADR 0047, section 6). Each buffer has an index of where its
   --  lines start, made the first time a line is asked for after the
   --  buffer changes, so a line is found without reading the file. The
   --  index isn't part of the state: it is made again from the contents.

   package Start_Vectors is
     new Ada.Containers.Vectors (Positive, Positive);

   type Line_Index is
      record
         Valid      : Boolean := False;
         Generation : Generation_Number := 0;
         --  The buffer's generation when the index was made.
         Starts     : Start_Vectors.Vector;
         --  The position in the buffer of each line's first byte.
      end record;

   Lines : array (Buffer_Index) of Line_Index;

   Line_Feed       : constant Stream_Element := 10;
   Carriage_Return : constant Stream_Element := 13;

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
   --  a line feed if Ending is True.

   procedure Check_Line (Text : String);
   --  Raise Constraint_Error if Text has a line feed.

   --  The file is an object served through Text.Writable_Lines, so that
   --  every ordinary file is text (ADR 0047, section 6). Its File_Cap is
   --  that of its Text.Lines interface, which the directory gives readers.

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

   overriding function Rewritable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of
         (Context, Item, Files.Rewritable_Interface));

   overriding function Writable_Lines_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item));

   overriding function Timestamped_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Timestamped_Interface));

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

   overriding function Created
     (Item : in out File_Object)
      return Rose.Interfaces.Core.Units.Time
   is (File_Store.Created);

   overriding function Modified
     (Item : in out File_Object)
      return Rose.Interfaces.Core.Units.Time
   is (File_Store.Modified (File_Buffer));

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

   overriding function Rewritable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Rewritable_Interface));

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

   overriding function Transactional_Rewritable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Transactional_Rewritable_Interface));

   overriding function Transactional_Lines_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item));

   overriding function Timestamped_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Timestamped_Interface));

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

   overriding function Created
     (Item : in out Version_Object)
      return Rose.Interfaces.Core.Units.Time
   is (File_Store.Created);

   overriding function Modified
     (Item : in out Version_Object)
      return Rose.Interfaces.Core.Units.Time
   is (File_Store.Modified (Version_Buffer));
   --  The time of the last write into the version, or the file's (ADR
   --  0053, section 3), so that a command holding a version sees its own
   --  edits.

   overriding procedure Commit (Item : in out Version_Object);

   overriding procedure Rollback (Item : in out Version_Object);

   overriding procedure Release (Item : in out Version_Object);

   The_File    : aliased File_Object;
   The_Version : aliased Version_Object;

   Endpoint_Version : aliased Version_Object;
   --  An object attached when the server starts, and never given out, as
   --  File_Store.Attach_Stream_Endpoints' are, for the version's
   --  endpoints (#866).

   File_Id     : Rose.Objects.Capability_Identifier := 0;
   Version_Id  : Rose.Objects.Capability_Identifier := 0;
   --  The identifiers that the file and its version had in the version
   --  of the program that this one took over from, or 0.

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

   -------------------
   -- Create_Server --
   -------------------

   --  The file is attached first, so that a fresh one gets the first
   --  identifier. A server that took over attaches each object with the
   --  identifier it had, which the caps that clients hold name.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Set_Service (Cap_Set_Service);
      Start_Times (Clock);

      File_Interfaces.Attach (Context, The_File'Access, File_Id);
      if The_Version.Open then
         Version_Server.Attach (Context, The_Version'Access, Version_Id);
      end if;

      Attach_Streams;

      Version_Server.Attach (Context, Endpoint_Version'Access);
      Attach_Stream_Endpoints;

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
      Count  : constant Natural := Line_Count (Buffer);
      Starts : Start_Vectors.Vector renames Lines (Buffer).Starts;
   begin
      if Index > Count then
         raise Constraint_Error with "no such line";
      end if;

      First := Starts.Element (Index);
      Next :=
        (if Index < Count then Starts.Element (Index + 1)
         else Natural (Length_Of (Buffer)) + 1);
      Last := Next - 1;
      if Last >= First and then Element (Buffer, Last) = Line_Feed then
         Last := Last - 1;
         if Last >= First
           and then Element (Buffer, Last) = Carriage_Return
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
      First, Next : Positive;
      Last        : Natural;
   begin
      Find_Line (Buffer, Index, First, Last, Next);
      return Result : String (1 .. Last - First + 1) do
         for I in Result'Range loop
            Result (I) :=
              Character'Val (Element (Buffer, First + I - 1));
         end loop;
      end return;
   end Get_Line;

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
      Count  : constant Natural := Line_Count (Version_Buffer);
      Length : constant Natural := Natural (Length_Of (Version_Buffer));
   begin
      Check_Line (Text);
      if Before <= Count then
         Splice
           (Version_Buffer, Lines (Version_Buffer).Starts.Element (Before),
            0, Text, Ending => True);
      elsif Before = Count + 1 then
         if Length > 0
           and then Element (Version_Buffer, Length) /= Line_Feed
         then
            Splice (Version_Buffer, Length + 1, 0, "", Ending => True);
         end if;
         Splice
           (Version_Buffer, Natural (Length_Of (Version_Buffer)) + 1, 0,
            Text, Ending => True);
      else
         raise Constraint_Error with "no such line";
      end if;
   end Insert_Line;

   ----------------
   -- Line_Count --
   ----------------

   function Line_Count (Buffer : Buffer_Index) return Natural is
      Index  : Line_Index renames Lines (Buffer);
      Length : constant Natural := Natural (Length_Of (Buffer));
   begin
      if not Index.Valid or else Index.Generation /= Generation (Buffer) then
         Index.Starts.Clear;
         if Length > 0 then
            Index.Starts.Append (1);
            for Position in 1 .. Length - 1 loop
               if Element (Buffer, Position) = Line_Feed then
                  Index.Starts.Append (Position + 1);
               end if;
            end loop;
         end if;
         Index.Valid := True;
         Index.Generation := Generation (Buffer);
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

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
   begin
      File_Store.Read_State
        (Stream, Named, File_Id, The_Version.Open, Version_Id);
   end Read_State;

   -------------
   -- Release --
   -------------

   --  What wasn't committed is dropped, and the version's readers and
   --  writers end with it. The generated handler then detaches the
   --  version.

   overriding procedure Release (Item : in out Version_Object) is
   begin
      End_Version;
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
      Piece : Byte_Vectors.Vector;
   begin
      Piece.Reserve_Capacity
        (Ada.Containers.Count_Type (Text'Length + (if Ending then 1 else 0)));
      for Ch of Text loop
         Piece.Append (Stream_Element (Character'Pos (Ch)));
      end loop;
      if Ending then
         Piece.Append (Line_Feed);
      end if;
      File_Store.Splice (Buffer, First, Count, Piece);
   end Splice;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
      pragma Unreferenced (Named);
      --  Its one cap, Cap_Set_Service, is its command's argument, which
      --  Rose.Replacement hands over (#901).
   begin
      File_Store.Write_State
        (Stream,
         File_Id      =>
           File_Interfaces.Identifier_Of (Context, The_File'Access),
         Version_Open => The_Version.Open,
         Version_Id   =>
           (if The_Version.Open
            then Version_Server.Identifier_Of (Context, The_Version'Access)
            else 0));
   end Write_State;

end File_Server;
