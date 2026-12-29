with Ada.Containers.Vectors;
with Interfaces;
with System.Storage_Elements;

with Rose.Lists.Schema;
with Rose.Objects;
with Rose.Server;
with Rose.Words;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Records.Sequence_Version;
with Rose.Interfaces.Records.Sequence_Version.Server;
with Rose.Interfaces.Records.Writable_Sequence;
with Rose.Interfaces.Records.Writable_Sequence.Server;

with File_Store;

package body Records_Server is

   --  The file's bytes, its version's, and its readers and writers are
   --  File_Store's, as the file command's are. What is here is the
   --  records: the file's and the version's objects, and an index of
   --  where each buffer's rows start.

   use Ada.Streams;
   use System.Storage_Elements;
   use File_Store;

   package File_Interfaces renames
     Rose.Interfaces.Records.Writable_Sequence.Server;
   package Files renames Rose.Interfaces.Records.Writable_Sequence;
   package Version_Server renames
     Rose.Interfaces.Records.Sequence_Version.Server;
   package Versions renames Rose.Interfaces.Records.Sequence_Version;

   subtype Value_Kind is Rose.Interfaces.Records.Sequence.Value_Kind;

   subtype Version_Class is
     Rose.Interfaces.Files.Transactional_Writable_File
       .Transactional_Writable_File_Object'Class;
   subtype Writer_Class is
     Rose.Interfaces.Streams.Releasable_Writer.Releasable_Writer_Object'Class;

   --  Rows (ADR 0047, section 5). Each buffer has an index of its list's
   --  record and of where each of its rows starts, made the first time a
   --  row is asked for after the buffer changes, from the records'
   --  lengths. The index isn't part of the state: it is made again from
   --  the contents.

   package Start_Vectors is
     new Ada.Containers.Vectors (Positive, Positive);

   type Row_Index is
      record
         Valid      : Boolean := False;
         Generation : Generation_Number := 0;
         --  The buffer's generation when the index was made.
         Has_Header : Boolean := False;
         --  False for an empty buffer, an empty list of no record.
         Schema     : Rose.Lists.Schema.Schema;
         Starts     : Start_Vectors.Vector;
         --  The position in the buffer of each row's first byte.
      end record;

   Rows : array (Buffer_Index) of Row_Index;

   No_Schema : Rose.Lists.Schema.Schema;
   --  The record of an empty list.

   procedure Make_Index (Buffer : Buffer_Index);
   --  Make Buffer's index if it is out of date. Raises
   --  Rose.Lists.Format_Error if Buffer isn't a list.

   function List_Header (Buffer : Buffer_Index) return Stream_Element_Array;
   --  The header of the list that Buffer holds, for a writer that
   --  appends a list to it (File_Store.Open_Writer, #1755), or nothing
   --  if Buffer is empty or isn't a list.

   function Schema_Of
     (Buffer : Buffer_Index)
      return Rose.Lists.Schema.Schema;

   function Row_Count (Buffer : Buffer_Index) return Natural;

   procedure Find_Row
     (Buffer : Buffer_Index;
      Row    : Positive;
      First  : out Positive;
      Length : out Storage_Count);
   --  Row Row of Buffer is Length bytes from First. Raises
   --  Constraint_Error if there is no row Row.

   function Row_Bytes
     (Buffer : Buffer_Index;
      Row    : Positive)
      return Storage_Array;

   procedure Check_Field
     (Buffer : Buffer_Index;
      Field  : Positive);
   --  Raise Constraint_Error if Buffer's record has no value Field.

   function Field_Name
     (Buffer : Buffer_Index;
      Field  : Positive)
      return String;

   function Field_Kind
     (Buffer : Buffer_Index;
      Field  : Positive)
      return Value_Kind;

   function Get_Unsigned
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Rose.Words.Word_64;

   function Get_Signed
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Interfaces.Integer_64;

   function Get_Boolean
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Boolean;

   function Get_Enumeration
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return String;

   function Get_String
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return String;

   procedure Read_Row
     (Buffer : Buffer_Index;
      Row    : Positive;
      Target : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   function To_Piece
     (Encoding : Stream_Element_Array)
      return Byte_Vectors.Vector;
   --  Encoding, which must be one record's whole encoding: its first word
   --  gives its length, which is Encoding'Length. Raises Constraint_Error
   --  otherwise, or if the version has no header.

   --  The file is an object served through Records.Writable_Sequence. Its
   --  File_Cap is that of its Records.Sequence interface, which the
   --  directory gives readers (ADR 0047, section 1).

   type File_Object is
     limited new File_Interfaces.Writable_Sequence_Interface
   with null record;

   overriding function Readable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Readable_Interface));

   overriding function File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Sequence_Interface));

   overriding function Sequence_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Sequence_Interface));

   overriding function Writable_File_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item));

   overriding function Rewritable_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of
         (Context, Item, Files.Rewritable_Interface));

   overriding function Writable_Sequence_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item));

   overriding function Timestamped_Cap
     (Item : in out File_Object)
      return Rose.Capabilities.Capability
   is (File_Interfaces.Cap_Of (Context, Item, Files.Timestamped_Interface));

   overriding function Type_Id
     (Item : in out File_Object)
      return Rose.Objects.Endpoint_Id
   is (Rose.Objects.Endpoint_Id (Schema_Of (File_Buffer).Type_Id));

   overriding function Row_Count
     (Item : in out File_Object)
      return Natural
   is (Row_Count (File_Buffer));

   overriding function Field_Count
     (Item : in out File_Object)
      return Natural
   is (Schema_Of (File_Buffer).Value_Count);

   overriding function Field_Name
     (Item  : in out File_Object;
      Field : Positive)
      return String
   is (Field_Name (File_Buffer, Field));

   overriding function Field_Kind
     (Item  : in out File_Object;
      Field : Positive)
      return Value_Kind
   is (Field_Kind (File_Buffer, Field));

   overriding function Get_Unsigned
     (Item  : in out File_Object;
      Row   : Positive;
      Field : Positive)
      return Rose.Words.Word_64
   is (Get_Unsigned (File_Buffer, Row, Field));

   overriding function Get_Signed
     (Item  : in out File_Object;
      Row   : Positive;
      Field : Positive)
      return Interfaces.Integer_64
   is (Get_Signed (File_Buffer, Row, Field));

   overriding function Get_Boolean
     (Item  : in out File_Object;
      Row   : Positive;
      Field : Positive)
      return Boolean
   is (Get_Boolean (File_Buffer, Row, Field));

   overriding function Get_Enumeration
     (Item  : in out File_Object;
      Row   : Positive;
      Field : Positive)
      return String
   is (Get_Enumeration (File_Buffer, Row, Field));

   overriding function Get_String
     (Item  : in out File_Object;
      Row   : Positive;
      Field : Positive)
      return String
   is (Get_String (File_Buffer, Row, Field));

   overriding procedure Read_Row
     (Item   : in out File_Object;
      Row    : Positive;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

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
   is (Open_Writer (File_Buffer, Empty => False, List_Append => True));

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

   --  The version is an object served through Records.Sequence_Version
   --  (ADR 0026, ADR 0047 section 5). The file has at most one at a time.
   --  Releasing it detaches it, and New_Version attaches the same object
   --  again, with a new identifier, so that the caps of a released version
   --  fail.

   type Version_Object is
     limited new Version_Server.Sequence_Version_Interface with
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
   is (Version_Server.Cap_Of (Context, Item, Versions.Sequence_Interface));

   overriding function Sequence_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Sequence_Interface));

   overriding function Writable_File_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Writable_Sequence_Interface));

   overriding function Rewritable_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Rewritable_Interface));

   overriding function Writable_Sequence_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of
         (Context, Item, Versions.Writable_Sequence_Interface));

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

   overriding function Sequence_Version_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item));

   overriding function Timestamped_Cap
     (Item : in out Version_Object)
      return Rose.Capabilities.Capability
   is (Version_Server.Cap_Of (Context, Item, Versions.Timestamped_Interface));

   overriding function Type_Id
     (Item : in out Version_Object)
      return Rose.Objects.Endpoint_Id
   is (Rose.Objects.Endpoint_Id (Schema_Of (Version_Buffer).Type_Id));

   overriding function Row_Count
     (Item : in out Version_Object)
      return Natural
   is (Row_Count (Version_Buffer));

   overriding function Field_Count
     (Item : in out Version_Object)
      return Natural
   is (Schema_Of (Version_Buffer).Value_Count);

   overriding function Field_Name
     (Item  : in out Version_Object;
      Field : Positive)
      return String
   is (Field_Name (Version_Buffer, Field));

   overriding function Field_Kind
     (Item  : in out Version_Object;
      Field : Positive)
      return Value_Kind
   is (Field_Kind (Version_Buffer, Field));

   overriding function Get_Unsigned
     (Item  : in out Version_Object;
      Row   : Positive;
      Field : Positive)
      return Rose.Words.Word_64
   is (Get_Unsigned (Version_Buffer, Row, Field));

   overriding function Get_Signed
     (Item  : in out Version_Object;
      Row   : Positive;
      Field : Positive)
      return Interfaces.Integer_64
   is (Get_Signed (Version_Buffer, Row, Field));

   overriding function Get_Boolean
     (Item  : in out Version_Object;
      Row   : Positive;
      Field : Positive)
      return Boolean
   is (Get_Boolean (Version_Buffer, Row, Field));

   overriding function Get_Enumeration
     (Item  : in out Version_Object;
      Row   : Positive;
      Field : Positive)
      return String
   is (Get_Enumeration (Version_Buffer, Row, Field));

   overriding function Get_String
     (Item  : in out Version_Object;
      Row   : Positive;
      Field : Positive)
      return String
   is (Get_String (Version_Buffer, Row, Field));

   overriding procedure Read_Row
     (Item   : in out Version_Object;
      Row    : Positive;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding procedure Append_Row
     (Item     : in out Version_Object;
      Encoding : Stream_Element_Array);

   overriding procedure Set_Row
     (Item     : in out Version_Object;
      Row      : Positive;
      Encoding : Stream_Element_Array);

   overriding procedure Delete_Row
     (Item : in out Version_Object;
      Row  : Positive);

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
   is (Open_Writer (Version_Buffer, Empty => False, List_Append => True));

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
   -- Append_Row --
   ----------------

   overriding procedure Append_Row
     (Item     : in out Version_Object;
      Encoding : Stream_Element_Array)
   is
      Piece : constant Byte_Vectors.Vector := To_Piece (Encoding);
   begin
      Splice
        (Version_Buffer, Natural (Length_Of (Version_Buffer)) + 1, 0, Piece);
   end Append_Row;

   -----------------
   -- Check_Field --
   -----------------

   procedure Check_Field
     (Buffer : Buffer_Index;
      Field  : Positive)
   is
   begin
      if Field > Schema_Of (Buffer).Value_Count then
         raise Constraint_Error with "no such field";
      end if;
   end Check_Field;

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

   --  As the file command's: the file is attached first, so that a fresh
   --  one gets the first identifier, and a server that took over attaches
   --  each object with the identifier it had.

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
   begin
      Set_Service (Cap_Set_Service);
      Start_Times (Clock);
      Set_List_Header (List_Header'Access);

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

   ----------------
   -- Delete_Row --
   ----------------

   overriding procedure Delete_Row
     (Item : in out Version_Object;
      Row  : Positive)
   is
      First  : Positive;
      Length : Storage_Count;
   begin
      Find_Row (Version_Buffer, Row, First, Length);
      Splice (Version_Buffer, First, Natural (Length),
              Byte_Vectors.Empty_Vector);
   end Delete_Row;

   ----------------
   -- Field_Kind --
   ----------------

   function Field_Kind
     (Buffer : Buffer_Index;
      Field  : Positive)
      return Value_Kind
   is
      use Rose.Interfaces.Records.Sequence;
   begin
      Check_Field (Buffer, Field);
      case Schema_Of (Buffer).Value_Kind (Field) is
         when Rose.Lists.Unsigned_Field    => return Unsigned_Value;
         when Rose.Lists.Signed_Field      => return Signed_Value;
         when Rose.Lists.Boolean_Field     => return Boolean_Value;
         when Rose.Lists.Enumeration_Field => return Enumeration_Value;
         when Rose.Lists.String_Field      => return String_Value;
         when Rose.Lists.Record_Field      =>
            raise Program_Error with "a record field isn't a value";
      end case;
   end Field_Kind;

   ----------------
   -- Field_Name --
   ----------------

   function Field_Name
     (Buffer : Buffer_Index;
      Field  : Positive)
      return String
   is
   begin
      Check_Field (Buffer, Field);
      return Schema_Of (Buffer).Value_Name (Field);
   end Field_Name;

   --------------
   -- Find_Row --
   --------------

   procedure Find_Row
     (Buffer : Buffer_Index;
      Row    : Positive;
      First  : out Positive;
      Length : out Storage_Count)
   is
      Count  : constant Natural := Row_Count (Buffer);
      Starts : Start_Vectors.Vector renames Rows (Buffer).Starts;
   begin
      if Row > Count then
         raise Constraint_Error with "no such row";
      end if;

      First := Starts.Element (Row);
      Length :=
        Storage_Count
          ((if Row < Count then Starts.Element (Row + 1)
            else Natural (Length_Of (Buffer)) + 1)
           - First);
   end Find_Row;

   -----------------
   -- Get_Boolean --
   -----------------

   function Get_Boolean
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Boolean
   is
   begin
      Check_Field (Buffer, Field);
      return Schema_Of (Buffer).Get_Boolean (Field, Row_Bytes (Buffer, Row));
   end Get_Boolean;

   ---------------------
   -- Get_Enumeration --
   ---------------------

   function Get_Enumeration
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return String
   is
   begin
      Check_Field (Buffer, Field);
      return Schema_Of (Buffer).Get_Enumeration
        (Field, Row_Bytes (Buffer, Row));
   end Get_Enumeration;

   ----------------
   -- Get_Signed --
   ----------------

   function Get_Signed
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Interfaces.Integer_64
   is
   begin
      Check_Field (Buffer, Field);
      return Schema_Of (Buffer).Get_Signed (Field, Row_Bytes (Buffer, Row));
   end Get_Signed;

   ----------------
   -- Get_String --
   ----------------

   function Get_String
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return String
   is
   begin
      Check_Field (Buffer, Field);
      return Schema_Of (Buffer).Get_String (Field, Row_Bytes (Buffer, Row));
   end Get_String;

   ------------------
   -- Get_Unsigned --
   ------------------

   function Get_Unsigned
     (Buffer : Buffer_Index;
      Row    : Positive;
      Field  : Positive)
      return Rose.Words.Word_64
   is
   begin
      Check_Field (Buffer, Field);
      return Rose.Words.Word_64
        (Schema_Of (Buffer).Get_Unsigned (Field, Row_Bytes (Buffer, Row)));
   end Get_Unsigned;

   -----------------
   -- List_Header --
   -----------------

   function List_Header (Buffer : Buffer_Index) return Stream_Element_Array
   is
   begin
      Make_Index (Buffer);
      if not Rows (Buffer).Has_Header then
         return (1 .. 0 => 0);
      end if;

      declare
         Header : constant Storage_Array :=
           Slice
             (Buffer, 1,
              Rose.Lists.Schema.Header_Length
                (Slice (Buffer, 1, Rose.Lists.Schema.Header_Prefix)));
         Result : Stream_Element_Array (1 .. Header'Length);
      begin
         for I in Result'Range loop
            Result (I) :=
              Stream_Element (Header (Header'First + Storage_Offset (I) - 1));
         end loop;
         return Result;
      end;
   exception
      when Rose.Lists.Format_Error =>
         return (1 .. 0 => 0);
   end List_Header;

   ----------------
   -- Make_Index --
   ----------------

   --  The index is marked valid only once it is made, so a buffer that
   --  isn't a list fails again the next time it is asked.

   procedure Make_Index (Buffer : Buffer_Index) is
      Index  : Row_Index renames Rows (Buffer);
      Length : constant Storage_Count := Length_Of (Buffer);
   begin
      if Index.Valid and then Index.Generation = Generation (Buffer) then
         return;
      end if;

      Index.Valid := False;
      Index.Has_Header := False;
      Index.Schema := No_Schema;
      Index.Starts.Clear;

      if Length > 0 then
         declare
            Header_Length : constant Storage_Count :=
              Rose.Lists.Schema.Header_Length
                (Slice (Buffer, 1, Rose.Lists.Schema.Header_Prefix));
            Header        : constant Storage_Array :=
              Slice (Buffer, 1, Header_Length);
            Position      : Storage_Count := Header_Length + 1;
         begin
            if Header'Length < Header_Length then
               raise Rose.Lists.Format_Error with "header cut short";
            end if;
            Index.Schema := Rose.Lists.Schema.Read (Header);
            Index.Has_Header := True;

            while Position <= Length loop
               declare
                  Record_Length : constant Storage_Count :=
                    Rose.Lists.Schema.Record_Length
                      (Slice (Buffer, Positive (Position), 4));
               begin
                  if Position + Record_Length - 1 > Length then
                     raise Rose.Lists.Format_Error with "record cut short";
                  end if;
                  Index.Starts.Append (Positive (Position));
                  Position := Position + Record_Length;
               end;
            end loop;
         end;
      end if;

      Index.Valid := True;
      Index.Generation := Generation (Buffer);
   end Make_Index;

   -----------------
   -- New_Version --
   -----------------

   --  A version starts as a copy of the file. The result is a
   --  Transactional_Writable_File client of the version's own cap, as the
   --  file command's is, so that the generated handler doesn't call this
   --  server back for an ancestor's cap while it is handling this call.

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

      return Rose.Interfaces.Files.Transactional_Writable_File.Client.From_Cap
        (The_Version.Sequence_Version_Cap);
   end New_Version;

   -----------------
   -- New_Version --
   -----------------

   overriding function New_Version
     (Item : in out Version_Object)
      return Version_Class
   is (raise Constraint_Error with "a version has no versions");

   --------------
   -- Read_Row --
   --------------

   procedure Read_Row
     (Buffer : Buffer_Index;
      Row    : Positive;
      Target : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      First  : Positive;
      Length : Storage_Count;
   begin
      Find_Row (Buffer, Row, First, Length);
      declare
         Count : constant Stream_Element_Offset :=
           Stream_Element_Offset'Min
             (Target'Length, Stream_Element_Offset (Length));
      begin
         Last := Target'First + Count - 1;
         for I in 1 .. Count loop
            Target (Target'First + I - 1) :=
              Element (Buffer, First + Natural (I) - 1);
         end loop;
      end;
   end Read_Row;

   --------------
   -- Read_Row --
   --------------

   overriding procedure Read_Row
     (Item   : in out File_Object;
      Row    : Positive;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
   begin
      Read_Row (File_Buffer, Row, Buffer, Last);
   end Read_Row;

   --------------
   -- Read_Row --
   --------------

   overriding procedure Read_Row
     (Item   : in out Version_Object;
      Row    : Positive;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
   begin
      Read_Row (Version_Buffer, Row, Buffer, Last);
   end Read_Row;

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

   --------------
   -- Rollback --
   --------------

   overriding procedure Rollback (Item : in out Version_Object) is
   begin
      Copy (From => File_Buffer, To => Version_Buffer);
   end Rollback;

   ---------------
   -- Row_Bytes --
   ---------------

   function Row_Bytes
     (Buffer : Buffer_Index;
      Row    : Positive)
      return Storage_Array
   is
      First  : Positive;
      Length : Storage_Count;
   begin
      Find_Row (Buffer, Row, First, Length);
      return Slice (Buffer, First, Length);
   end Row_Bytes;

   ---------------
   -- Row_Count --
   ---------------

   function Row_Count (Buffer : Buffer_Index) return Natural is
   begin
      Make_Index (Buffer);
      return Natural (Rows (Buffer).Starts.Length);
   end Row_Count;

   ---------------
   -- Schema_Of --
   ---------------

   function Schema_Of
     (Buffer : Buffer_Index)
      return Rose.Lists.Schema.Schema
   is
   begin
      Make_Index (Buffer);
      return Rows (Buffer).Schema;
   end Schema_Of;

   -------------
   -- Set_Row --
   -------------

   overriding procedure Set_Row
     (Item     : in out Version_Object;
      Row      : Positive;
      Encoding : Stream_Element_Array)
   is
      Piece  : constant Byte_Vectors.Vector := To_Piece (Encoding);
      First  : Positive;
      Length : Storage_Count;
   begin
      Find_Row (Version_Buffer, Row, First, Length);
      Splice (Version_Buffer, First, Natural (Length), Piece);
   end Set_Row;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   --------------
   -- To_Piece --
   --------------

   function To_Piece
     (Encoding : Stream_Element_Array)
      return Byte_Vectors.Vector
   is
      Prefix : Storage_Array (1 .. 4) := (others => 0);
   begin
      Make_Index (Version_Buffer);
      if not Rows (Version_Buffer).Has_Header then
         raise Constraint_Error with "the file has no header";
      elsif Encoding'Length < 4 then
         raise Constraint_Error with "a row is shorter than its header";
      end if;

      for I in Prefix'Range loop
         Prefix (I) :=
           Storage_Element
             (Encoding (Encoding'First + Stream_Element_Offset (I) - 1));
      end loop;
      if Rose.Lists.Schema.Record_Length (Prefix) /= Encoding'Length then
         raise Constraint_Error with "a row's length isn't its encoding's";
      end if;

      return Piece : Byte_Vectors.Vector do
         Piece.Reserve_Capacity (Encoding'Length);
         for Element of Encoding loop
            Piece.Append (Element);
         end loop;
      end return;
   end To_Piece;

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

end Records_Server;
