with System.Storage_Elements;

with Rose.Objects;
with Rose.Interfaces.Records.Sequence;
with Rose.Interfaces.Records.Writable_Sequence;

private with Rose.Interfaces.Records.Sequence.Client;
private with Rose.Interfaces.Records.Sequence_Version.Client;

generic
   type Element_Type is private;
   Type_Id : Rose.Objects.Endpoint_Id;
   with function Fields return System.Storage_Elements.Storage_Array;
   with function Encoded_Length
     (Item : Element_Type)
      return System.Storage_Elements.Storage_Count;
   with procedure Encode
     (Item   : Element_Type;
      Buffer : in out System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset);
   with procedure Decode
     (Buffer : System.Storage_Elements.Storage_Array;
      Last   : in out System.Storage_Elements.Storage_Offset;
      Item   : out Element_Type);
package Rose.Records.Direct is

   --  A record file read and written by row, as one record that the
   --  program was built with (ADR 0047, section 5; #1157), like
   --  Ada.Direct_IO. The formals are those of Rose.Lists.Typed: the
   --  record's type, its type id, its field table and its codec, as idle
   --  generates them in the record's package.
   --
   --  Opening a file compares its type id with Type_Id, and raises
   --  Type_Error if they differ, so a file is never read as a record it
   --  wasn't written as. A row written by a program built with an older or
   --  newer record still reads: the codec gives a field it doesn't have
   --  its default, and skips one it doesn't know (idle#114).
   --
   --  Rows change only through a version, which the program commits, as
   --  every writable file's version is (ADR 0026). A call that the records
   --  command refuses, such as one for a row that isn't there, raises
   --  Rose.Interfaces.Objects.Invocation_Error.

   type Count is range 0 .. Natural'Last;
   subtype Positive_Count is Count range 1 .. Count'Last;

   ----------
   -- File --
   ----------

   type File_Type is tagged limited private;
   --  A record file's rows, as Element_Type.

   procedure Open
     (File     : in out File_Type;
      Sequence : in out Rose.Interfaces.Records.Sequence
        .Sequence_Object'Class);
   --  Read Sequence's rows. Raises Type_Error if it is a list of another
   --  record. An empty record file, which has no record yet, opens, with
   --  no rows.

   function Is_Open (File : File_Type) return Boolean;

   procedure Close (File : in out File_Type)
     with Post => not Is_Open (File);
   --  Forget the file.

   function Size (File : in out File_Type) return Count
     with Pre => Is_Open (File);
   --  The number of rows.

   procedure Read
     (File : in out File_Type;
      Item : out Element_Type;
      From : Positive_Count)
     with Pre => Is_Open (File);
   --  The row From.

   -------------
   -- Version --
   -------------

   type Version_Type is tagged limited private;
   --  A version of a record file, whose changes the file has once they
   --  are committed.

   procedure Open
     (Version : in out Version_Type;
      File    : in out Rose.Interfaces.Records.Writable_Sequence
        .Writable_Sequence_Object'Class);
   --  A new version of File. Raises Type_Error, and releases the version,
   --  if File is a list of another record. If File has no record yet, the
   --  version is given the list's header first, which the file has once
   --  the version is committed.

   function Is_Open (Version : Version_Type) return Boolean;

   procedure Close (Version : in out Version_Type)
     with Post => not Is_Open (Version);
   --  Release the version. What wasn't committed is dropped.

   function Size (Version : in out Version_Type) return Count
     with Pre => Is_Open (Version);
   --  The number of rows in the version.

   procedure Read
     (Version : in out Version_Type;
      Item    : out Element_Type;
      From    : Positive_Count)
     with Pre => Is_Open (Version);
   --  The row From, as the version has it.

   procedure Append
     (Version : in out Version_Type;
      Item    : Element_Type)
     with Pre => Is_Open (Version);
   --  Add Item after the last row.

   procedure Replace
     (Version : in out Version_Type;
      Item    : Element_Type;
      At_Row  : Positive_Count)
     with Pre => Is_Open (Version);
   --  Make row At_Row Item.

   procedure Delete
     (Version : in out Version_Type;
      At_Row  : Positive_Count)
     with Pre => Is_Open (Version);
   --  Remove row At_Row. The rows after it move up by one.

   procedure Commit (Version : in out Version_Type)
     with Pre => Is_Open (Version);
   --  Give the file the changes since the last commit. The version stays
   --  open, for more.

   procedure Rollback (Version : in out Version_Type)
     with Pre => Is_Open (Version);
   --  Drop the changes since the last commit.

private

   type File_Type is tagged limited
      record
         Rows    : Rose.Interfaces.Records.Sequence.Client.Sequence_Client;
         Is_Open : Boolean := False;
      end record;

   type Version_Type is tagged limited
      record
         Rows    : Rose.Interfaces.Records.Sequence_Version.Client
           .Sequence_Version_Client;
         Is_Open : Boolean := False;
      end record;

   function Is_Open (File : File_Type) return Boolean
   is (File.Is_Open);

   function Is_Open (Version : Version_Type) return Boolean
   is (Version.Is_Open);

end Rose.Records.Direct;
