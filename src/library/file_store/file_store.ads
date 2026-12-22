with Ada.Containers.Vectors;
with Ada.Streams;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Objects;
with Rose.Replacement;
with Rose.Server;

with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Streams.Seekable_Reader;

package File_Store is

   --  What a server of one file keeps, whatever the file's kind (ADR 0047,
   --  section 1): the file's bytes and its version's (ADR 0026), the
   --  readers and writers opened on them (ADR 0009), and the state that a
   --  new version of the program takes over (ADR 0032, #867). The file
   --  command serves it as text, and the records command as records; each
   --  adds the file's and the version's objects, and an index of its own.

   use Ada.Streams;
   use System.Storage_Elements;

   Context : aliased Rose.Server.Server_Context;
   --  The server's context, which every object of the server is attached
   --  to.

   --  The file and its version each have a buffer, a vector on the heap,
   --  which grows as it is written (#760). The heap is a private segment
   --  of the process, so the contents persist as the rest of its memory
   --  does.

   type Buffer_Index is (File_Buffer, Version_Buffer);

   package Byte_Vectors is
     new Ada.Containers.Vectors (Positive, Stream_Element);

   function Element
     (Buffer   : Buffer_Index;
      Position : Positive)
      return Stream_Element;

   function Slice
     (Buffer : Buffer_Index;
      First  : Positive;
      Length : Storage_Count)
      return Storage_Array;
   --  Length bytes of Buffer from First, or as many as there are.

   function Length_Of (Buffer : Buffer_Index) return Storage_Count;

   type Generation_Number is mod 2 ** 32;

   function Generation (Buffer : Buffer_Index) return Generation_Number;
   --  A number that changes whenever Buffer does, so that an index made
   --  from its contents knows when to be made again.

   procedure Copy (From, To : Buffer_Index);
   --  Make the contents of To those of From, and move a reader of To that
   --  is past its new end back to it. If there is no memory for the copy,
   --  raise Storage_Error, and To is as it was.

   procedure Splice
     (Buffer : Buffer_Index;
      First  : Positive;
      Count  : Natural;
      Piece  : Byte_Vectors.Vector);
   --  Replace the Count bytes of Buffer from First with Piece, and move a
   --  reader past the new end back to it. Room is made first, so a splice
   --  that fails leaves the buffer as it was.

   function Open_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class;

   function Open_Seekable_Reader
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Streams.Seekable_Reader
        .Seekable_Reader_Object'Class;

   function Open_Writer
     (Buffer      : Buffer_Index;
      Empty       : Boolean;
      List_Append : Boolean := False)
      return Rose.Interfaces.Streams.Releasable_Writer
        .Releasable_Writer_Object'Class;
   --  A writer of Buffer, which is emptied first if Empty is True, and
   --  a reader past its new end moves back to it, as a seek past the end
   --  does (#215).
   --
   --  If List_Append, and not Empty, the writer appends a list to the
   --  list that Buffer holds (#1755): it holds what it is given until it
   --  has the whole of the list's header that it writes first, and if
   --  that is Buffer's header, as List_Header gives it, it writes only
   --  the records after it. A header that differs, of another record or
   --  another field table, or bytes that aren't a list, are refused: the
   --  write fails, nothing of them is written, and so does every write
   --  after it. If Buffer is empty, or isn't a list, the writer appends
   --  all it is given (ADR 0047, section 2).

   type List_Header_Function is
     access function (Buffer : Buffer_Index) return Stream_Element_Array;

   procedure Set_List_Header (Header : List_Header_Function);
   --  The function that gives the header of the list that a buffer
   --  holds, or nothing if it is empty or isn't a list, for a writer that
   --  appends a list. The records command sets it when it starts.

   procedure End_Version;
   --  The version has been released: drop its contents, and end its
   --  readers and writers, whose caps still reach them until their
   --  holders release them, but fail.

   Service_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The cap set server's Constructor, the server's one argument, which
   --  it names Cap_Set_Service, as its argument is named.

   procedure Set_Service (Cap : Rose.Capabilities.Capability);
   --  Cap is Service_Cap, unless the state was read, which gave it.

   --  Times (ADR 0053). The file keeps when it was created and when it
   --  last changed, reading the clock that its Clock_Service role gives
   --  it once for each change (section 4): a write to the file itself, or
   --  a version's commit, which copies the version into the file. The
   --  version has the time of the last write into it, which a copy from
   --  the file (a new version, or a rollback) clears. A server with no
   --  clock records 0, the epoch, for every time.

   procedure Start_Times (Clock : Rose.Capabilities.Capability);
   --  Read time from Clock, a Time.Clock cap, if it isn't null. A server
   --  that neither took over nor restored was created now.

   function Created return Rose.Interfaces.Core.Units.Time;

   function Modified
     (Buffer : Buffer_Index)
      return Rose.Interfaces.Core.Units.Time;
   --  The file's time of its last change, for File_Buffer, and for
   --  Version_Buffer the time of the last write into the version, or the
   --  file's if there has been none since it was copied from the file.

   procedure Write_State
     (Stream       : not null access Root_Stream_Type'Class;
      File_Id      : Rose.Objects.Capability_Identifier;
      Version_Open : Boolean;
      Version_Id   : Rose.Objects.Capability_Identifier);
   --  The state, given the identifiers of the file and of its version, if
   --  it is open.

   procedure Read_State
     (Stream       : not null access Root_Stream_Type'Class;
      Named        : Rose.Replacement.Named_Caps;
      File_Id      : out Rose.Objects.Capability_Identifier;
      Version_Open : out Boolean;
      Version_Id   : out Rose.Objects.Capability_Identifier);
   --  The state of the version that this one takes over from, or of a
   --  saved one, as Write_State wrote it. From a saved state, only the
   --  bytes and times are kept: the readers, writers and version are
   --  dropped, and Version_Open is False (Rose.Replacement
   --  .Started_From_Saved).

   procedure Attach_Streams;
   --  Attach the readers and writers that the state had, each with its
   --  old identifier.

   procedure Attach_Stream_Endpoints;
   --  Attach a reader and a writer that are never given out. A server
   --  package registers its endpoints when its first object is attached,
   --  so without them, a version that had opened a reader or a writer
   --  would have endpoints that a new version that hasn't lacks, and the
   --  kernel would refuse to swap them (#866). The reader and writer have
   --  ended, so a call to them fails. The server attaches an object for
   --  its version's endpoints too.

end File_Store;
