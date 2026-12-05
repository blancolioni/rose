with System;

package Rose.File_Streams is

   --  The files that Ada.Text_IO opens by name (ADR 0045). Interfaces
   --  .C_Streams holds their streams, with the standard streams, and
   --  buffers them; a provider opens, reads, writes and closes the files
   --  behind them. The run-time system has no provider of its own: the
   --  userland library's Rose.Paths sets one when a command is given a
   --  current directory or the names role, or when the program names a
   --  directory itself. Without a provider, opening a file fails with
   --  Name_Error, as it did before.
   --
   --  Each file is its own transaction (ADR 0026). A file is committed
   --  only when the program closes it itself (Ada.Text_IO.Close): one that
   --  is still open when the program ends, or that GNAT's finalization
   --  closes, is released without a commit, so a program that fails part
   --  way leaves the files it was writing as they were (ADR 0045,
   --  section 5).

   Max_Files : constant := 8;
   --  The most files a program has open at once. Opening another fails
   --  with Use_Error.

   First_File_Stream : constant := 4;
   Last_File_Stream  : constant := First_File_Stream + Max_Files - 1;
   --  The streams of files, after the three standard streams.

   subtype File_Stream is Integer
     range First_File_Stream .. Last_File_Stream;

   type File_Mode is (Read_File, Write_File, Append_File);
   --  Read_File reads the file from its start; Write_File empties it and
   --  writes it; Append_File writes after what it has.

   type Open_Result is (Opened, Not_Found, Not_Allowed, Failed);
   --  Not_Found: the name is refused, or names nothing (Name_Error).
   --  Not_Allowed: the program doesn't have the right (Use_Error).
   --  Failed: the file's server failed the call (Use_Error).

   type File_Provider is limited interface;

   procedure Open
     (Provider : in out File_Provider;
      File     : File_Stream;
      Name     : String;
      Mode     : File_Mode;
      Result   : out Open_Result)
   is abstract;
   --  Open the file Name as File, for Mode.

   function Exists
     (Provider : in out File_Provider;
      Name     : String)
      return Boolean
   is abstract;
   --  Name names a file that the program can reach.

   procedure Reopen
     (Provider : in out File_Provider;
      File     : File_Stream;
      Mode     : File_Mode;
      Result   : out Open_Result)
   is abstract;
   --  Go back to the start of File, for Mode (Ada.Text_IO.Reset). What
   --  has been written to it stays, uncommitted.

   procedure Read
     (Provider : in out File_Provider;
      File     : File_Stream;
      Buffer   : out String;
      Last     : out Natural)
   is abstract;
   --  Read the next part of File into Buffer, up to Last. Last is
   --  Buffer'First - 1 at the end of the file, or if it can't be read.

   procedure Write
     (Provider : in out File_Provider;
      File     : File_Stream;
      Text     : String;
      Written  : out Boolean)
   is abstract;
   --  Write Text at the end of File. Written is False if it failed.

   type Byte_Count is range 0 .. Long_Long_Integer'Last;

   procedure Size
     (Provider : in out File_Provider;
      File     : File_Stream;
      Size     : out Byte_Count;
      Known    : out Boolean)
   is abstract;
   --  The size of File as it is now, with what has been written to it and
   --  sent (#1425). Known is False for a file that has no size, such as a
   --  special file's reader, or if its server failed the call.

   procedure Close
     (Provider  : in out File_Provider;
      File      : File_Stream;
      Commit    : Boolean;
      Committed : out Boolean)
   is abstract;
   --  Commit File if Commit, then release it. Committed is False if the
   --  commit failed; File is released whatever happens.

   procedure Set_Provider (Provider : not null access File_Provider'Class);
   --  Open files with Provider from now on.

   function Has_Provider return Boolean;

   function Provider return not null access File_Provider'Class
     with Pre => Has_Provider;

   --  The state of each file stream, which Interfaces.C_Streams sets.

   procedure Set_Open (File : File_Stream; Mode : File_Mode);
   --  File has been opened for Mode.

   procedure Set_Mode (File : File_Stream; Mode : File_Mode);
   --  File has been reopened for Mode.

   procedure Set_Closed (File : File_Stream);
   --  File's stream is closed, and can be used again.

   function Is_Open (File : File_Stream) return Boolean;
   --  File's stream is in use, released or not.

   function Is_Released (File : File_Stream) return Boolean;
   --  Release_All has released File: reading it gives nothing, writing it
   --  is lost, and closing it only frees its stream.

   function Mode (File : File_Stream) return File_Mode
     with Pre => Is_Open (File);

   procedure Commit_On_Close (Stream : System.Address);
   --  The program is closing Stream itself, so closing it commits it.
   --  Ada.Text_IO.Close calls this before it closes the file; nothing
   --  else does, so a close from GNAT's finalization doesn't commit.

   function Take_Commit (File : File_Stream) return Boolean;
   --  Whether Commit_On_Close was called for File since it was opened,
   --  and forget that it was.

   procedure Release_All;
   --  Release every file that is still open, without a commit. The
   --  command's reply calls this (Rose.Command_Line.Launch), whether the
   --  command completed or failed, before its caller goes on.

end Rose.File_Streams;
