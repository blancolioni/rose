with System.OS_Lib;
with System.Storage_Elements;

--  System.File_IO is preelaborated, and so is this package, but the caps
--  of the standard streams are not known until a program runs, and nor
--  is the provider of files. Nothing here uses them while it is being
--  elaborated.

pragma Warnings (Off, "*categorization*");
pragma Warnings (Off, "*non-preelaborated*");
with Rose.Capabilities;
with Rose.File_Streams;
with Rose.Invocation;
with Rose.Standard_Streams;
with Rose.System_Calls.Client;
pragma Warnings (On, "*non-preelaborated*");
pragma Warnings (On, "*categorization*");

package body Interfaces.C_Streams is

   use type Rose.Capabilities.Capability;
   use type Rose.File_Streams.File_Mode;
   use type Rose.File_Streams.Open_Result;
   use type System.Address;
   use type System.CRTL.int64;
   use type System.CRTL.long;
   use type System.CRTL.size_t;
   use type System.Storage_Elements.Storage_Offset;

   package FS renames Rose.File_Streams;

   LF : constant Character := Character'Val (10);

   Buffer_Length : constant := 1024;

   Max_Name_Length : constant Natural := max_path_len;
   --  The longest name that fopen takes.

   --  A stream's handle is its index, as an address. The standard streams
   --  have no caps of their own: Cap asks Rose.Standard_Streams for them
   --  when they are used, because a command is only given its streams after
   --  elaboration. The streams after them are files opened by name, which
   --  Rose.File_Streams keeps the state of (ADR 0045).

   subtype Stream_Index is Integer range 1 .. FS.Last_File_Stream;
   subtype Standard_Index is Stream_Index range 1 .. 3;

   Standard_Input_Index  : constant Stream_Index := 1;
   Standard_Output_Index : constant Stream_Index := 2;
   Standard_Error_Index  : constant Stream_Index := 3;

   type Stream_State is
      record
         Out_Buffer : String (1 .. Buffer_Length);
         Out_Last   : Natural   := 0;
         In_Buffer  : String (1 .. Buffer_Length);
         In_First   : Positive  := 1;
         In_Last    : Natural   := 0;
         Pushed     : Boolean   := False;
         Pushed_Ch  : Character := LF;
         At_End     : Boolean   := False;
         Error      : Boolean   := False;
         --  A write to a file failed.
         Position   : int64     := 0;
         --  Where the program is in a file (#1425): how much of it has
         --  been read, or, for one being written, how much it has, since
         --  a file is only written at its end.
         Wanted     : int64     := -1;
         --  Where fseek put a file being read, which the next read goes to
         --  first, or -1. A seek only moves the file when it is read, so
         --  that Ada.Streams.Stream_IO's Size, which seeks to the end to
         --  ask for it, reads nothing.
      end record;

   Streams : array (Stream_Index) of Stream_State;

   function Index (Stream : FILEs) return Integer
   is (Integer'Base (System.Storage_Elements.To_Integer (Stream)));

   function Is_File (Index : Integer) return Boolean
   is (Index in FS.File_Stream and then FS.Is_Open (Index));
   --  Index is the stream of a file that is open.

   function Is_Stream (Stream : FILEs) return Boolean
   is (Index (Stream) in Standard_Index or else Is_File (Index (Stream)));

   function Handle (Index : Stream_Index) return FILEs
   is (System.Storage_Elements.To_Address
         (System.Storage_Elements.Integer_Address (Index)));

   function Cap (Index : Standard_Index) return Rose.Capabilities.Capability
   is (case Index is
          when Standard_Input_Index  => Rose.Standard_Streams.Standard_Input,
          when Standard_Output_Index => Rose.Standard_Streams.Standard_Output,
          when Standard_Error_Index  => Rose.Standard_Streams.Standard_Error);

   procedure Fill (Index : Stream_Index);
   --  Ask the stream for more input. In_Last is 0 afterwards if there is
   --  none.

   procedure Flush (Index : Stream_Index);
   --  Send what has been written to the stream.

   procedure Put (Index : Stream_Index; Item : Character);

   procedure Reset_Input (Index : Stream_Index);
   --  Forget what has been read from the stream and not taken.

   procedure Clear (Index : Stream_Index);
   --  Forget everything about the stream: what was read and not taken,
   --  what was written and not sent, its position, and any error.

   procedure Start_Position (File : FS.File_Stream; Mode : FS.File_Mode);
   --  File has been opened, or opened again, for Mode: it is at its start,
   --  or at its end for Append_File.

   function File_Size (File : FS.File_Stream) return int64;
   --  The size of File, from its provider, or -1 if it has none.

   procedure Settle (File : FS.File_Stream);
   --  Move File, which is being read, to where fseek put it, if it did:
   --  forward by skipping what is between, or back by reading it again
   --  from its start.

   function Char_At
     (Base   : System.Address;
      Offset : System.Storage_Elements.Storage_Offset)
      return Character;

   function C_Length (Text : chars) return Natural;
   --  The length of the NUL-terminated string at Text.

   function Mode_Of (mode : chars) return FS.File_Mode;
   --  The mode of a C mode string: "r" reads, "r+" appends, as
   --  System.File_IO opens an Append_File, and "w" and "w+" write a file
   --  from its start.

   function Set_Error (Result : FS.Open_Result) return FILEs;
   --  Set errno for an open that failed with Result, and return the null
   --  stream.

   function Unlink_Exported
     (filename : chars;
      encoding : System.CRTL.Filename_Encoding)
      return int
     with Export, Convention => C, External_Name => "__gnat_unlink";
   --  System.File_IO deletes a file through System.CRTL.

   --  The C functions that GCC's run-time units import from the C files of
   --  GNAT's run time (sysdep.c, adaint.c and cio.c), and that no C
   --  library has.

   Text_Translation_Required : constant int := 0
     with Export, Convention => C,
          External_Name => "__gnat_text_translation_required";

   function Case_Sensitive_Names return int
     with Export, Convention => C,
          External_Name => "__gnat_get_file_names_case_sensitive";

   function Is_Fifo (Path : chars) return int
     with Export, Convention => C, External_Name => "__gnat_is_fifo";

   function Is_File_Not_Found_Error (Err : int) return int
     with Export, Convention => C,
          External_Name => "__gnat_is_file_not_found_error";

   procedure Tmp_Name (Buffer : chars)
     with Export, Convention => C, External_Name => "__gnat_tmp_name";

   procedure Get_Immediate
     (stream      : FILEs;
      ch          : out int;
      end_of_file : out int)
     with Export, Convention => C, External_Name => "getc_immediate";

   procedure Get_Immediate_No_Wait
     (stream      : FILEs;
      ch          : out int;
      end_of_file : out int;
      avail       : out int)
     with Export, Convention => C,
          External_Name => "getc_immediate_nowait";

   --------------
   -- C_Length --
   --------------

   function C_Length (Text : chars) return Natural is
      Length : Natural := 0;
   begin
      while Char_At (Text, System.Storage_Elements.Storage_Offset (Length))
        /= Character'Val (0)
      loop
         Length := Length + 1;
      end loop;
      return Length;
   end C_Length;

   --------------------------
   -- Case_Sensitive_Names --
   --------------------------

   function Case_Sensitive_Names return int is
   begin
      return 1;
   end Case_Sensitive_Names;

   -------------
   -- Char_At --
   -------------

   function Char_At
     (Base   : System.Address;
      Offset : System.Storage_Elements.Storage_Offset)
      return Character
   is
      Ch : Character with Import, Address => Base + Offset;
   begin
      return Ch;
   end Char_At;

   -----------
   -- Clear --
   -----------

   procedure Clear (Index : Stream_Index) is
      S : Stream_State renames Streams (Index);
   begin
      Reset_Input (Index);
      S.Out_Last := 0;
      S.Pushed_Ch := LF;
      S.Error := False;
      S.Position := 0;
      S.Wanted := -1;
   end Clear;

   --------------
   -- clearerr --
   --------------

   procedure clearerr (stream : FILEs) is
   begin
      if Is_Stream (stream) then
         Streams (Index (stream)).At_End := False;
         Streams (Index (stream)).Error := False;
      end if;
   end clearerr;

   ------------
   -- fclose --
   ------------

   function fclose (stream : FILEs) return int is
   begin
      if not Is_File (Index (stream)) then

         --  The standard streams are not closed, only emptied.

         return fflush (stream);
      end if;

      declare
         File      : constant FS.File_Stream := Index (stream);
         Commit    : constant Boolean := FS.Take_Commit (File);
         Committed : Boolean := True;
      begin
         --  What is still in the buffer is written first, and the file is
         --  committed only if all of it was (ADR 0045, section 5).

         Flush (File);
         if not FS.Is_Released (File) then
            FS.Provider.Close
              (File,
               Commit    => Commit and then not Streams (File).Error,
               Committed => Committed);
         end if;
         FS.Set_Closed (File);
         Clear (File);

         if Commit and then not Committed then
            System.OS_Lib.Set_Errno (System.OS_Lib.EIO);
            return EOF;
         end if;
         return 0;
      end;
   end fclose;

   ------------
   -- fdopen --
   ------------

   function fdopen (handle : int; mode : chars) return FILEs is
      pragma Unreferenced (mode);
   begin
      if handle in 0 .. Standard_Index'Last - 1 then
         return C_Streams.Handle (handle + 1);
      else
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return NULL_Stream;
      end if;
   end fdopen;

   ----------
   -- feof --
   ----------

   function feof (stream : FILEs) return int is
   begin
      if Is_Stream (stream) and then Streams (Index (stream)).At_End then
         return 1;
      else
         return 0;
      end if;
   end feof;

   ------------
   -- ferror --
   ------------

   function ferror (stream : FILEs) return int is
   begin
      if Is_Stream (stream) and then Streams (Index (stream)).Error then
         return 1;
      else
         return 0;
      end if;
   end ferror;

   ------------
   -- fflush --
   ------------

   function fflush (stream : FILEs) return int is
   begin
      if stream = NULL_Stream then
         for Index in Stream_Index loop
            if Index in Standard_Index or else Is_File (Index) then
               Flush (Index);
            end if;
         end loop;
      elsif Is_Stream (stream) then
         Flush (Index (stream));
         if Streams (Index (stream)).Error then
            System.OS_Lib.Set_Errno (System.OS_Lib.EIO);
            return EOF;
         end if;
      else
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return EOF;
      end if;
      return 0;
   end fflush;

   -----------
   -- fgetc --
   -----------

   function fgetc (stream : FILEs) return int is
   begin
      if not Is_Stream (stream) then
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return EOF;
      end if;

      if Index (stream) in FS.File_Stream then
         Settle (Index (stream));
      end if;

      declare
         S  : Stream_State renames Streams (Index (stream));
         Ch : Character;
      begin
         if S.Pushed then
            S.Pushed := False;
            S.Position := S.Position + 1;
            return Character'Pos (S.Pushed_Ch);
         end if;

         if S.In_First > S.In_Last then
            Fill (Index (stream));
            if S.In_Last = 0 then
               S.At_End := True;
               return EOF;
            end if;
         end if;

         Ch := S.In_Buffer (S.In_First);
         S.In_First := S.In_First + 1;
         S.Position := S.Position + 1;
         return Character'Pos (Ch);
      end;
   end fgetc;

   -----------
   -- fgets --
   -----------

   function fgets (strng : chars; n : int; stream : FILEs) return chars is
      Count : Natural := 0;
   begin
      --  Read up to the end of a line, leaving room for the NUL.

      while Count < n - 1 loop
         declare
            Ch   : constant int := fgetc (stream);
            Item : Character with
              Import,
              Address => strng + System.Storage_Elements.Storage_Offset
                (Count);
         begin
            exit when Ch = EOF;
            Item := Character'Val (Ch);
            Count := Count + 1;
            exit when Item = LF;
         end;
      end loop;

      if Count = 0 then
         return NULL_Stream;
      end if;

      declare
         Last : Character with
           Import,
           Address => strng + System.Storage_Elements.Storage_Offset (Count);
      begin
         Last := Character'Val (0);
      end;
      return strng;
   end fgets;

   -----------------
   -- file_exists --
   -----------------

   function file_exists (name : chars) return int is
      Length : constant Natural := C_Length (name);
   begin
      if not FS.Has_Provider or else Length > Max_Name_Length then
         return 0;
      end if;

      declare
         Text : String (1 .. Length) with Import, Address => name;
         Copy : constant String := Text;
      begin
         return (if FS.Provider.Exists (Copy) then 1 else 0);
      end;
   end file_exists;

   ---------------
   -- File_Size --
   ---------------

   function File_Size (File : FS.File_Stream) return int64 is
      Size  : FS.Byte_Count;
      Known : Boolean;
   begin
      if FS.Is_Released (File) then
         return -1;
      end if;

      FS.Provider.Size (File, Size, Known);
      return (if Known then int64 (Size) else -1);
   end File_Size;

   ------------
   -- fileno --
   ------------

   function fileno (stream : FILEs) return int is
   begin
      if Is_Stream (stream) then
         return Index (stream) - 1;
      else
         return -1;
      end if;
   end fileno;

   ----------
   -- Fill --
   ----------

   procedure Fill (Index : Stream_Index) is
      S      : Stream_State renames Streams (Index);
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      S.In_First := 1;
      S.In_Last  := 0;

      --  A file is read through its provider, unless it was released, or
      --  is only being written.

      if Index in FS.File_Stream then
         if Is_File (Index)
           and then not FS.Is_Released (Index)
           and then FS.Mode (Index) = FS.Read_File
         then
            FS.Provider.Read (Index, S.In_Buffer, S.In_Last);
         end if;
         return;
      end if;

      --  Text can only be read from standard input, and a program that
      --  has no standard input reads nothing.

      if Index /= Standard_Input_Index
        or else Cap (Index) = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Cap (Index));
      Rose.System_Calls.Receive_Buffer (Params, Buffer_Length);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.System_Calls.Copy_Text
        (Params => Params,
         Count  => Natural (Params.Data (0)),
         To     => S.In_Buffer,
         Last   => S.In_Last);
   end Fill;

   -----------
   -- Flush --
   -----------

   procedure Flush (Index : Stream_Index) is
      S : Stream_State renames Streams (Index);
   begin
      if S.Out_Last = 0 then
         return;
      end if;

      if Index in FS.File_Stream then

         --  What is written to a file that was released is lost.

         if Is_File (Index) and then not FS.Is_Released (Index) then
            declare
               Written : Boolean;
            begin
               FS.Provider.Write
                 (Index, S.Out_Buffer (1 .. S.Out_Last), Written);
               if not Written then
                  S.Error := True;
               end if;
            end;
         end if;

      --  Text written to a stream the program does not have is lost.

      elsif Cap (Index) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Client.Send_String
           (Cap     => Cap (Index),
            Message => S.Out_Buffer (1 .. S.Out_Last));
      end if;

      S.Out_Last := 0;
   end Flush;

   -----------
   -- fopen --
   -----------

   function fopen
     (filename : chars;
      mode     : chars;
      encoding : System.CRTL.Filename_Encoding := System.CRTL.UTF8)
      return FILEs
   is
      pragma Unreferenced (encoding);
      Length : constant Natural := C_Length (filename);
      File   : Integer := 0;
   begin
      if not FS.Has_Provider then
         System.OS_Lib.Set_Errno (System.OS_Lib.ENOENT);
         return NULL_Stream;
      elsif Length > Max_Name_Length then
         System.OS_Lib.Set_Errno (System.OS_Lib.ENAMETOOLONG);
         return NULL_Stream;
      end if;

      for Candidate in FS.File_Stream loop
         if not FS.Is_Open (Candidate) then
            File := Candidate;
            exit;
         end if;
      end loop;

      if File = 0 then
         System.OS_Lib.Set_Errno (System.OS_Lib.EMFILE);
         return NULL_Stream;
      end if;

      declare
         Name   : String (1 .. Length) with Import, Address => filename;
         Copy   : constant String := Name;
         Wanted : constant FS.File_Mode := Mode_Of (mode);
         Result : FS.Open_Result;
      begin
         Clear (File);
         FS.Provider.Open (File, Copy, Wanted, Result);
         if Result /= FS.Opened then
            return Set_Error (Result);
         end if;
         FS.Set_Open (File, Wanted);
         Start_Position (File, Wanted);
         return Handle (File);
      end;
   end fopen;

   -----------
   -- fputc --
   -----------

   function fputc (C : int; stream : FILEs) return int is
   begin
      if not Is_Stream (stream) then
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return EOF;
      end if;

      Put (Index (stream), Character'Val (C));
      if Index (stream) = Standard_Error_Index then
         Flush (Standard_Error_Index);
      end if;

      if Streams (Index (stream)).Error then
         System.OS_Lib.Set_Errno (System.OS_Lib.EIO);
         return EOF;
      end if;
      return C;
   end fputc;

   -----------
   -- fread --
   -----------

   function fread
     (buffer : voids;
      size   : size_t;
      count  : size_t;
      stream : FILEs) return size_t
   is
   begin
      return fread (buffer, 0, size, count, stream);
   end fread;

   -----------
   -- fread --
   -----------

   function fread
     (buffer : voids;
      index  : size_t;
      size   : size_t;
      count  : size_t;
      stream : FILEs) return size_t
   is
      Total : constant size_t := size * count;
      Done  : size_t := 0;
   begin
      while Done < Total loop
         declare
            Ch : constant int := fgetc (stream);
            Item : Character with
              Import,
              Address => buffer + System.Storage_Elements.Storage_Offset
                (index + Done);
         begin
            exit when Ch = EOF;
            Item := Character'Val (Ch);
            Done := Done + 1;
         end;
      end loop;

      if size = 0 then
         return 0;
      else
         return Done / size;
      end if;
   end fread;

   -------------
   -- freopen --
   -------------

   function freopen
     (filename : chars;
      mode     : chars;
      stream   : FILEs;
      encoding : System.CRTL.Filename_Encoding := System.CRTL.UTF8)
      return FILEs
   is
      pragma Unreferenced (filename, encoding);
   begin
      --  Only a file opened by name can be opened again, and it keeps
      --  what was written to it: its provider goes back to the start of
      --  the same file (Ada.Text_IO.Reset).

      if not Is_File (Index (stream))
        or else FS.Is_Released (Index (stream))
      then
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return NULL_Stream;
      end if;

      declare
         File   : constant FS.File_Stream := Index (stream);
         Wanted : constant FS.File_Mode := Mode_Of (mode);
         Result : FS.Open_Result;
      begin
         Flush (File);
         Reset_Input (File);
         FS.Provider.Reopen (File, Wanted, Result);
         if Result /= FS.Opened then

            --  System.File_IO closes the file, and the provider has
            --  released it.

            FS.Set_Closed (File);
            Clear (File);
            return Set_Error (Result);
         end if;
         FS.Set_Mode (File, Wanted);
         Start_Position (File, Wanted);
         return stream;
      end;
   end freopen;

   -----------
   -- fseek --
   -----------

   function fseek
     (stream : FILEs;
      offset : long;
      origin : int) return int
   is
   begin
      return fseek64 (stream, int64 (offset), origin);
   end fseek;

   -------------
   -- fseek64 --
   -------------

   function fseek64
     (stream : FILEs;
      offset : int64;
      origin : int) return int
   is
   begin
      --  The standard streams have no positions.

      if not Is_File (Index (stream)) then
         System.OS_Lib.Set_Errno (System.OS_Lib.ESPIPE);
         return -1;
      end if;

      declare
         File    : constant FS.File_Stream := Index (stream);
         S       : Stream_State renames Streams (File);
         Reading : constant Boolean := FS.Mode (File) = FS.Read_File;
         Here    : constant int64 :=
                     (if S.Wanted >= 0 then S.Wanted else S.Position);
         Base    : int64;
         Target  : int64;
      begin
         if origin = SEEK_SET then
            Base := 0;
         elsif origin = SEEK_CUR then
            Base := Here;
         elsif origin = SEEK_END then
            Base := (if Reading then File_Size (File) else S.Position);
            if Base < 0 then
               System.OS_Lib.Set_Errno (System.OS_Lib.ESPIPE);
               return -1;
            end if;
         else
            System.OS_Lib.Set_Errno (System.OS_Lib.EINVAL);
            return -1;
         end if;

         Target := Base + offset;
         if Target < 0 then
            System.OS_Lib.Set_Errno (System.OS_Lib.EINVAL);
            return -1;
         end if;

         --  A file that is being written is always at its end, which is
         --  where System.File_IO puts an Append_File when it opens it, and
         --  it stays there: what has been written can't be written again.

         if not Reading then
            if Target /= S.Position then
               System.OS_Lib.Set_Errno (System.OS_Lib.EINVAL);
               return -1;
            end if;
            return 0;
         end if;

         --  A file being read goes back by being read again from its
         --  start, which a special file's reader can't do: it has no size.

         if Target < S.Position
           and then origin /= SEEK_END
           and then File_Size (File) < 0
         then
            System.OS_Lib.Set_Errno (System.OS_Lib.ESPIPE);
            return -1;
         end if;

         S.Wanted := Target;
         S.At_End := False;
         return 0;
      end;
   end fseek64;

   -----------
   -- ftell --
   -----------

   function ftell (stream : FILEs) return long is
      Position : constant int64 := ftell64 (stream);
   begin
      --  Always False where long is 64 bits, as on x86_64 (#1765).
      pragma Warnings (Off, "condition is always False");
      if Position > int64 (long'Last) then
         System.OS_Lib.Set_Errno (System.OS_Lib.EINVAL);
         return -1;
      end if;
      pragma Warnings (On, "condition is always False");
      return long (Position);
   end ftell;

   -------------
   -- ftell64 --
   -------------

   function ftell64 (stream : FILEs) return int64 is
   begin
      if not Is_File (Index (stream)) then
         System.OS_Lib.Set_Errno (System.OS_Lib.ESPIPE);
         return -1;
      end if;

      declare
         S : Stream_State renames Streams (Index (stream));
      begin
         return (if S.Wanted >= 0 then S.Wanted else S.Position);
      end;
   end ftell64;

   ---------------
   -- full_name --
   ---------------

   procedure full_name (nam : chars; buffer : chars) is
      Offset : System.Storage_Elements.Storage_Offset := 0;
   begin
      loop
         declare
            Ch : constant Character := Char_At (nam, Offset);
            Item : Character with Import, Address => buffer + Offset;
         begin
            Item := Ch;
            exit when Ch = Character'Val (0);
            Offset := Offset + 1;
         end;
      end loop;
   end full_name;

   ------------
   -- fwrite --
   ------------

   function fwrite
     (buffer : voids;
      size   : size_t;
      count  : size_t;
      stream : FILEs) return size_t
   is
      Total : constant size_t := size * count;
   begin
      if not Is_Stream (stream) then
         System.OS_Lib.Set_Errno (System.OS_Lib.EBADF);
         return 0;
      end if;

      for I in 1 .. Total loop
         Put (Index (stream),
              Char_At (buffer,
                       System.Storage_Elements.Storage_Offset (I - 1)));
      end loop;

      if Index (stream) = Standard_Error_Index then
         Flush (Standard_Error_Index);
      end if;

      if Streams (Index (stream)).Error then
         System.OS_Lib.Set_Errno (System.OS_Lib.EIO);
         return 0;
      end if;

      return count;
   end fwrite;

   ------------
   -- isatty --
   ------------

   function isatty (handle : int) return int is
   begin
      return (if handle in 0 .. Standard_Index'Last - 1 then 1 else 0);
   end isatty;

   ---------------------
   -- is_regular_file --
   ---------------------

   function is_regular_file (handle : int) return int is
   begin
      --  A file opened by name is a regular file, so System.File_IO lets
      --  its mode be changed by Reset.

      return (if Is_File (handle + 1) then 1 else 0);
   end is_regular_file;

   -------------
   -- Mode_Of --
   -------------

   function Mode_Of (mode : chars) return FS.File_Mode is
      First  : constant Character := Char_At (mode, 0);
      Second : constant Character :=
        (if First = Character'Val (0) then First else Char_At (mode, 1));
   begin
      if First = 'a' or else (First = 'r' and then Second = '+') then
         return FS.Append_File;
      elsif First = 'w' then
         return FS.Write_File;
      else
         return FS.Read_File;
      end if;
   end Mode_Of;

   ---------
   -- Put --
   ---------

   procedure Put (Index : Stream_Index; Item : Character) is
      S : Stream_State renames Streams (Index);
   begin
      S.Out_Last := S.Out_Last + 1;
      S.Out_Buffer (S.Out_Last) := Item;
      S.Position := S.Position + 1;

      --  A stream is sent each line, so that it is seen as it is written,
      --  but a file only a buffer at a time, and when it is closed.

      if S.Out_Last = Buffer_Length
        or else (Item = LF and then Index in Standard_Index)
      then
         Flush (Index);
      end if;
   end Put;

   -----------------
   -- Reset_Input --
   -----------------

   procedure Reset_Input (Index : Stream_Index) is
      S : Stream_State renames Streams (Index);
   begin
      S.In_First := 1;
      S.In_Last := 0;
      S.Pushed := False;
      S.At_End := False;
   end Reset_Input;

   ------------
   -- rewind --
   ------------

   procedure rewind (stream : FILEs) is
   begin
      clearerr (stream);

      --  A file being read starts again from its start: System.File_IO
      --  resets an In_File like this.

      if Is_File (Index (stream))
        and then not FS.Is_Released (Index (stream))
        and then FS.Mode (Index (stream)) = FS.Read_File
      then
         declare
            Result : FS.Open_Result;
         begin
            Reset_Input (Index (stream));
            Streams (Index (stream)).Position := 0;
            Streams (Index (stream)).Wanted := -1;
            FS.Provider.Reopen (Index (stream), FS.Read_File, Result);
            if Result /= FS.Opened then
               Streams (Index (stream)).Error := True;
            end if;
         end;
      end if;
   end rewind;

   ---------------
   -- Set_Error --
   ---------------

   function Set_Error (Result : FS.Open_Result) return FILEs is
   begin
      System.OS_Lib.Set_Errno
        (case Result is
            when FS.Not_Found   => System.OS_Lib.ENOENT,
            when FS.Not_Allowed => System.OS_Lib.EACCES,
            when FS.Failed      => System.OS_Lib.EIO,
            when FS.Opened      => 0);
      return NULL_Stream;
   end Set_Error;

   ---------------------
   -- set_binary_mode --
   ---------------------

   procedure set_binary_mode (handle : int) is
      pragma Unreferenced (handle);
   begin
      null;
   end set_binary_mode;

   --------------
   -- set_mode --
   --------------

   procedure set_mode (handle : int; Mode : Content_Encoding) is
      pragma Unreferenced (handle, Mode);
   begin
      null;
   end set_mode;

   -------------------
   -- set_text_mode --
   -------------------

   procedure set_text_mode (handle : int) is
      pragma Unreferenced (handle);
   begin
      null;
   end set_text_mode;

   ------------
   -- Settle --
   ------------

   procedure Settle (File : FS.File_Stream) is
      S : Stream_State renames Streams (File);
   begin
      if S.Wanted < 0 then
         return;
      end if;

      if S.Wanted < S.Position then
         declare
            Result : FS.Open_Result;
         begin
            Reset_Input (File);
            S.Position := 0;
            FS.Provider.Reopen (File, FS.Read_File, Result);
            if Result /= FS.Opened then
               S.Error := True;
               S.Wanted := -1;
               return;
            end if;
         end;
      end if;

      --  What is skipped is read and dropped, a buffer at a time. A file
      --  read past its end stops there, and the next read gives EOF.

      while S.Position < S.Wanted loop
         if S.Pushed then
            S.Pushed := False;
            S.Position := S.Position + 1;
         elsif S.In_First <= S.In_Last then
            declare
               Skip : constant Natural :=
                 Natural (int64'Min (int64 (S.In_Last - S.In_First + 1),
                                     S.Wanted - S.Position));
            begin
               S.In_First := S.In_First + Skip;
               S.Position := S.Position + int64 (Skip);
            end;
         else
            Fill (File);
            exit when S.In_Last = 0;
         end if;
      end loop;

      S.Wanted := -1;
   end Settle;

   -------------
   -- setvbuf --
   -------------

   function setvbuf
     (stream : FILEs;
      buffer : chars;
      mode   : int;
      size   : size_t) return int
   is
      pragma Unreferenced (stream, buffer, mode, size);
   begin
      --  Output is sent at the end of a line, or when the buffer is full.
      return 0;
   end setvbuf;

   --------------------
   -- Start_Position --
   --------------------

   procedure Start_Position (File : FS.File_Stream; Mode : FS.File_Mode) is
      S : Stream_State renames Streams (File);
   begin
      S.Wanted := -1;
      S.Position := 0;

      if Mode = FS.Append_File then
         S.Position := int64'Max (File_Size (File), 0);
      end if;
   end Start_Position;

   ------------
   -- stderr --
   ------------

   function stderr return FILEs is
   begin
      return Handle (Standard_Error_Index);
   end stderr;

   -----------
   -- stdin --
   -----------

   function stdin return FILEs is
   begin
      return Handle (Standard_Input_Index);
   end stdin;

   ------------
   -- stdout --
   ------------

   function stdout return FILEs is
   begin
      return Handle (Standard_Output_Index);
   end stdout;

   ------------
   -- tmpfile --
   ------------

   function tmpfile return FILEs is
   begin
      System.OS_Lib.Set_Errno (System.OS_Lib.ENOSYS);
      return NULL_Stream;
   end tmpfile;

   ------------
   -- tmpnam --
   ------------

   procedure tmpnam (str : chars) is
      pragma Unreferenced (str);
   begin
      null;
   end tmpnam;

   ------------
   -- ungetc --
   ------------

   function ungetc (c : int; stream : FILEs) return int is
   begin
      if c = EOF or else not Is_Stream (stream) then
         return EOF;
      end if;

      if Index (stream) in FS.File_Stream then
         Settle (Index (stream));
      end if;

      declare
         S : Stream_State renames Streams (Index (stream));
      begin
         S.Pushed_Ch := Character'Val (c);
         S.Pushed    := True;
         S.At_End    := False;
         if S.Position > 0 then
            S.Position := S.Position - 1;
         end if;
      end;
      return c;
   end ungetc;

   ------------
   -- unlink --
   ------------

   function unlink (filename : chars) return int is
      pragma Unreferenced (filename);
   begin
      --  A file can't be deleted by name (ADR 0045, section 5), so
      --  Ada.Text_IO.Delete raises Use_Error.

      System.OS_Lib.Set_Errno (System.OS_Lib.EACCES);
      return -1;
   end unlink;

   -------------------
   -- Get_Immediate --
   -------------------

   procedure Get_Immediate
     (stream      : FILEs;
      ch          : out int;
      end_of_file : out int)
   is
   begin
      ch := fgetc (stream);
      end_of_file := (if ch = EOF then 1 else 0);
   end Get_Immediate;

   ---------------------------
   -- Get_Immediate_No_Wait --
   ---------------------------

   procedure Get_Immediate_No_Wait
     (stream      : FILEs;
      ch          : out int;
      end_of_file : out int;
      avail       : out int)
   is
      Ready : constant Boolean :=
                Is_Stream (stream)
                and then (Streams (Index (stream)).Pushed
                          or else Streams (Index (stream)).In_First
                                    <= Streams (Index (stream)).In_Last);
   begin
      --  There is no way to ask a stream whether it has input without
      --  waiting for it, so only what has already been read is available.

      if Ready then
         ch := fgetc (stream);
         avail := 1;
      else
         ch := 0;
         avail := 0;
      end if;
      end_of_file := 0;
   end Get_Immediate_No_Wait;

   -------------
   -- Is_Fifo --
   -------------

   function Is_Fifo (Path : chars) return int is
      pragma Unreferenced (Path);
   begin
      return 0;
   end Is_Fifo;

   -----------------------------
   -- Is_File_Not_Found_Error --
   -----------------------------

   function Is_File_Not_Found_Error (Err : int) return int is
   begin
      return (if Err = System.OS_Lib.ENOENT then 1 else 0);
   end Is_File_Not_Found_Error;

   --------------
   -- Tmp_Name --
   --------------

   procedure Tmp_Name (Buffer : chars) is
      First : Character with Import, Address => Buffer;
   begin
      --  There is nowhere to make a temporary file yet.
      First := Character'Val (0);
   end Tmp_Name;

   ---------------------
   -- Unlink_Exported --
   ---------------------

   function Unlink_Exported
     (filename : chars;
      encoding : System.CRTL.Filename_Encoding)
      return int
   is
      pragma Unreferenced (encoding);
   begin
      return unlink (filename);
   end Unlink_Exported;

end Interfaces.C_Streams;
