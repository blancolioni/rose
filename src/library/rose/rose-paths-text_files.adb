with Ada.Streams;

with Rose.File_Streams;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

package body Rose.Paths.Text_Files is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;
   use type Rose.File_Streams.File_Mode;
   use type Rose.File_Streams.Open_Result;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Streams renames Rose.File_Streams;

   package File_Clients renames Rose.Interfaces.Files.File.Client;
   package Writable_File_Clients renames
     Rose.Interfaces.Files.Writable_File.Client;
   package Version_Clients renames
     Rose.Interfaces.Files.Transactional_Writable_File.Client;
   package Reader_Clients renames Rose.Interfaces.Streams.Reader.Client;
   package Releasable_Reader_Clients renames
     Rose.Interfaces.Streams.Releasable_Reader.Client;
   package Releasable_Writer_Clients renames
     Rose.Interfaces.Streams.Releasable_Writer.Client;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   Max_Path : constant := 256;
   --  The longest name kept for Reopen.

   type Open_File is limited
      record
         Name        : String (1 .. Max_Path);
         Name_Last   : Natural := 0;
         Has_Version : Boolean := False;
         Version     : Version_Clients.Transactional_Writable_File_Client;
         --  The version that is written (ADR 0026), and committed on the
         --  program's own Close.
         Has_File    : Boolean := False;
         File        : File_Clients.File_Client;
         --  The file, read-only, if it was opened only to be read.
         Has_Special : Boolean := False;
         Special     : Reader_Clients.Reader_Client;
         --  The reading side of a special file (ADR 0035).
         Has_Reader  : Boolean := False;
         Reader      : Releasable_Reader_Clients.Releasable_Reader_Client;
         Has_Writer  : Boolean := False;
         Writer      : Releasable_Writer_Clients.Releasable_Writer_Client;
      end record;

   Open_Files : array (Streams.File_Stream) of Open_File;

   type Provider_Type is limited new Streams.File_Provider with null record;

   overriding procedure Open
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Name     : String;
      Mode     : Streams.File_Mode;
      Result   : out Streams.Open_Result);

   overriding function Exists
     (Provider : in out Provider_Type;
      Name     : String)
      return Boolean;

   overriding procedure Reopen
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Mode     : Streams.File_Mode;
      Result   : out Streams.Open_Result);

   overriding procedure Read
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Buffer   : out String;
      Last     : out Natural);

   overriding procedure Write
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Text     : String;
      Written  : out Boolean);

   overriding procedure Size
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Size     : out Streams.Byte_Count;
      Known    : out Boolean);

   overriding procedure Close
     (Provider  : in out Provider_Type;
      File      : Streams.File_Stream;
      Commit    : Boolean;
      Committed : out Boolean);

   Provider  : aliased Provider_Type;
   Installed : Boolean := False;

   procedure Close_Streams (Item : in out Open_File);
   --  Release Item's reader and writer, if it has them.

   procedure Close_All (Item : in out Open_File);
   --  Release Item's reader, writer and version, which drops what wasn't
   --  committed, and delete its caps.

   procedure Start_Reader
     (Item   : in out Open_File;
      Result : out Streams.Open_Result);
   --  A reader from the start of Item's version, or of its file.

   procedure Start_Writer
     (Item   : in out Open_File;
      Mode   : Streams.File_Mode;
      Result : out Streams.Open_Result);
   --  A writer of Item's version: Rewrite, which empties it, or Append.

   procedure Open_For_Reading
     (Item   : in out Open_File;
      Where  : in out Location;
      Result : out Streams.Open_Result);

   procedure Open_For_Writing
     (Item   : in out Open_File;
      Where  : in out Location;
      Mode   : Streams.File_Mode;
      Result : out Streams.Open_Result);

   -----------
   -- Close --
   -----------

   overriding procedure Close
     (Provider  : in out Provider_Type;
      File      : Streams.File_Stream;
      Commit    : Boolean;
      Committed : out Boolean)
   is
      pragma Unreferenced (Provider);
      Item : Open_File renames Open_Files (File);
   begin
      Committed := True;

      --  The writer is released first, so that the version has all that
      --  was written when it is committed.

      Close_Streams (Item);

      if Commit and then Item.Has_Version then
         begin
            Item.Version.Commit;
         exception
            when Invocation_Error =>
               Committed := False;
         end;
      end if;

      Close_All (Item);
   end Close;

   ---------------
   -- Close_All --
   ---------------

   procedure Close_All (Item : in out Open_File) is
   begin
      Close_Streams (Item);

      --  Closing a version releases it (ADR 0026).

      if Item.Has_Version then
         Item.Has_Version := False;
         begin
            Version_Clients.Close (Item.Version);
         exception
            when Invocation_Error =>
               null;
         end;
      end if;

      if Item.Has_File then
         Item.Has_File := False;
         File_Clients.Close (Item.File);
      end if;

      if Item.Has_Special then
         Item.Has_Special := False;
         Reader_Clients.Close (Item.Special);
      end if;
   end Close_All;

   -------------------
   -- Close_Streams --
   -------------------

   procedure Close_Streams (Item : in out Open_File) is
   begin
      --  Closing a releasable reader or writer releases it.

      if Item.Has_Reader then
         Item.Has_Reader := False;
         begin
            Releasable_Reader_Clients.Close (Item.Reader);
         exception
            when Invocation_Error =>
               null;
         end;
      end if;

      if Item.Has_Writer then
         Item.Has_Writer := False;
         begin
            Releasable_Writer_Clients.Close (Item.Writer);
         exception
            when Invocation_Error =>
               null;
         end;
      end if;
   end Close_Streams;

   ------------
   -- Exists --
   ------------

   overriding function Exists
     (Provider : in out Provider_Type;
      Name     : String)
      return Boolean
   is
      pragma Unreferenced (Provider);
      Where  : Location;
      Result : Boolean := False;
   begin
      Find (Name, Where);
      if Has_Entry_Name (Where) then
         declare
            Index : constant Natural :=
              Directory (Where).Find_Entry (Entry_Name (Where));
         begin
            Result := Index /= 0
              and then Directory (Where).Entry_File_Kind (Index)
                /= Rose.Interfaces.Files.Directory.Directory;
         end;
      end if;
      Release (Where);
      return Result;
   exception
      when Name_Error =>
         return False;
      when Invocation_Error =>
         Release (Where);
         return False;
   end Exists;

   -------------
   -- Install --
   -------------

   procedure Install is
   begin
      if not Installed then
         Streams.Set_Provider (Provider'Access);
         Installed := True;
      end if;
   end Install;

   ----------
   -- Open --
   ----------

   overriding procedure Open
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Name     : String;
      Mode     : Streams.File_Mode;
      Result   : out Streams.Open_Result)
   is
      pragma Unreferenced (Provider);
      Item  : Open_File renames Open_Files (File);
      Where : Location;
   begin
      Close_All (Item);
      Result := Streams.Failed;

      --  The full name is kept, so that Reopen finds the same file after
      --  the default directory moves (ADR 0056, section 2).

      begin
         declare
            Full : constant String := Full_Name (Name);
         begin
            if Full'Length > Max_Path then
               Result := Streams.Not_Found;
               return;
            end if;

            Item.Name (1 .. Full'Length) := Full;
            Item.Name_Last := Full'Length;
         end;

         Find (Name, Where);
      exception
         when Name_Error =>
            Result := Streams.Not_Found;
            return;
      end;

      if not Has_Entry_Name (Where) then

         --  The name is a directory's.

         Result := Streams.Not_Found;
      elsif Mode = Streams.Read_File then
         Open_For_Reading (Item, Where, Result);
      else
         Open_For_Writing (Item, Where, Mode, Result);
      end if;

      Release (Where);
      if Result /= Streams.Opened then
         Close_All (Item);
      end if;

   exception
      when Invocation_Error =>
         Release (Where);
         Close_All (Item);
         Result := Streams.Failed;
   end Open;

   ----------------------
   -- Open_For_Reading --
   ----------------------

   procedure Open_For_Reading
     (Item   : in out Open_File;
      Where  : in out Location;
      Result : out Streams.Open_Result)
   is
      Index : constant Natural :=
        Directory (Where).Find_Entry (Entry_Name (Where));
   begin
      if Index = 0 then
         Result := Streams.Not_Found;
         return;
      end if;

      case Directory (Where).Entry_File_Kind (Index) is
         when Rose.Interfaces.Files.Directory.Directory =>
            Result := Streams.Not_Found;

         when Rose.Interfaces.Files.Directory.Special_File =>

            --  A special file gives its reader (ADR 0045, section 5),
            --  through any view.

            declare
               Special : Rose.Interfaces.Streams.Reader.Reader_Object'Class
                 := Directory (Where).Get_Special_Reader (Index);
            begin
               if Special.Reader_Cap = Rose.Capabilities.Null_Capability
               then
                  Result := Streams.Not_Allowed;
                  return;
               end if;
               Reader_Clients.Open (Item.Special, Special.Reader_Cap);
               Item.Has_Special := True;
               Result := Streams.Opened;
            end;

         when Rose.Interfaces.Files.Directory.Ordinary_File =>
            declare
               File : Rose.Interfaces.Files.File.File_Object'Class :=
                 Directory (Where).Get_Ordinary_File (Index);
            begin
               if File.File_Cap = Rose.Capabilities.Null_Capability then
                  Result := Streams.Not_Allowed;
                  return;
               end if;
               File_Clients.Open (Item.File, File.File_Cap);
               Item.Has_File := True;
            end;
            Start_Reader (Item, Result);
      end case;
   end Open_For_Reading;

   ----------------------
   -- Open_For_Writing --
   ----------------------

   procedure Open_For_Writing
     (Item   : in out Open_File;
      Where  : in out Location;
      Mode   : Streams.File_Mode;
      Result : out Streams.Open_Result)
   is
      procedure Make_Version
        (Target : in out Rose.Interfaces.Files.Writable_File
                           .Writable_File_Object'Class);
      --  A new version of Target (ADR 0026), which Item writes. Item only
      --  needs the version, so its client of the file is closed.

      ------------------
      -- Make_Version --
      ------------------

      procedure Make_Version
        (Target : in out Rose.Interfaces.Files.Writable_File
                           .Writable_File_Object'Class)
      is
      begin
         if Target.Writable_File_Cap = Rose.Capabilities.Null_Capability
         then

            --  The entry is read-only (ADR 0036, section 8).

            Result := Streams.Not_Allowed;
            return;
         end if;

         begin
            declare
               Version : Rose.Interfaces.Files.Transactional_Writable_File
                 .Transactional_Writable_File_Object'Class :=
                   Target.New_Version;
            begin
               Version_Clients.Open
                 (Item.Version, Version.Transactional_Writable_File_Cap);
               Item.Has_Version := True;
            end;
         exception
            when Invocation_Error =>

               --  The file already has a version, held by someone else.

               Result := Streams.Failed;
         end;

         Writable_File_Clients.Close
           (Writable_File_Clients.Writable_File_Client (Target));

         if Item.Has_Version then
            Start_Writer (Item, Mode, Result);
         end if;
      end Make_Version;

      Name  : constant String := Entry_Name (Where);
      Index : Natural;

   begin
      Result := Streams.Failed;

      --  Under //state, a file that is only in the library is written
      --  anew in the package state; appending to it would mean copying
      --  it, so the library's read-only view refuses that (ADR 0060,
      --  section 3).

      if Mode /= Streams.Append_File then
         begin
            Prepare_Write (Where);
         exception
            when Use_Error =>
               Result := Streams.Not_Allowed;
               return;
         end;
      end if;

      --  Writing needs a Fixed_Directory, or a wider view; a missing
      --  right is Use_Error (ADR 0045, section 5).

      if Directory_View (Where) = Read_Only then
         Result := Streams.Not_Allowed;
         return;
      end if;

      Index := Directory (Where).Find_Entry (Name);

      if Index = 0 then

         --  Append_File opens a file that is there, as Open does; a new
         --  name is created, which needs a Writable_Directory.

         if Mode = Streams.Append_File then
            Result := Streams.Not_Found;
         elsif Directory_View (Where) /= Writable then
            Result := Streams.Not_Allowed;
         else
            declare
               Target : Rose.Interfaces.Files.Writable_File
                 .Writable_File_Object'Class :=
                   Writable_Directory (Where).Create_File (Name);
            begin
               Make_Version (Target);
            end;
         end if;

      elsif Directory (Where).Entry_File_Kind (Index)
        /= Rose.Interfaces.Files.Directory.Ordinary_File
      then
         Result := Streams.Not_Allowed;

      else
         declare
            Target : Rose.Interfaces.Files.Writable_File
              .Writable_File_Object'Class :=
                Fixed_Directory (Where).Get_Writable_File (Index);
         begin
            Make_Version (Target);
         end;
      end if;
   end Open_For_Writing;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Buffer   : out String;
      Last     : out Natural)
   is
      pragma Unreferenced (Provider);
      Item : Open_File renames Open_Files (File);
      Data : Stream_Element_Array (1 .. Buffer'Length);
      Got  : Stream_Element_Offset := 0;
   begin
      Last := Buffer'First - 1;

      if Buffer'Length = 0 then
         return;
      elsif Item.Has_Reader then
         Item.Reader.Read (Data, Got);
      elsif Item.Has_Special then
         Item.Special.Read (Data, Got);
      else
         return;
      end if;

      for I in 1 .. Got loop
         Buffer (Buffer'First + Natural (I) - 1) :=
           Character'Val (Data (I));
      end loop;
      Last := Buffer'First + Natural (Got) - 1;

   exception
      when Invocation_Error =>
         Last := Buffer'First - 1;
   end Read;

   ------------
   -- Reopen --
   ------------

   overriding procedure Reopen
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Mode     : Streams.File_Mode;
      Result   : out Streams.Open_Result)
   is
      Item : Open_File renames Open_Files (File);
   begin
      Close_Streams (Item);

      if Mode = Streams.Read_File then
         if Item.Has_Special then

            --  A special file's reader can't go back: it reads on.

            Result := Streams.Opened;
         else
            Start_Reader (Item, Result);
         end if;

      elsif Item.Has_Version then
         Start_Writer (Item, Mode, Result);

      else

         --  The file was opened to be read: a version is made now, by
         --  name, as Open would.

         declare
            Name : constant String := Item.Name (1 .. Item.Name_Last);
         begin
            Open (Provider, File, Name, Mode, Result);
         end;
      end if;

      if Result /= Streams.Opened then
         Close_All (Item);
      end if;
   end Reopen;

   ----------
   -- Size --
   ----------

   overriding procedure Size
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Size     : out Streams.Byte_Count;
      Known    : out Boolean)
   is
      pragma Unreferenced (Provider);
      Item : Open_File renames Open_Files (File);
   begin
      Size := 0;
      Known := False;

      --  A file being written is its version, which has what was written
      --  to it; a special file's reader has no size.

      if Item.Has_Version then
         Size := Streams.Byte_Count (Item.Version.Size);
         Known := True;
      elsif Item.Has_File then
         Size := Streams.Byte_Count (Item.File.Size);
         Known := True;
      end if;

   exception
      when Invocation_Error =>
         Size := 0;
         Known := False;
   end Size;

   ------------------
   -- Start_Reader --
   ------------------

   procedure Start_Reader
     (Item   : in out Open_File;
      Result : out Streams.Open_Result)
   is
      function New_Reader
        return Rose.Interfaces.Streams.Releasable_Reader
          .Releasable_Reader_Object'Class
      is (if Item.Has_Version
          then Item.Version.Open_Reader
          else Item.File.Open_Reader);

   begin
      Result := Streams.Failed;
      if not Item.Has_Version and then not Item.Has_File then
         return;
      end if;

      declare
         Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := New_Reader;
      begin
         Releasable_Reader_Clients.Open
           (Item.Reader, Reader.Releasable_Reader_Cap);
         Item.Has_Reader := True;
      end;
      Result := Streams.Opened;
   exception
      when Invocation_Error =>
         Result := Streams.Failed;
   end Start_Reader;

   ------------------
   -- Start_Writer --
   ------------------

   procedure Start_Writer
     (Item   : in out Open_File;
      Mode   : Streams.File_Mode;
      Result : out Streams.Open_Result)
   is
      function New_Writer
        return Rose.Interfaces.Streams.Releasable_Writer
          .Releasable_Writer_Object'Class
      is (if Mode = Streams.Append_File
          then Item.Version.Append
          else Item.Version.Rewrite);

   begin
      declare
         Writer : Rose.Interfaces.Streams.Releasable_Writer
           .Releasable_Writer_Object'Class := New_Writer;
      begin
         Releasable_Writer_Clients.Open
           (Item.Writer, Writer.Releasable_Writer_Cap);
         Item.Has_Writer := True;
      end;
      Result := Streams.Opened;
   exception
      when Invocation_Error =>
         Result := Streams.Failed;
   end Start_Writer;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Provider : in out Provider_Type;
      File     : Streams.File_Stream;
      Text     : String;
      Written  : out Boolean)
   is
      pragma Unreferenced (Provider);
      Item : Open_File renames Open_Files (File);
      Data : Stream_Element_Array (1 .. Text'Length);
   begin
      Written := False;
      if not Item.Has_Writer then
         return;
      end if;

      for I in Data'Range loop
         Data (I) :=
           Character'Pos (Text (Text'First + Natural (I) - 1));
      end loop;

      Item.Writer.Write (Data);
      Written := True;
   exception
      when Invocation_Error =>
         Written := False;
   end Write;

end Rose.Paths.Text_Files;
