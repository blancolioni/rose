with Ada.Streams;

with Rose.Named_Files;
with Rose.Interfaces.Files.File.Client;
with Rose.Interfaces.Files.Transactional_Writable_File.Client;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Releasable_Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

package body Rose.Paths.Directories is

   use type Ada.Streams.Stream_Element_Offset;
   use type Rose.Capabilities.Capability;
   use type Rose.Interfaces.Files.Directory.File_Kind;

   package Named renames Rose.Named_Files;
   use type Named.Entry_Kind;

   package File_Clients renames Rose.Interfaces.Files.File.Client;
   package Writable_File_Clients renames
     Rose.Interfaces.Files.Writable_File.Client;
   package Version_Clients renames
     Rose.Interfaces.Files.Transactional_Writable_File.Client;
   package Writable_Directory_Clients renames
     Rose.Interfaces.Files.Writable_Directory.Client;
   package Releasable_Reader_Clients renames
     Rose.Interfaces.Streams.Releasable_Reader.Client;
   package Releasable_Writer_Clients renames
     Rose.Interfaces.Streams.Releasable_Writer.Client;

   Invocation_Error : exception
     renames Rose.Interfaces.Objects.Invocation_Error;

   Copy_Length : constant := 1024;
   --  The most that Copy_File reads and writes in one call.

   type Provider_Type is limited new Named.Named_File_Provider
     with null record;

   overriding function Full_Name
     (Provider : in out Provider_Type;
      Name     : String)
      return String;

   overriding function Current_Directory
     (Provider : in out Provider_Type)
      return String;

   overriding procedure Set_Directory
     (Provider : in out Provider_Type;
      Name     : String);

   overriding function Exists
     (Provider : in out Provider_Type;
      Name     : String)
      return Boolean;

   overriding function Kind
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Entry_Kind;

   overriding function Size
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Byte_Count;

   overriding function Modified
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Time_Stamp;

   overriding procedure List
     (Provider  : in out Provider_Type;
      Directory : String;
      Receiver  : in out Named.Entry_Receiver'Class);

   overriding procedure Create_Directory
     (Provider : in out Provider_Type;
      Name     : String);

   overriding procedure Delete_File
     (Provider : in out Provider_Type;
      Name     : String);

   overriding procedure Delete_Directory
     (Provider : in out Provider_Type;
      Name     : String);

   overriding procedure Rename
     (Provider : in out Provider_Type;
      Old_Name : String;
      New_Name : String);

   overriding procedure Copy_File
     (Provider    : in out Provider_Type;
      Source_Name : String;
      Target_Name : String);

   Provider  : aliased Provider_Type;
   Installed : Boolean := False;

   function To_Kind
     (Kind : Rose.Interfaces.Files.Directory.File_Kind)
      return Named.Entry_Kind
   is (case Kind is
          when Rose.Interfaces.Files.Directory.Directory     =>
             Named.Directory,
          when Rose.Interfaces.Files.Directory.Ordinary_File =>
             Named.Ordinary_File,
          when Rose.Interfaces.Files.Directory.Special_File  =>
             Named.Special_File);

   function Entry_Index (Where : in out Location) return Natural
   is (Rose.Paths.Directory (Where).Find_Entry (Entry_Name (Where)));
   --  The index of the entry that Where's path ends with, or 0.

   procedure Find_Entry
     (Name  : String;
      Where : in out Location;
      Index : out Positive);
   --  Find the entry Name, which must be in a directory: Name_Error if it
   --  isn't there, and Use_Error if Name is a //name alone.

   procedure Need_Writable (Name : String; Where : Location);
   --  Raise Use_Error unless Where's directory is a Writable_Directory.

   procedure Failed (Name : String)
     with No_Return;
   --  Raise Use_Error for a call on Name that a server failed.

   ---------------
   -- Copy_File --
   ---------------

   overriding procedure Copy_File
     (Provider    : in out Provider_Type;
      Source_Name : String;
      Target_Name : String)
   is
      pragma Unreferenced (Provider);

      Source_Where, Target_Where : Location;

      File        : File_Clients.File_Client;
      Has_File    : Boolean := False;
      Reader      : Releasable_Reader_Clients.Releasable_Reader_Client;
      Has_Reader  : Boolean := False;
      Version     : Version_Clients.Transactional_Writable_File_Client;
      Has_Version : Boolean := False;
      Writer      : Releasable_Writer_Clients.Releasable_Writer_Client;
      Has_Writer  : Boolean := False;

      procedure Make_Version
        (Target : in out Rose.Interfaces.Files.Writable_File
                           .Writable_File_Object'Class);
      --  A new version of Target (ADR 0026), which the copy is written to
      --  and which is committed when it is complete.

      procedure Clean_Up;
      --  Release what is still held; a version that wasn't committed is
      --  dropped.

      --------------
      -- Clean_Up --
      --------------

      procedure Clean_Up is
      begin
         Release (Source_Where);
         Release (Target_Where);

         if Has_Writer then
            Has_Writer := False;
            begin
               Releasable_Writer_Clients.Close (Writer);
            exception
               when Invocation_Error =>
                  null;
            end;
         end if;

         if Has_Version then
            Has_Version := False;
            begin
               Version_Clients.Close (Version);
            exception
               when Invocation_Error =>
                  null;
            end;
         end if;

         if Has_Reader then
            Has_Reader := False;
            begin
               Releasable_Reader_Clients.Close (Reader);
            exception
               when Invocation_Error =>
                  null;
            end;
         end if;

         if Has_File then
            Has_File := False;
            File_Clients.Close (File);
         end if;
      end Clean_Up;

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
            raise Use_Error with "'" & Target_Name & "' is read-only";
         end if;

         declare
            New_Version : Rose.Interfaces.Files.Transactional_Writable_File
              .Transactional_Writable_File_Object'Class :=
                Target.New_Version;
         begin
            Version_Clients.Open
              (Version, New_Version.Transactional_Writable_File_Cap);
            Has_Version := True;
         end;

         Writable_File_Clients.Close
           (Writable_File_Clients.Writable_File_Client (Target));
      end Make_Version;

      Index : Positive;

   begin

      --  The source is an ordinary file, read from its start.

      Find_Entry (Source_Name, Source_Where, Index);
      if Rose.Paths.Directory (Source_Where).Entry_File_Kind (Index)
        /= Rose.Interfaces.Files.Directory.Ordinary_File
      then
         raise Name_Error
           with "'" & Source_Name & "' is not an ordinary file";
      end if;

      declare
         Source : Rose.Interfaces.Files.File.File_Object'Class :=
           Rose.Paths.Directory (Source_Where).Get_Ordinary_File (Index);
      begin
         if Source.File_Cap = Rose.Capabilities.Null_Capability then
            raise Use_Error with "'" & Source_Name & "' can't be read";
         end if;
         File_Clients.Open (File, Source.File_Cap);
         Has_File := True;
      end;
      Release (Source_Where);

      declare
         New_Reader : Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class := File.Open_Reader;
      begin
         Releasable_Reader_Clients.Open
           (Reader, New_Reader.Releasable_Reader_Cap);
         Has_Reader := True;
      end;

      --  The target is replaced, which needs a Fixed_Directory, or
      --  created, which needs a Writable_Directory (ADR 0056, section 3).

      Find (Target_Name, Target_Where);
      if not Has_Entry_Name (Target_Where) then
         raise Use_Error with "'" & Target_Name & "' is a directory";
      end if;

      --  Under //state, the copy is written in the package state (ADR
      --  0060, section 3).

      Prepare_Write (Target_Where);

      declare
         Target_Index : constant Natural := Entry_Index (Target_Where);
      begin
         if Target_Index = 0 then
            Need_Writable (Target_Name, Target_Where);
            declare
               Target : Rose.Interfaces.Files.Writable_File
                 .Writable_File_Object'Class :=
                   Writable_Directory (Target_Where).Create_File
                     (Entry_Name (Target_Where));
            begin
               Make_Version (Target);
            end;
         elsif Rose.Paths.Directory (Target_Where).Entry_File_Kind
           (Target_Index) /= Rose.Interfaces.Files.Directory.Ordinary_File
         then
            raise Use_Error
              with "'" & Target_Name & "' is not an ordinary file";
         elsif Directory_View (Target_Where) = Read_Only then
            raise Use_Error
              with "'" & Target_Name & "' is in a read-only directory";
         else
            declare
               Target : Rose.Interfaces.Files.Writable_File
                 .Writable_File_Object'Class :=
                   Fixed_Directory (Target_Where).Get_Writable_File
                     (Target_Index);
            begin
               Make_Version (Target);
            end;
         end if;
      end;
      Release (Target_Where);

      declare
         New_Writer : Rose.Interfaces.Streams.Releasable_Writer
           .Releasable_Writer_Object'Class := Version.Rewrite;
      begin
         Releasable_Writer_Clients.Open
           (Writer, New_Writer.Releasable_Writer_Cap);
         Has_Writer := True;
      end;

      loop
         declare
            Data : Ada.Streams.Stream_Element_Array (1 .. Copy_Length);
            Last : Ada.Streams.Stream_Element_Offset;
         begin
            Reader.Read (Data, Last);
            exit when Last < Data'First;
            Writer.Write (Data (Data'First .. Last));
         end;
      end loop;

      --  The writer is released first, so that the version has all that
      --  was written when it is committed.

      Has_Writer := False;
      Releasable_Writer_Clients.Close (Writer);
      Version.Commit;
      Clean_Up;

   exception
      when Invocation_Error =>
         Clean_Up;
         Failed (Target_Name);
      when others =>
         Clean_Up;
         raise;
   end Copy_File;

   ----------------------
   -- Create_Directory --
   ----------------------

   overriding procedure Create_Directory
     (Provider : in out Provider_Type;
      Name     : String)
   is
      pragma Unreferenced (Provider);
      Where : Location;
   begin
      Find (Name, Where);
      if not Has_Entry_Name (Where) or else Entry_Index (Where) /= 0 then
         raise Use_Error with "'" & Name & "' already exists";
      end if;

      Prepare_Write (Where);
      Need_Writable (Name, Where);

      declare
         Created : Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class :=
             Writable_Directory (Where).Create_Directory
               (Entry_Name (Where));
      begin
         Writable_Directory_Clients.Close
           (Writable_Directory_Clients.Writable_Directory_Client (Created));
      end;
      Release (Where);

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Name);
      when others =>
         Release (Where);
         raise;
   end Create_Directory;

   -----------------------
   -- Current_Directory --
   -----------------------

   overriding function Current_Directory
     (Provider : in out Provider_Type)
      return String
   is
      pragma Unreferenced (Provider);
   begin
      return Default_Directory;
   end Current_Directory;

   ----------------------
   -- Delete_Directory --
   ----------------------

   overriding procedure Delete_Directory
     (Provider : in out Provider_Type;
      Name     : String)
   is
      pragma Unreferenced (Provider);
      Where : Location;
      Index : Positive;
   begin
      Find_Entry (Name, Where, Index);
      if Rose.Paths.Directory (Where).Entry_File_Kind (Index)
        /= Rose.Interfaces.Files.Directory.Directory
      then
         raise Name_Error with "'" & Name & "' is not a directory";
      end if;

      Need_Writable (Name, Where);

      --  The directory server refuses a directory that has entries.

      Writable_Directory (Where).Delete_Directory (Entry_Name (Where));
      Release (Where);

   exception
      when Invocation_Error =>
         Release (Where);
         raise Use_Error
           with "'" & Name & "' was not deleted (it may have entries)";
      when others =>
         Release (Where);
         raise;
   end Delete_Directory;

   -----------------
   -- Delete_File --
   -----------------

   overriding procedure Delete_File
     (Provider : in out Provider_Type;
      Name     : String)
   is
      pragma Unreferenced (Provider);
      Where : Location;
      Index : Positive;
   begin
      Find_Entry (Name, Where, Index);
      if Rose.Paths.Directory (Where).Entry_File_Kind (Index)
        = Rose.Interfaces.Files.Directory.Directory
      then
         raise Name_Error with "'" & Name & "' is a directory";
      end if;

      Need_Writable (Name, Where);
      Writable_Directory (Where).Delete_File (Entry_Name (Where));
      Release (Where);

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Name);
      when others =>
         Release (Where);
         raise;
   end Delete_File;

   ------------
   -- Exists --
   ------------

   overriding function Exists
     (Provider : in out Provider_Type;
      Name     : String)
      return Boolean
   is
      pragma Unreferenced (Provider);
      Full   : constant String := Rose.Paths.Full_Name (Name);
      Where  : Location;
      Result : Boolean;
   begin

      --  A refused name raises Name_Error, from Full_Name; a step that is
      --  missing, an unknown //name included, is False (ADR 0056, section
      --  3).

      begin
         Find (Full, Where);
      exception
         when Name_Error =>
            return False;
      end;

      Result := not Has_Entry_Name (Where) or else Entry_Index (Where) /= 0;
      Release (Where);
      return Result;

   exception
      when Invocation_Error =>
         Release (Where);
         return False;
   end Exists;

   ------------
   -- Failed --
   ------------

   procedure Failed (Name : String) is
   begin
      raise Use_Error with "'" & Name & "': the directory refused the call";
   end Failed;

   ----------------
   -- Find_Entry --
   ----------------

   procedure Find_Entry
     (Name  : String;
      Where : in out Location;
      Index : out Positive)
   is
   begin
      Find (Name, Where);
      if not Has_Entry_Name (Where) then
         Release (Where);
         raise Use_Error with "'" & Name & "' is a root directory";
      end if;

      declare
         Found : constant Natural := Entry_Index (Where);
      begin
         if Found = 0 then
            Release (Where);
            raise Name_Error with "'" & Name & "' was not found";
         end if;
         Index := Found;
      end;
   end Find_Entry;

   ---------------
   -- Full_Name --
   ---------------

   overriding function Full_Name
     (Provider : in out Provider_Type;
      Name     : String)
      return String
   is
      pragma Unreferenced (Provider);
   begin
      return Rose.Paths.Full_Name (Name);
   end Full_Name;

   -------------
   -- Install --
   -------------

   procedure Install is
   begin
      if not Installed then
         Named.Set_Provider (Provider'Access);
         Installed := True;
      end if;
   end Install;

   ----------
   -- Kind --
   ----------

   overriding function Kind
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Entry_Kind
   is
      pragma Unreferenced (Provider);
      Where  : Location;
      Index  : Natural;
      Result : Named.Entry_Kind := Named.Directory;
   begin
      Find (Name, Where);
      if Has_Entry_Name (Where) then
         Index := Entry_Index (Where);
         if Index = 0 then
            raise Name_Error with "'" & Name & "' was not found";
         end if;
         Result :=
           To_Kind (Rose.Paths.Directory (Where).Entry_File_Kind (Index));
      end if;
      Release (Where);
      return Result;

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Name);
      when others =>
         Release (Where);
         raise;
   end Kind;

   ----------
   -- List --
   ----------

   overriding procedure List
     (Provider  : in out Provider_Type;
      Directory : String;
      Receiver  : in out Named.Entry_Receiver'Class)
   is
      pragma Unreferenced (Provider);
      Where : Location;

      procedure List_Entries
        (Item  : not null access Rose.Interfaces.Files.Directory
                   .Directory_Object'Class;
         Above : access Rose.Interfaces.Files.Directory
                   .Directory_Object'Class);
      --  Give Receiver the entries of Item, apart from those that Above,
      --  if there is one, has too.

      procedure List_Library
        (Name : String;
         Item : not null access Rose.Interfaces.Files.Directory
                  .Directory_Object'Class);
      --  Give Receiver the library role's directory Item, as the entry
      --  Name of //library.

      ------------------
      -- List_Entries --
      ------------------

      procedure List_Entries
        (Item  : not null access Rose.Interfaces.Files.Directory
                   .Directory_Object'Class;
         Above : access Rose.Interfaces.Files.Directory
                   .Directory_Object'Class)
      is
      begin
         for Index in 1 .. Item.Entry_Count loop
            declare
               Name : constant String := Item.Entry_Name (Index);
               Kind : constant Named.Entry_Kind :=
                 To_Kind (Item.Entry_File_Kind (Index));
            begin

               --  Size and time are each a call to the entry's process, so
               --  they are read only for the entries that are wanted (ADR
               --  0056, section 4).

               if (Above = null or else Above.Find_Entry (Name) = 0)
                 and then Receiver.Want (Name, Kind)
               then
                  Receiver.Add
                    (Name     => Name,
                     Kind     => Kind,
                     Size     =>
                       (if Kind = Named.Ordinary_File
                        then Named.Byte_Count (Item.Entry_Size (Index))
                        else 0),
                     Modified =>
                       Named.Time_Stamp (Item.Entry_Modified (Index)));
               end if;
            end;
         end loop;
      end List_Entries;

      ------------------
      -- List_Library --
      ------------------

      procedure List_Library
        (Name : String;
         Item : not null access Rose.Interfaces.Files.Directory
                  .Directory_Object'Class)
      is
      begin
         if Receiver.Want (Name, Named.Directory) then
            Receiver.Add
              (Name     => Name,
               Kind     => Named.Directory,
               Size     => 0,
               Modified => Named.Time_Stamp (Item.Modified));
         end if;
      end List_Library;

   begin
      Find_Directory (Directory, Where);

      --  //library alone, without the names role, holds the library
      --  roles' directories, and nothing else (ADR 0062, section 4).

      if Is_Library_Root (Where) then
         Iterate_Libraries (List_Library'Access);
         Release (Where);
         return;
      end if;

      --  Under //state, a directory lists the entries of both layers,
      --  each name once, with the package state's where both have it
      --  (ADR 0060, section 3).

      declare
         Item  : constant not null access Rose.Interfaces.Files.Directory
           .Directory_Object'Class := Rose.Paths.Directory (Where);
         Lower : constant access Rose.Interfaces.Files.Directory
           .Directory_Object'Class := Merged_Lower (Where);
      begin
         List_Entries (Item, null);
         if Lower /= null then
            List_Entries (Lower, Item);
         end if;
      end;

      Release (Where);

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Directory);
      when others =>
         Release (Where);
         raise;
   end List;

   --------------
   -- Modified --
   --------------

   overriding function Modified
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Time_Stamp
   is
      pragma Unreferenced (Provider);
      Where  : Location;
      Index  : Natural;
      Result : Named.Time_Stamp;
   begin
      Find (Name, Where);
      if Has_Entry_Name (Where) then
         Index := Entry_Index (Where);
         if Index = 0 then
            raise Name_Error with "'" & Name & "' was not found";
         end if;
         Result :=
           Named.Time_Stamp
             (Rose.Paths.Directory (Where).Entry_Modified (Index));
      else
         Result := Named.Time_Stamp (Rose.Paths.Directory (Where).Modified);
      end if;
      Release (Where);
      return Result;

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Name);
      when others =>
         Release (Where);
         raise;
   end Modified;

   -------------------
   -- Need_Writable --
   -------------------

   procedure Need_Writable (Name : String; Where : Location) is
   begin
      if Directory_View (Where) /= Writable then
         raise Use_Error
           with "'" & Name & "': the directory can't be changed";
      end if;
   end Need_Writable;

   ------------
   -- Rename --
   ------------

   overriding procedure Rename
     (Provider : in out Provider_Type;
      Old_Name : String;
      New_Name : String)
   is
      pragma Unreferenced (Provider);
      Old_Full      : constant String := Rose.Paths.Full_Name (Old_Name);
      New_Full      : constant String := Rose.Paths.Full_Name (New_Name);
      Old_Separator : constant Natural := Named.Last_Separator (Old_Full);
      New_Separator : constant Natural := Named.Last_Separator (New_Full);
      Where         : Location;
   begin
      if Old_Separator = 0 or else New_Separator = 0 then
         raise Use_Error with "a root directory can't be renamed";
      end if;

      --  Both names must be in one directory, compared by full name,
      --  since a cap can't say which directory it is (ADR 0056, section
      --  5).

      if Old_Full (Old_Full'First .. Old_Separator)
        /= New_Full (New_Full'First .. New_Separator)
      then
         raise Use_Error
           with "'" & Old_Name & "' and '" & New_Name
             & "' are in different directories";
      end if;

      Find (Old_Full, Where);
      if Entry_Index (Where) = 0 then
         raise Name_Error with "'" & Old_Name & "' was not found";
      end if;
      Need_Writable (Old_Name, Where);

      declare
         New_Simple : constant String :=
           New_Full (New_Separator + 1 .. New_Full'Last);
      begin
         if Rose.Paths.Directory (Where).Find_Entry (New_Simple) /= 0 then
            raise Use_Error with "'" & New_Name & "' already exists";
         end if;

         Writable_Directory (Where).Rename
           (Entry_Name (Where), New_Simple);
      end;
      Release (Where);

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Old_Name);
      when others =>
         Release (Where);
         raise;
   end Rename;

   -------------------
   -- Set_Directory --
   -------------------

   overriding procedure Set_Directory
     (Provider : in out Provider_Type;
      Name     : String)
   is
      pragma Unreferenced (Provider);
   begin
      Set_Default_Directory (Name);
   exception
      when Invocation_Error =>
         Failed (Name);
   end Set_Directory;

   ----------
   -- Size --
   ----------

   overriding function Size
     (Provider : in out Provider_Type;
      Name     : String)
      return Named.Byte_Count
   is
      pragma Unreferenced (Provider);
      Where  : Location;
      Index  : Positive;
      Result : Named.Byte_Count;
   begin
      Find_Entry (Name, Where, Index);
      if Rose.Paths.Directory (Where).Entry_File_Kind (Index)
        /= Rose.Interfaces.Files.Directory.Ordinary_File
      then
         raise Use_Error with "'" & Name & "' is not an ordinary file";
      end if;
      Result :=
        Named.Byte_Count (Rose.Paths.Directory (Where).Entry_Size (Index));
      Release (Where);
      return Result;

   exception
      when Invocation_Error =>
         Release (Where);
         Failed (Name);
      when others =>
         Release (Where);
         raise;
   end Size;

end Rose.Paths.Directories;
