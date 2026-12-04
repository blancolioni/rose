with System.Storage_Elements;

with Rose.Objects;
with Rose.Words;

with Rose.System_Calls.Client;

with Rose.Interfaces.Common.Tree;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Storage.Block_Array.Client;
with Rose.Interfaces.Files.Directory.Server;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Files.File.Server;
with Rose.Interfaces.Files.File_System.Server;
with Rose.Interfaces.Streams.Seekable_Reader;
with Rose.Interfaces.Streams.Seekable_Reader.Server;
with Rose.System_Calls.Server;

with Rose.Server;

with Rose.Console_IO;

with IsoFS.Directories;

package body IsoFS.Server is

   use type Rose.Objects.Capability_Identifier;

   Context : Rose.Server.Server_Context;
   Device  : Rose.Interfaces.Storage.Block_Array.Client.Block_Array_Client;

   function Root_Directory
     (Id : Rose.Objects.Capability_Identifier)
     return Rose.Capabilities.Capability;

   function Entry_Count
     (Id : Rose.Objects.Capability_Identifier)
      return Natural;

   procedure Entry_Name
     (Id     : in     Rose.Objects.Capability_Identifier;
      Index  : in     Positive;
      Result :    out String;
      Last   :    out Natural);

   function Entry_File_Kind
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Files.Directory.File_Kind;

   function Entry_Size
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return System.Storage_Elements.Storage_Count;

   function Find_Entry
     (Id   : in     Rose.Objects.Capability_Identifier;
      Name : in     String)
      return Natural;

   --  Times (ADR 0053, section 5): each entry's recording date on the
   --  disc is both its times, and a directory's own is the date of its
   --  record. Files.Timestamped is an ancestor of both Files.Directory
   --  and Files.File, so a directory and a file share its endpoints, and
   --  are told apart by identifier: a file's is its number plus
   --  File_Base, which no directory's reaches.

   File_Base : constant Rose.Objects.Capability_Identifier := 2 ** 15;

   function File_Number
     (Id : Rose.Objects.Capability_Identifier)
      return Natural;
   --  The number in IsoFS.Directories of the file whose identifier is Id,
   --  or 0 if Id isn't a file's.

   function Is_File (Id : Rose.Objects.Capability_Identifier) return Boolean
   is (File_Number (Id) /= 0);

   function Is_Directory
     (Id : Rose.Objects.Capability_Identifier)
      return Boolean
   is (not Is_File (Id));

   function Time_Of
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Interfaces.Core.Units.Time;
   --  Created and Modified, for a directory or a file.

   function Entry_Time
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Core.Units.Time;
   --  Entry_Created and Entry_Modified.

   function Get_Ordinary_File
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability;

   function Get_Directory
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability;

   --  Common.Tree (ADR 0042): a directory is a branch, and a file a leaf.
   --  A server of the kernel target can't fail a call by raising, so the
   --  getters give a null cap for an entry of the wrong kind.

   function Entry_Kind_Of
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind;

   function Get_Branch
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability;

   function Get_Leaf
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability;

   function Get_Special_Reader
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability;
   --  A CD has no special files (ADR 0036, section 5), so this is always
   --  a null cap.

   function Check_Directory
     (Id : Rose.Objects.Capability_Identifier)
      return IsoFS.Directories.Directory_Type;

   --  A file's identifier is its number in IsoFS.Directories, and a
   --  reader's is the one that IsoFS.Directories gives it (ADR 0009).

   function File_Size
     (Id : Rose.Objects.Capability_Identifier)
      return System.Storage_Elements.Storage_Count;

   function Open_Reader
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Open_Seekable_Reader
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability;

   function Open_Reader_Through
     (File         : Rose.Objects.Capability_Identifier;
      Interface_Id : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability;
   --  A new reader of File, reached through the interface Interface_Id,
   --  or a null cap if there is none.

   procedure Reader_Read
     (Id     : in     Rose.Objects.Capability_Identifier;
      Buffer :    out System.Storage_Elements.Storage_Array;
      Last   :    out System.Storage_Elements.Storage_Offset);

   procedure Reader_Release (Id : Rose.Objects.Capability_Identifier);

   procedure Reader_Seek
     (Id                : Rose.Objects.Capability_Identifier;
      Offset_From_Start : Rose.Words.Word_64);

   ---------------------
   -- Check_Directory --
   ---------------------

   function Check_Directory
     (Id : Rose.Objects.Capability_Identifier)
      return IsoFS.Directories.Directory_Type
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type :=
                    Get_Identified_Directory (Id);
   begin
      if Directory = No_Directory then
         Rose.Console_IO.Put
           ("bad directory id: ");
         Rose.Console_IO.Put (Natural (Id));
         Rose.Console_IO.New_Line;
      end if;
      return Directory;
   end Check_Directory;

   -----------------
   -- Entry_Count --
   -----------------

   function Entry_Count
     (Id : Rose.Objects.Capability_Identifier)
      return Natural
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory = No_Directory then
         return 0;
      else
         return Get_Entry_Count (Directory);
      end if;
   end Entry_Count;

   ---------------------
   -- Entry_File_Kind --
   ---------------------

   function Entry_File_Kind
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Files.Directory.File_Kind
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory = No_Directory then
         return Rose.Interfaces.Files.Directory.Special_File;
      else
         return Get_Entry_Kind (Directory, Index);
      end if;
   end Entry_File_Kind;

   -------------------
   -- Entry_Kind_Of --
   -------------------

   function Entry_Kind_Of
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Common.Tree.Entry_Kind
   is
   begin
      case Entry_File_Kind (Id, Index) is
         when Rose.Interfaces.Files.Directory.Directory =>
            return Rose.Interfaces.Common.Tree.Branch;
         when Rose.Interfaces.Files.Directory.Ordinary_File =>
            return Rose.Interfaces.Common.Tree.Leaf;
         when Rose.Interfaces.Files.Directory.Special_File =>
            return Rose.Interfaces.Common.Tree.Other;
      end case;
   end Entry_Kind_Of;

   ----------------
   -- Entry_Name --
   ----------------

   procedure Entry_Name
     (Id     : in     Rose.Objects.Capability_Identifier;
      Index  : in     Positive;
      Result :    out String;
      Last   :    out Natural)
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory /= No_Directory then
         Get_Entry_Name (Directory, Index, Result, Last);
      end if;
   end Entry_Name;

   ----------------
   -- Entry_Size --
   ----------------

   function Entry_Size
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return System.Storage_Elements.Storage_Count
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory = No_Directory then
         return 0;
      else
         return Get_Entry_Size (Directory, Index);
      end if;
   end Entry_Size;

   ----------------
   -- Entry_Time --
   ----------------

   function Entry_Time
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Interfaces.Core.Units.Time
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory = No_Directory then
         return 0;
      else
         return Rose.Interfaces.Core.Units.Time
           (Get_Entry_Time (Directory, Index));
      end if;
   end Entry_Time;

   -----------------
   -- File_Number --
   -----------------

   function File_Number
     (Id : Rose.Objects.Capability_Identifier)
      return Natural
   is
   begin
      if Id <= File_Base then
         return 0;
      end if;
      return Natural (Id - File_Base);
   end File_Number;

   ---------------
   -- File_Size --
   ---------------

   function File_Size
     (Id : Rose.Objects.Capability_Identifier)
      return System.Storage_Elements.Storage_Count
   is
      File : constant Natural := File_Number (Id);
   begin
      if File = 0 then
         return 0;
      end if;
      return IsoFS.Directories.File_Size (File);
   end File_Size;

   ----------------
   -- Find_Entry --
   ----------------

   function Find_Entry
     (Id   : in     Rose.Objects.Capability_Identifier;
      Name : in     String)
      return Natural
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
   begin
      if Directory = No_Directory then
         return 0;
      else
         return Get_Index_By_Name (Directory, Name);
      end if;
   end Find_Entry;

   ----------------
   -- Get_Branch --
   ----------------

   function Get_Branch
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
      Child     : constant Directory_Type :=
                    (if Directory = No_Directory then No_Directory
                     else Get_Child_Directory (Directory, Index));
   begin
      if Child = No_Directory then
         return Rose.Capabilities.Null_Capability;
      else
         return Get_Tree_Interface (Child);
      end if;
   end Get_Branch;

   -------------------
   -- Get_Directory --
   -------------------

   function Get_Directory
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
      Child     : constant Directory_Type :=
                    (if Directory = No_Directory then No_Directory
                     else Get_Child_Directory (Directory, Index));
   begin
      if Directory = No_Directory
        or else Child = No_Directory
      then
         return 0;
      else
         return Get_Directory_Interface (Child);
      end if;
   end Get_Directory;

   --------------
   -- Get_Leaf --
   --------------

   function Get_Leaf
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
      File      : constant Natural :=
                    (if Directory = No_Directory then 0
                     else Get_File (Directory, Index));
   begin
      if File = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Rose.System_Calls.Server.Create_Endpoint
        (Create_Cap  => Create_Endpoint_Cap,
         Endpoint_Id => Rose.Interfaces.Files.File.Readable_Interface,
         Identifier  =>
           File_Base + Rose.Objects.Capability_Identifier (File));
   end Get_Leaf;

   -----------------------
   -- Get_Ordinary_File --
   -----------------------

   function Get_Ordinary_File
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability
   is
      use IsoFS.Directories;
      Directory : constant Directory_Type := Check_Directory (Id);
      File      : constant Natural :=
                    (if Directory = No_Directory then 0
                     else Get_File (Directory, Index));
   begin
      if File = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Rose.System_Calls.Server.Create_Endpoint
        (Create_Cap  => Create_Endpoint_Cap,
         Endpoint_Id => Rose.Interfaces.Files.File.File_Interface,
         Identifier  =>
           File_Base + Rose.Objects.Capability_Identifier (File));
   end Get_Ordinary_File;

   ------------------------
   -- Get_Special_Reader --
   ------------------------

   function Get_Special_Reader
     (Id    : in     Rose.Objects.Capability_Identifier;
      Index : in     Positive)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Id, Index);
   begin
      return Rose.Capabilities.Null_Capability;
   end Get_Special_Reader;

   -----------------
   -- Open_Reader --
   -----------------

   function Open_Reader
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is (Open_Reader_Through
         (Id, Rose.Interfaces.Streams.Seekable_Reader
           .Releasable_Reader_Interface));

   -------------------------
   -- Open_Reader_Through --
   -------------------------

   function Open_Reader_Through
     (File         : Rose.Objects.Capability_Identifier;
      Interface_Id : Rose.Objects.Endpoint_Id)
      return Rose.Capabilities.Capability
   is
      Number : constant Natural := File_Number (File);
      Reader : constant Rose.Objects.Capability_Identifier :=
                 (if Number = 0 then 0
                  else IsoFS.Directories.Open_Reader (Number));
   begin
      if Reader = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Rose.System_Calls.Server.Create_Endpoint
        (Create_Cap  => Create_Endpoint_Cap,
         Endpoint_Id => Interface_Id,
         Identifier  => Reader);
   end Open_Reader_Through;

   --------------------------
   -- Open_Seekable_Reader --
   --------------------------

   function Open_Seekable_Reader
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is (Open_Reader_Through
         (Id,
          Rose.Interfaces.Streams.Seekable_Reader
          .Seekable_Reader_Interface));

   -----------------
   -- Reader_Read --
   -----------------

   procedure Reader_Read
     (Id     : in     Rose.Objects.Capability_Identifier;
      Buffer :    out System.Storage_Elements.Storage_Array;
      Last   :    out System.Storage_Elements.Storage_Offset)
   is
   begin
      IsoFS.Directories.Read (Id, Buffer, Last);
   end Reader_Read;

   --------------------
   -- Reader_Release --
   --------------------

   procedure Reader_Release (Id : Rose.Objects.Capability_Identifier) is
   begin
      IsoFS.Directories.Release_Reader (Id);
   end Reader_Release;

   -----------------
   -- Reader_Seek --
   -----------------

   procedure Reader_Seek
     (Id                : Rose.Objects.Capability_Identifier;
      Offset_From_Start : Rose.Words.Word_64)
   is
   begin
      IsoFS.Directories.Seek_Reader (Id, Offset_From_Start);
   end Reader_Seek;

   --------------------
   -- Root_Directory --
   --------------------

   function Root_Directory
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Id);
      Root : constant IsoFS.Directories.Directory_Type :=
               IsoFS.Directories.Get_Root_Directory
                 (Device);
   begin
      return IsoFS.Directories.Get_Directory_Interface (Root);
   end Root_Directory;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is

      Next_Cap_Index : Positive := 1;

      procedure Next (Cap : out Rose.Capabilities.Capability);

      ----------
      -- Next --
      ----------

      procedure Next (Cap : out Rose.Capabilities.Capability) is
      begin
         Cap :=
           Rose.System_Calls.Client.Get_Capability
             (Get_Cap_From_Set, (1 => Rose.Words.Word (Next_Cap_Index)));
         Next_Cap_Index := Next_Cap_Index + 1;
      end Next;

   begin

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      Next (Console_Cap);
      Next (Device_Cap);

      --  Nothing reads the cap set again (#826).

      Rose.System_Calls.Delete_Cap (Get_Cap_From_Set);

      Rose.Console_IO.Open (Console_Cap);
      Rose.Console_IO.Put_Line ("isofs: starting server");

      Rose.Interfaces.Storage.Block_Array.Client.Open
        (Device, Device_Cap);

      Rose.Interfaces.Files.File_System.Server.Create_Server
        (Server_Context => Context,
         Root_Directory => Root_Directory'Access);

      Rose.Interfaces.Files.Directory.Server.Set_Owns (Is_Directory'Access);
      Rose.Interfaces.Files.File.Server.Set_Owns (Is_File'Access);

      Rose.Interfaces.Files.Directory.Server.Attach_Interface
        (Server_Context        => Context,
         Entry_Count           => Entry_Count'Access,
         Entry_Name            => Entry_Name'Access,
         Entry_Kind_Of         => Entry_Kind_Of'Access,
         Find_Entry            => Find_Entry'Access,
         Get_Branch            => Get_Branch'Access,
         Get_Leaf              => Get_Leaf'Access,
         Entry_File_Kind       => Entry_File_Kind'Access,
         Entry_Size            => Entry_Size'Access,
         Entry_Created         => Entry_Time'Access,
         Entry_Modified        => Entry_Time'Access,
         Created               => Time_Of'Access,
         Modified              => Time_Of'Access,
         Get_Ordinary_File     => Get_Ordinary_File'Access,
         Get_Directory         => Get_Directory'Access,
         Get_Special_Reader    => Get_Special_Reader'Access,
         Instanced             => True);

      Rose.Interfaces.Files.File.Server.Attach_Interface
        (Server_Context       => Context,
         Size                 => File_Size'Access,
         Created              => Time_Of'Access,
         Modified             => Time_Of'Access,
         Open_Reader          => Open_Reader'Access,
         Open_Seekable_Reader => Open_Seekable_Reader'Access,
         Instanced            => True);

      Rose.Interfaces.Streams.Seekable_Reader.Server.Attach_Interface
        (Server_Context => Context,
         Read           => Reader_Read'Access,
         Release        => Reader_Release'Access,
         Seek           => Reader_Seek'Access,
         Instanced      => True);

      Rose.Console_IO.Put_Line ("isofs: starting server");

      Rose.Server.Start_Server (Context);

   end Start_Server;

   -------------
   -- Time_Of --
   -------------

   function Time_Of
     (Id : Rose.Objects.Capability_Identifier)
      return Rose.Interfaces.Core.Units.Time
   is
      use IsoFS.Directories;
      File : constant Natural := File_Number (Id);
   begin
      if File /= 0 then
         return Rose.Interfaces.Core.Units.Time (File_Time (File));
      end if;

      declare
         Directory : constant Directory_Type := Check_Directory (Id);
      begin
         if Directory = No_Directory then
            return 0;
         else
            return Rose.Interfaces.Core.Units.Time
              (Get_Directory_Time (Directory));
         end if;
      end;
   end Time_Of;

end IsoFS.Server;
