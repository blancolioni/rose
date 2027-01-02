with System.Storage_Elements;

with Rose.Launch_Calls;
with Rose.Launch_Manifests;
with Rose.Limits;
with Rose.Objects;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Archives.Zip_Archive;
with Rose.Interfaces.Common.Tree.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory;
with Rose.Interfaces.Files.Fixed_Directory.Client;
with Rose.Interfaces.Files.Protecting_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Screens.Surface_Console.Client;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;

with Init.Calls;

package body Init.Library is

   Set_Commands_Endpoint : constant Rose.Objects.Endpoint_Id :=
     16#A31D_902D_8161_19F0#;
   --  The endpoint id of Screens.Session_Console's Set_Commands, as
   --  interfaces/endpoint-ids.txt lists it. The kernel target has no
   --  Session_Console package, since its operations take interfaces that
   --  the kernel target doesn't build, so init binds it by this id
   --  (#2080, #2206).

   Add_Directory_Endpoint : constant Rose.Objects.Endpoint_Id :=
     16#2F09_E211_FA8A_C178#;
   --  The endpoint id of Packages.Library_Admin's Add_Directory, as
   --  interfaces/endpoint-ids.txt lists it, which init binds by its id,
   --  since the kernel target has no Library_Admin package (#2397).

   function Call_By_Id
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id;
      Argument      : Rose.Capabilities.Capability)
      return Boolean;
   --  Call the operation Id of the interface whose cap is Interface_Cap,
   --  with the one cap Argument, as a generated client would: bind the
   --  operation's cap by its endpoint id, and call it. False if the
   --  interface has no such operation, or the call failed.

   ----------------
   -- Call_By_Id --
   ----------------

   function Call_By_Id
     (Interface_Cap : Rose.Capabilities.Capability;
      Id            : Rose.Objects.Endpoint_Id;
      Argument      : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Params    : aliased Rose.Invocation.Invocation_Record;
      Operation : constant Rose.Capabilities.Capability :=
                    Rose.System_Calls.Bound_Cap (Interface_Cap, Id);
      Failed    : Boolean;
   begin
      if Operation = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Operation);
      Rose.System_Calls.Send_Cap (Params, Argument);
      Rose.System_Calls.Invoke_Capability (Params);
      Failed := Params.Control.Flags (Rose.Invocation.Error);
      Rose.System_Calls.Delete_Cap (Operation);
      return not Failed;
   end Call_By_Id;

   use all type Rose.Launch_Manifests.Entry_Kind;
   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;

   Completed : constant Rose.Words.Word := 0;

   Max_Directories : constant := 64;
   --  The library and the directories below it. Each is a process. A
   --  test install has 26: the library itself; the group directories
   --  rose, language, ui and time (ADR 0077, section 9); eight for the
   --  display's settings and trellis's scripts; five for Leander's
   --  modules; three for Raven's Scheme libraries; two for rose/core,
   --  with the system's zone setting (#2161); and one each for
   --  rose/core/demos, stories and ui/html. The tests' files and the
   --  samples are the package Rose.Core.Tests (#2336).
   --  Once these trees are installed as packages, whose libraries the
   --  packages server links in from their archives, init launches only
   --  the library, and the table goes (#1504).

   type Directory_Entry is
      record
         Path       : String (1 .. Max_Path_Length);
         Last       : Natural := 0;
         Served     : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
         Protecting : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
         Writable   : Rose.Interfaces.Files.Writable_Directory.Client
           .Writable_Directory_Client;
         Protector  : Rose.Interfaces.Files.Protecting_Directory.Client
           .Protecting_Directory_Client;
      end record;
   --  A directory of the library: its path from the library, which is
   --  empty for the library itself, its Writable_Directory, and its
   --  Protecting_Directory, as caps and as clients of them. Opening a
   --  client asks the directory for a cap for each of its operations,
   --  and closing it deletes those and the interface cap, which init
   --  keeps. So each directory's clients are opened once, when it is
   --  launched, and kept here, and never closed (#1653).

   Clock_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The clock that directories are given, once Set_Clock is called.

   Kinds_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   --  The kind table that directories are given, once Set_Kinds is
   --  called.

   Directories     : array (1 .. Max_Directories) of Directory_Entry;
   Directory_Count : Natural := 0;
   --  Directories (1) is the library, once it is launched.

   Buffer : Storage_Array (1 .. Rose.Limits.Page_Size)
     with Alignment => 4096;
   --  What is read from a file on the install media, before it is written
   --  to the library. It is here, not on the stack, which is bounded
   --  (init is built with -Wstack-usage).

   procedure Find_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String;
      Index           : out Natural);
   --  The index in Directories of the directory Path, which is launched,
   --  with the directories above it, if it isn't there. Index is 0 if a
   --  directory can't be launched or linked, or there are too many.

   procedure Copy_Text
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Path            : String;
      Reader          : Rose.Capabilities.Capability;
      Size            : Rose.Words.Word;
      Zip_Archive     : Boolean;
      Success         : out Boolean);
   --  Copy_File, with Path as text, of 1 to Max_Path_Length characters.
   --  Console says why if Success is False.

   function Create_Zip_Archive
     (Directory : Rose.Capabilities.Capability;
      Name      : String)
      return Rose.Interfaces.Files.Writable_File.Client.Writable_File_Client;
   --  A new file Name, of the zip kind, in Directory, a directory's
   --  Writable_Directory interface, which is its Rekinding_Directory, or
   --  a client of the null cap if it can't be made. Only the one
   --  operation is bound, and its cap deleted again, since init is short
   --  of caps (#667).

   procedure Find_Or_Launch
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String;
      Parent          : Natural;
      Name            : String;
      Index           : out Natural);
   --  The index in Directories of the directory Path, which is launched if
   --  it isn't there, and linked as Name into Directories (Parent), unless
   --  Parent is 0, for the library itself. Index is 0 if it can't be
   --  launched or linked, or there are too many.

   function Parent_Last
     (Path       : String;
      Name_First : Positive)
      return Natural
   is (if Name_First > Path'First then Name_First - 2 else Path'First - 1);
   --  The end of the path of the directory that the last name on Path,
   --  which starts at Name_First, is in: before the '/' that comes before
   --  it, or nothing if there is none.

   ---------------
   -- Copy_File --
   ---------------

   function Copy_File
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Message         : Rose.Invocation.Invocation_Record;
      Zip_Archive     : Boolean)
      return Boolean
   is
      Length    : constant Storage_Count :=
        (if Message.Control.Flags (Rose.Invocation.Send_Buffer)
         then Message.Buffer_Length else 0);
      Path      : Storage_Array (1 .. Length);
      pragma Import (Ada, Path);
      for Path'Address use Message.Buffer_Address;
      Reader    : constant Rose.Capabilities.Capability :=
        Message.Caps (0);
      Path_Text : String (1 .. Max_Path_Length);
      Path_Last : Natural := 0;
      Success   : Boolean := False;
   begin
      if Path'Length in 1 .. Max_Path_Length then
         for Element of Path loop
            Path_Last := Path_Last + 1;
            Path_Text (Path_Last) := Character'Val (Element);
         end loop;

         Copy_Text
           (Find_Cap, Create_Endpoint, Cap_Sets, Console,
            Path_Text (1 .. Path_Last), Reader, Message.Data (0),
            Zip_Archive, Success);
      else
         Rose.System_Calls.Delete_Cap (Reader);
      end if;

      if not Success then
         Init.Calls.Send_String (Console, "init: cannot copy ");
         Init.Calls.Send_String (Console, Path_Text (1 .. Path_Last));
         Init.Calls.Send_String
           (Console, " to the library" & Character'Val (10));
      end if;

      return Success;
   end Copy_File;

   ---------------
   -- Copy_Text --
   ---------------

   procedure Copy_Text
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Path            : String;
      Reader          : Rose.Capabilities.Capability;
      Size            : Rose.Words.Word;
      Zip_Archive     : Boolean;
      Success         : out Boolean)
   is
      use Rose.Interfaces.Files.Writable_File.Client;
      use Rose.Interfaces.Streams.Releasable_Writer.Client;
      Name_First : Positive := Path'First;
      Index      : Natural;
      From       : Rose.Interfaces.Streams.Reader.Client.Reader_Client;
      Copied     : Storage_Count := 0;

      procedure Say (Reason : String);
      --  Say on Console why the file isn't copied.

      procedure Say_Number (N : Storage_Count);
      --  Write N in decimal on Console.

      ---------
      -- Say --
      ---------

      procedure Say (Reason : String) is
      begin
         Init.Calls.Send_String (Console, "init: library: ");
         Init.Calls.Send_String (Console, Reason);
         Init.Calls.Send_String (Console, (1 => Character'Val (10)));
      end Say;

      ----------------
      -- Say_Number --
      ----------------

      procedure Say_Number (N : Storage_Count) is
         Image : String (1 .. 12);
         First : Positive := Image'Last + 1;
         Rest  : Storage_Count := N;
      begin
         loop
            First := First - 1;
            Image (First) :=
              Character'Val (Character'Pos ('0') + Integer (Rest mod 10));
            Rest := Rest / 10;
            exit when Rest = 0;
         end loop;
         Init.Calls.Send_String (Console, Image (First .. Image'Last));
      end Say_Number;

   begin
      Success := False;

      for I in Path'Range loop
         if Path (I) = '/' then
            Name_First := I + 1;
         end if;
      end loop;

      if Name_First > Path'Last then
         Say ("a path can't end with /");
         Rose.System_Calls.Delete_Cap (Reader);
         return;
      end if;

      Find_Directory
        (Find_Cap, Create_Endpoint, Cap_Sets,
         Path (Path'First .. Parent_Last (Path, Name_First)), Index);
      if Index = 0 then
         Say ("cannot launch or link a directory");
         Rose.System_Calls.Delete_Cap (Reader);
         return;
      end if;

      Rose.Interfaces.Streams.Reader.Client.Open (From, Reader);

      declare
         Directory : Rose.Interfaces.Files.Writable_Directory.Client
           .Writable_Directory_Client
           renames Directories (Index).Writable;
         Protector : Rose.Interfaces.Files.Protecting_Directory.Client
           .Protecting_Directory_Client
           renames Directories (Index).Protector;
         Name : String renames Path (Name_First .. Path'Last);
         File : Writable_File_Client :=
                  (if Zip_Archive
                   then Create_Zip_Archive (Directories (Index).Served, Name)
                   else Rose.Interfaces.Files.Writable_Directory.Client
                          .Create_File (Directory, Name));
      begin
         if Get_Interface_Cap (File) /= Rose.Capabilities.Null_Capability
         then
            declare
               Writer : Releasable_Writer_Client := Rewrite (File);
               Last   : Storage_Offset;
            begin
               loop
                  Rose.Interfaces.Streams.Reader.Client.Read
                    (From, Buffer, Last);
                  exit when Last < Buffer'First;
                  Write (Writer, Buffer (Buffer'First .. Last));
                  Copied := Copied + Last;
               end loop;
               Release (Writer);
               Close (Writer);
            end;
            Close (File);

            Rose.Interfaces.Files.Protecting_Directory.Client.Make_Read_Only
              (Protector, Name);
            if Rose.Interfaces.Files.Protecting_Directory.Client.Has_Error
            then
               Say ("cannot make the file read-only");
            elsif Copied /= Storage_Count (Size) then
               Init.Calls.Send_String (Console, "init: library: copied ");
               Say_Number (Copied);
               Init.Calls.Send_String (Console, " bytes of ");
               Say_Number (Storage_Count (Size));
               Init.Calls.Send_String (Console, (1 => Character'Val (10)));
            else
               Success := True;
            end if;
         else
            Say ("cannot create the file");
         end if;
      end;

      --  The directory's clients are Directories', and stay open.
      --  Closing the reader deletes init's cap to it.

      Rose.Interfaces.Streams.Reader.Client.Close (From);
   end Copy_Text;

   ------------------------
   -- Create_Zip_Archive --
   ------------------------

   function Create_Zip_Archive
     (Directory : Rose.Capabilities.Capability;
      Name      : String)
      return Rose.Interfaces.Files.Writable_File.Client.Writable_File_Client
   is
      use type Rose.Invocation.Invocation_Error;
      Ids    : constant Rose.System_Calls.Endpoint_Id_Array :=
        (1 => Rose.Interfaces.Files.Kinded_Writable_Directory
                .Create_File_Of_Kind_Endpoint);
      Caps   : Rose.Capabilities.Capability_Array (1 .. 1);
      Error  : Rose.Invocation.Invocation_Error;
      Params : aliased Rose.Invocation.Invocation_Record;
      Result : Rose.Interfaces.Files.Writable_File.Client
        .Writable_File_Client;
      File   : Rose.Capabilities.Capability :=
        Rose.Capabilities.Null_Capability;
   begin
      Rose.System_Calls.Bind (Directory, Ids, Caps, Error);
      if Error = Rose.Invocation.OK
        and then Caps (1) /= Rose.Capabilities.Null_Capability
      then
         Rose.System_Calls.Initialize_Send (Params, Caps (1));
         Rose.System_Calls.Send_Text (Params, Name);
         Rose.System_Calls.Send_Word
           (Params,
            Rose.Words.Word_64
              (Rose.Objects.Endpoint_Id'
                 (Rose.Interfaces.Archives.Zip_Archive
                  .Zip_Archive_Interface)));
         Rose.System_Calls.Receive_Caps (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         if not Params.Control.Flags (Rose.Invocation.Error) then
            File := Rose.Invocation.Sent_Cap (Params, 0);
         end if;
         Rose.System_Calls.Delete_Cap (Caps (1));
      end if;

      Rose.Interfaces.Files.Writable_File.Client.Open (Result, File);
      return Result;
   end Create_Zip_Archive;

   --------------------
   -- Find_Directory --
   --------------------

   procedure Find_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String;
      Index           : out Natural)
   is
      Parent : Natural;
      Start  : Positive := Path'First;
   begin
      Index := 0;

      --  The library, then each directory on Path in turn, found or
      --  launched, and each linked into the one before it. (Init is
      --  built with No_Recursion.)

      Find_Or_Launch
        (Find_Cap, Create_Endpoint, Cap_Sets,
         Path => "", Parent => 0, Name => "", Index => Parent);
      if Parent = 0 then
         return;
      end if;

      if Path'Length > 0 then
         for I in Path'First .. Path'Last + 1 loop
            if I > Path'Last or else Path (I) = '/' then
               declare
                  Child : Natural;
               begin
                  Find_Or_Launch
                    (Find_Cap, Create_Endpoint, Cap_Sets,
                     Path   => Path (Path'First .. I - 1),
                     Parent => Parent,
                     Name   => Path (Start .. I - 1),
                     Index  => Child);
                  if Child = 0 then
                     return;
                  end if;
                  Parent := Child;
               end;
               Start := I + 1;
            end if;
         end loop;
      end if;

      Index := Parent;
   end Find_Directory;

   --------------------
   -- Find_Or_Launch --
   --------------------

   procedure Find_Or_Launch
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String;
      Parent          : Natural;
      Name            : String;
      Index           : out Natural)
   is
      Served  : Rose.Capabilities.Capability;
      Linking : Rose.Capabilities.Capability;
   begin
      Index := 0;

      for I in 1 .. Directory_Count loop
         if Directories (I).Path (1 .. Directories (I).Last) = Path then
            Index := I;
            return;
         end if;
      end loop;

      if Directory_Count = Max_Directories
        or else Path'Length > Max_Path_Length
      then
         return;
      end if;

      Launch_Directory
        (Find_Cap, Create_Endpoint, Cap_Sets, Kinds_Cap, Served, Linking);
      if Served = Rose.Capabilities.Null_Capability then
         return;
      end if;

      declare
         New_Entry : Directory_Entry renames
                       Directories (Directory_Count + 1);
      begin
         New_Entry.Path := (others => ' ');
         New_Entry.Path (1 .. Path'Length) := Path;
         New_Entry.Last := Path'Length;
         New_Entry.Served := Served;
         New_Entry.Protecting := Linking;
         Rose.Interfaces.Files.Writable_Directory.Client.Open
           (New_Entry.Writable, Served);
         Rose.Interfaces.Files.Protecting_Directory.Client.Open
           (New_Entry.Protector, Linking);

         if Parent /= 0 then
            Rose.Interfaces.Files.Protecting_Directory.Client.Add_Directory
              (Directories (Parent).Protector, Name, New_Entry.Writable);
            if Rose.Interfaces.Files.Protecting_Directory.Client.Has_Error
            then
               return;
            end if;
         end if;
      end;

      Directory_Count := Directory_Count + 1;
      Index := Directory_Count;
   end Find_Or_Launch;

   -------------------
   -- Give_Commands --
   -------------------

   procedure Give_Commands
     (Surface_Console : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
   is
   begin
      if Surface_Console = Rose.Capabilities.Null_Capability
        or else Commands = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      --  The console gets its own copy of Commands: init keeps Commands
      --  for petal and the self tests, and Surface_Console as well.
      --  Surface_Console is the console's Session_Console, whose
      --  Set_Commands is bound by its id (Set_Commands_Endpoint).

      if not Call_By_Id
        (Surface_Console, Set_Commands_Endpoint, Commands)
      then
         Init.Calls.Send_String
           (Console,
            "init: the console can't find the display server"
            & Character'Val (10));
      end if;
   end Give_Commands;

   ---------------------------
   -- Give_Display_Settings --
   ---------------------------

   procedure Give_Display_Settings
     (Surface_Console : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
   is
      Tree : Rose.Capabilities.Capability;
      --  A Writable_Directory interface cap gives its ancestor Tree (as
      --  in Init.Users.Create_System_Directory).

      Settings : Rose.Interfaces.Common.Tree.Client.Tree_Client;
      Target   : Rose.Interfaces.Screens.Surface_Console.Client
        .Surface_Console_Client;
   begin
      if Surface_Console = Rose.Capabilities.Null_Capability then
         return;
      end if;

      for Directory of Directories (1 .. Directory_Count) loop
         if Directory.Path (1 .. Directory.Last) = Display_Settings_Path then
            Tree :=
              Rose.System_Calls.Ancestor_Cap
                (Directory.Served,
                 Rose.Interfaces.Files.Writable_Directory.Tree_Interface);
            exit when Tree = Rose.Capabilities.Null_Capability;

            --  The console gets its own copy of the Tree cap, so init's
            --  client is closed. The console's client is not: its Close
            --  would delete Surface_Console, which init gives the
            --  supervisor next.

            Rose.Interfaces.Common.Tree.Client.Open (Settings, Tree);
            Rose.Interfaces.Screens.Surface_Console.Client.Open
              (Target, Surface_Console);
            Rose.Interfaces.Screens.Surface_Console.Client
              .Set_Display_Settings (Target, Settings);
            Rose.Interfaces.Common.Tree.Client.Close (Settings);
            return;
         end if;
      end loop;

      Init.Calls.Send_String
        (Console,
         "init: no display settings in the library" & Character'Val (10));
   end Give_Display_Settings;

   ------------------
   -- Give_Folders --
   ------------------

   procedure Give_Folders
     (Admin   : Rose.Capabilities.Capability;
      Console : Rose.Capabilities.Capability)
   is
      Operation : constant Rose.Capabilities.Capability :=
        (if Admin = Rose.Capabilities.Null_Capability
         then Rose.Capabilities.Null_Capability
         else Rose.System_Calls.Bound_Cap (Admin, Add_Directory_Endpoint));
   begin
      if Operation = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Console,
            "init: packages has no Library_Admin" & Character'Val (10));
         return;
      end if;

      for Item of Directories loop
         if Item.Last > 0
           and then Item.Protecting /= Rose.Capabilities.Null_Capability
         then
            declare

               --  A Protecting_Directory interface cap gives its ancestor
               --  Linking_Directory, as for Library_Linking.

               Linking : constant Rose.Capabilities.Capability :=
                 Rose.System_Calls.Ancestor_Cap
                   (Item.Protecting,
                    Rose.Interfaces.Files.Protecting_Directory
                      .Linking_Directory_Interface);
               Params  : aliased Rose.Invocation.Invocation_Record;
            begin
               if Linking /= Rose.Capabilities.Null_Capability then
                  Rose.System_Calls.Initialize_Send (Params, Operation);
                  Rose.System_Calls.Send_Text
                    (Params, Item.Path (1 .. Item.Last));
                  Rose.System_Calls.Send_Cap (Params, Linking);
                  Rose.System_Calls.Invoke_Capability (Params);
                  if Params.Control.Flags (Rose.Invocation.Error) then
                     Init.Calls.Send_String
                       (Console,
                        "init: packages refused the library's "
                        & Item.Path (1 .. Item.Last) & Character'Val (10));
                  end if;
                  Rose.System_Calls.Delete_Cap (Linking);
               end if;
            end;
         end if;
      end loop;

      Rose.System_Calls.Delete_Cap (Operation);
   end Give_Folders;

   ---------------------------
   -- Give_System_Directory --
   ---------------------------

   procedure Give_System_Directory
     (Surface_Console : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability)
   is
      Directory : Rose.Interfaces.Files.Fixed_Directory.Client
        .Fixed_Directory_Client;
      Target    : Rose.Interfaces.Screens.Surface_Console.Client
        .Surface_Console_Client;
   begin
      if Surface_Console = Rose.Capabilities.Null_Capability
        or else System = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      --  The console gets its own copy of System. Neither client is
      --  closed, as Give_Display_Settings explains: init keeps System for
      --  the supervisor, and Surface_Console as well.

      Rose.Interfaces.Files.Fixed_Directory.Client.Open (Directory, System);
      Rose.Interfaces.Screens.Surface_Console.Client.Open
        (Target, Surface_Console);
      Rose.Interfaces.Screens.Surface_Console.Client
        .Set_System_Directory (Target, Directory);
   end Give_System_Directory;

   ----------------------
   -- Launch_Directory --
   ----------------------

   procedure Launch_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Served          : out Rose.Capabilities.Capability;
      Linking         : out Rose.Capabilities.Capability)
   is
      Directory_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "directory");
      File_Launch      : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "file");
      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint : Rose.Capabilities.Capability;
      Params   : aliased Rose.Invocation.Invocation_Record;
   begin
      Served := Rose.Capabilities.Null_Capability;
      Linking := Rose.Capabilities.Null_Capability;

      if Directory_Launch = Rose.Capabilities.Null_Capability
        or else File_Launch = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open
        (Launcher, Directory_Launch);
      Endpoint := Rose.Interfaces.Processes.Launch.Client.Launch_Command
        (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  The directory command's roles' caps, as src/drivers/directory/
      --  rose-core-directory.idl declares them, each named (ADR 0052):
      --  Create_Endpoint, Cap_Set_Service, Clock_Service (ADR 0053),
      --  File_Launch, Directory_Launch and Kinds, which is null for a
      --  directory that creates no files of a kind (ADR 0047, section 1),
      --  and no Previous, for a new directory; and its results Served,
      --  Control and Linking.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "File_Launch");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Directory_Launch");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Kinds");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Cap_Sets,
          Clock_Cap,
          File_Launch,
          Directory_Launch,
          Kinds));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 3);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Served := Params.Caps (0);
      Rose.System_Calls.Delete_Cap (Params.Caps (1));
      Linking := Params.Caps (2);
   end Launch_Directory;

   -----------------------
   -- Library_Directory --
   -----------------------

   function Library_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Index : Natural;
   begin
      Find_Directory (Find_Cap, Create_Endpoint, Cap_Sets, "", Index);
      if Index = 0 then
         Init.Calls.Send_String
           (Console,
            "init: unable to create the library directory"
            & Character'Val (10));
         return Rose.Capabilities.Null_Capability;
      end if;
      return Directories (Index).Served;
   end Library_Directory;

   ---------------------
   -- Library_Linking --
   ---------------------

   function Library_Linking
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
      Index : Natural;
   begin
      Find_Directory (Find_Cap, Create_Endpoint, Cap_Sets, "", Index);
      if Index = 0 then
         Init.Calls.Send_String
           (Console,
            "init: unable to create the library directory"
            & Character'Val (10));
         return Rose.Capabilities.Null_Capability;
      end if;

      --  A Protecting_Directory interface cap gives its ancestor
      --  Linking_Directory.

      return Rose.System_Calls.Ancestor_Cap
        (Directories (Index).Protecting,
         Rose.Interfaces.Files.Protecting_Directory
           .Linking_Directory_Interface);
   end Library_Linking;

   -----------------------
   -- Package_Directory --
   -----------------------

   function Package_Directory
     (Path : String)
      return Rose.Capabilities.Capability
   is
   begin
      --  A Writable_Directory interface cap gives its ancestor Directory
      --  (as in Init.Users.Create_System_Directory).

      for Directory of Directories (1 .. Directory_Count) loop
         if Directory.Path (1 .. Directory.Last) = Path then
            return Rose.System_Calls.Ancestor_Cap
              (Directory.Served,
               Rose.Interfaces.Files.Writable_Directory.Directory_Interface);
         end if;
      end loop;
      return Rose.Capabilities.Null_Capability;
   end Package_Directory;

   ---------------
   -- Set_Clock --
   ---------------

   procedure Set_Clock (Clock : Rose.Capabilities.Capability) is
   begin
      Clock_Cap := Clock;
   end Set_Clock;

   ---------------
   -- Set_Kinds --
   ---------------

   procedure Set_Kinds (Kinds : Rose.Capabilities.Capability) is
   begin
      Kinds_Cap := Kinds;
   end Set_Kinds;

   --------------------------------
   -- Writable_Package_Directory --
   --------------------------------

   function Writable_Package_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Path            : String)
      return Rose.Capabilities.Capability
   is
      Index : Natural;
   begin
      Find_Directory (Find_Cap, Create_Endpoint, Cap_Sets, Path, Index);
      if Index = 0 then
         return Rose.Capabilities.Null_Capability;
      end if;
      return Directories (Index).Served;
   end Writable_Package_Directory;

end Init.Library;
