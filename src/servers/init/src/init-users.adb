with System.Storage_Elements;

with Rose.Init_Capabilities;
with Rose.Invocation;
with Rose.Launch_Calls;
with Rose.Launch_Manifests;
with Rose.Objects;
with Rose.System_Calls;

with Rose.Interfaces.Users.Auth.Client;
with Rose.Interfaces.Users.Auth_Admin.Client;
with Rose.Interfaces.Processes.Launch.Client;
with Rose.Interfaces.Processes.Observing.Client;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Store.Client;
with Rose.Interfaces.Users.Rights.Client;
with Rose.Interfaces.Time.Zone.Client;
with Rose.Interfaces.Time.Zones.Client;
with Rose.Interfaces.Time.Zones_Admin.Client;
with Rose.Interfaces.Streams.Releasable_Writer.Client;
with Rose.Interfaces.Users.Rights_Admin.Client;
with Rose.Interfaces.Screens.Supervisor.Client;
with Rose.Interfaces.Screens.Terminal.Client;
with Rose.Interfaces.Users.User.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File.Client;
with Rose.Interfaces.Streams.Stream.Client;
with Rose.Interfaces.Files.Directory.Client;
with Rose.Interfaces.Files.Linking_Directory.Client;
with Rose.Interfaces.Files.Protecting_Directory.Client;
with Rose.Interfaces.Files.Viewing_Kind_Registry.Client;
with Rose.Interfaces.Archives.Zip_Archive;
with Rose.Interfaces.Packages.Maintenance;
with Rose.Interfaces.Records.Sequence;
with Rose.Build;
with Rose.Views;

with Init.Calls;
with Init.Grants;
with Init.Library;

package body Init.Users is

   use all type Rose.Launch_Manifests.Entry_Kind;

   use System.Storage_Elements;
   use type Rose.Capabilities.Capability;

   Petal_Rc : constant String := "echo Welcome to Rose" & Character'Val (10);

   Completed : constant Rose.Words.Word := 0;

   NL : constant String := (1 => Character'Val (10));

   Viewing_Table : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   --  kinds's Viewing_Kind_Table (ADR 0074, section 9), which Start_Kinds
   --  keeps for Start_Supervisor, or null.

   Packages_Lookup    : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
   Packages_Installed : Rose.Capabilities.Capability :=
                          Rose.Capabilities.Null_Capability;
   --  The packages server's Commands.Lookup and Packages.Installed views
   --  of the system's layer (ADR 0077, section 2; #2078), which
   --  Start_Packages keeps: Find_Commands gives the first, and
   --  Start_Supervisor gives the second to petal as its
   --  Packages.Installed_Service role. Null if packages didn't start.

   Packages_Layers : Rose.Capabilities.Capability :=
                       Rose.Capabilities.Null_Capability;
   --  The packages server's Packages.User_Layers, which gives each
   --  user's own packages (ADR 0077, section 3; #2083), which
   --  Start_Packages keeps, or null if packages didn't start.

   procedure Read_Line
     (Console : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
      Line    : out String;
      Last    : out Natural);
   --  The next line typed on Console, without its line break. With line
   --  editing on, the console's Read gives whole lines. A line longer
   --  than Line is cut short, and an end of file is an empty line.

   procedure Forget
     (Console : in out Rose.Interfaces.Screens.Terminal.Client
       .Terminal_Client);
   --  Delete the caps that opening Console got for its subprograms, but
   --  not its interface cap, which is init's console, and which login is
   --  given later: the client's Close would delete that too. The
   --  installer is short of caps (#667), so none are left behind.

   function Root_Of
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability;
      Tracer    : Boolean)
      return Rose.Capabilities.Capability;
   --  A tracer of the root bank if Tracer, or else an observer of it, as
   --  Root_Observer and Root_Tracer say.

   -----------
   -- Allow --
   -----------

   function Allow
     (Admin    : Rose.Capabilities.Capability;
      User     : String;
      Category : String;
      Mode     : Rose.Words.Word)
      return Boolean
   is
      use type Rose.Words.Word;
      Client : Rose.Interfaces.Users.Rights_Admin.Client.Rights_Admin_Client;
   begin
      if Admin = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Users.Rights_Admin.Client.Open (Client, Admin);
      return Rose.Interfaces.Users.Rights_Admin.Client.Allow
        (Client, User, Category, Mode) = 1;
   end Allow;

   --------------------
   -- Ask_First_User --
   --------------------

   procedure Ask_First_User
     (Console       : Rose.Capabilities.Capability;
      Output        : Rose.Capabilities.Capability;
      Name          : out String;
      Name_Last     : out Natural;
      Password      : out String;
      Password_Last : out Natural)
   is
      Terminal : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;

      function Valid_Name return Boolean
      is (Name_Last >= Name'First
          and then (for all Ch of Name (Name'First .. Name_Last) =>
                      Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                          | '_' | '-' | '.'));

   begin
      Name_Last := 0;
      Password_Last := 0;

      --  With no console there is no one to ask, and the empty name
      --  makes creating the user fail, which Run_Init reports.

      if Console = Rose.Capabilities.Null_Capability then
         Init.Calls.Send_String
           (Output, "init: no console to ask for the first user on" & NL);
         return;
      end if;

      Rose.Interfaces.Screens.Terminal.Client.Open (Terminal, Console);

      Init.Calls.Send_String
        (Output, NL & "Create the first user." & NL);
      loop
         Init.Calls.Send_String (Output, "User name: ");
         Read_Line (Terminal, Name, Name_Last);
         exit when Valid_Name;
         Init.Calls.Send_String
           (Output,
            "A user name is from 1 to 64 letters, digits, '_', '-' and"
            & " '.'." & NL);
      end loop;

      loop
         declare
            Again      : String (1 .. Max_Password_Length);
            Again_Last : Natural;
         begin

            --  The line break that ends a password isn't echoed either, so
            --  it is written after each.

            Rose.Interfaces.Screens.Terminal.Client.Disable_Echo (Terminal);
            Init.Calls.Send_String (Output, "Password: ");
            Read_Line (Terminal, Password, Password_Last);
            Init.Calls.Send_String (Output, NL & "Password again: ");
            Read_Line (Terminal, Again, Again_Last);
            Init.Calls.Send_String (Output, NL);
            Rose.Interfaces.Screens.Terminal.Client.Enable_Echo (Terminal);

            exit when Password_Last >= Password'First
              and then Password (Password'First .. Password_Last)
                         = Again (Again'First .. Again_Last);

            Init.Calls.Send_String
              (Output,
               (if Password_Last < Password'First
                then "The password is empty."
                else "The passwords are not the same."));
            Init.Calls.Send_String (Output, NL);
         end;
      end loop;

      Forget (Terminal);
   end Ask_First_User;

   --------------
   -- Ask_Zone --
   --------------

   procedure Ask_Zone
     (Console : Rose.Capabilities.Capability;
      Output  : Rose.Capabilities.Capability;
      Zones   : Rose.Capabilities.Capability;
      Admin   : Rose.Capabilities.Capability)
   is
      package Zones_Client renames Rose.Interfaces.Time.Zones.Client;
      package Zones_Admin renames Rose.Interfaces.Time.Zones_Admin.Client;

      Max_Zone_Length : constant := 64;
      --  Longer than any zone's name.

      Terminal  : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
      Finder    : Zones_Client.Zones_Client;
      Setter    : Zones_Admin.Zones_Admin_Client;
      Name      : String (1 .. Max_Zone_Length);
      Name_Last : Natural;
      Found     : Boolean;

      procedure Delete (Cap : Rose.Capabilities.Capability);
      --  Delete Cap, unless it is null.

      ------------
      -- Delete --
      ------------

      procedure Delete (Cap : Rose.Capabilities.Capability) is
      begin
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end Delete;

   begin
      if Console = Rose.Capabilities.Null_Capability
        or else Zones = Rose.Capabilities.Null_Capability
        or else Admin = Rose.Capabilities.Null_Capability
      then
         Delete (Admin);
         return;
      end if;

      Rose.Interfaces.Screens.Terminal.Client.Open (Terminal, Console);
      Zones_Client.Open (Finder, Zones);

      Init.Calls.Send_String
        (Output,
         NL & "The time zone is a name such as Europe/Amsterdam or"
         & " America/New_York." & NL);
      loop
         Init.Calls.Send_String (Output, "Time zone [UTC]: ");
         Read_Line (Terminal, Name, Name_Last);
         exit when Name_Last = 0;
         declare
            Zone : Rose.Interfaces.Time.Zone.Client.Zone_Client :=
                     Zones_Client.Get_Zone (Finder, Name (1 .. Name_Last));
         begin
            Found := not Zones_Client.Has_Error
              and then Rose.Interfaces.Time.Zone.Client.Get_Interface_Cap
                (Zone) /= Rose.Capabilities.Null_Capability;
            if Found then
               Rose.Interfaces.Time.Zone.Client.Close (Zone);
            end if;
         end;
         exit when Found;
         Init.Calls.Send_String (Output, "There is no time zone called ");
         Init.Calls.Send_String (Output, Name (1 .. Name_Last));
         Init.Calls.Send_String (Output, "." & NL);
      end loop;

      --  The client's subprogram caps go, but not Zones, which the self
      --  tests and the supervisor are given: its Close would delete it.

      Delete (Zones_Client.Get_Get_Zone_Cap (Finder));
      Delete (Zones_Client.Get_System_Zone_Cap (Finder));
      Delete (Zones_Client.Get_Zone_Count_Cap (Finder));
      Delete (Zones_Client.Get_Zone_Name_Cap (Finder));

      if Name_Last = 0 then
         Init.Calls.Send_String (Output, "The time zone is UTC." & NL);
      else
         Zones_Admin.Open (Setter, Admin);
         Zones_Admin.Set_System_Zone (Setter, Name (1 .. Name_Last));
         if Zones_Admin.Has_Error then
            Init.Calls.Send_String
              (Output,
               "init: unable to set the time zone, which stays UTC" & NL);
         else
            Init.Calls.Send_String (Output, "The time zone is ");
            Init.Calls.Send_String (Output, Name (1 .. Name_Last));
            Init.Calls.Send_String (Output, "." & NL);
         end if;
         Zones_Admin.Close (Setter);
      end if;

      if Name_Last = 0 then
         Delete (Admin);
      end if;
      Forget (Terminal);
   end Ask_Zone;

   -----------------
   -- Check_Login --
   -----------------

   function Check_Login
     (Auth     : Rose.Capabilities.Capability;
      Name     : String;
      Password : String)
      return Boolean
   is
      Client : Rose.Interfaces.Users.Auth.Client.Auth_Client;
   begin
      Rose.Interfaces.Users.Auth.Client.Open (Client, Auth);
      return Rose.Interfaces.Users.User.Client.Get_Interface_Cap
        (Rose.Interfaces.Users.Auth.Client.Login (Client, Name, Password))
        /= Rose.Capabilities.Null_Capability;
   end Check_Login;

   ------------------
   -- Check_Rights --
   ------------------

   function Check_Rights
     (Rights : Rose.Capabilities.Capability;
      User   : Rose.Capabilities.Capability;
      Role   : String)
      return Boolean
   is
      Rights_Client : Rose.Interfaces.Users.Rights.Client.Rights_Client;
      User_Client   : Rose.Interfaces.Users.User.Client.User_Client;
      Grant         : Rose.Words.Word;
      Granted       : Rose.Capabilities.Capability;
      Refused       : Boolean;
   begin
      if Rights = Rose.Capabilities.Null_Capability
        or else User = Rose.Capabilities.Null_Capability
      then
         return False;
      end if;

      Rose.Interfaces.Users.Rights.Client.Open (Rights_Client, Rights);
      Rose.Interfaces.Users.User.Client.Open (User_Client, User);

      --  An ordinary request has to be refused. If it isn't, end the
      --  grant, and fail.

      Rose.Interfaces.Users.Rights.Client.Request
        (Rights_Client, User_Client, Role, 0, Grant, Granted);
      Refused := Granted = Rose.Capabilities.Null_Capability;
      if not Refused then
         Rose.Interfaces.Users.Rights.Client.Finish
           (Rights_Client, User_Client, Grant);
         Rose.System_Calls.Delete_Cap (Granted);
      end if;

      --  A request under sudo has to be granted.

      Rose.Interfaces.Users.Rights.Client.Request
        (Rights_Client, User_Client, Role, 1, Grant, Granted);
      if Granted = Rose.Capabilities.Null_Capability then
         return False;
      end if;
      Rose.Interfaces.Users.Rights.Client.Finish
        (Rights_Client, User_Client, Grant);
      Rose.System_Calls.Delete_Cap (Granted);

      return Refused;
   end Check_Rights;

   -----------------------
   -- Create_First_User --
   -----------------------

   procedure Create_First_User
     (Name     : String;
      Password : String;
      Admin    : Rose.Capabilities.Capability;
      User     : out Rose.Capabilities.Capability;
      Home     : out Rose.Capabilities.Capability)
   is
      use Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
      package Files renames Rose.Interfaces.Files.Writable_File.Client;
      package Writers renames Rose.Interfaces.Streams.Releasable_Writer.Client;

      Admin_Client : Rose.Interfaces.Users.Auth_Admin.Client.Auth_Admin_Client;
      User_Client  : Rose.Interfaces.Users.User.Client.User_Client;
      Directory    : Kinded_Writable_Directory_Client;
      Rc_File      : Files.Writable_File_Client;
      Rc_Writer    : Writers.Releasable_Writer_Client;
      Rc_Text      : Storage_Array (1 .. Petal_Rc'Length);
   begin
      User := Rose.Capabilities.Null_Capability;
      Home := Rose.Capabilities.Null_Capability;

      if Admin = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Users.Auth_Admin.Client.Open (Admin_Client, Admin);
      User_Client :=
        Rose.Interfaces.Users.Auth_Admin.Client.New_User
          (Admin_Client, Name, Password);
      if Rose.Interfaces.Users.User.Client.Get_Interface_Cap (User_Client)
        = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Directory := Rose.Interfaces.Users.User.Client
        .Home_Directory (User_Client);
      if Get_Interface_Cap (Directory) = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rc_File := Create_File (Directory, ".petalrc");
      if Files.Get_Interface_Cap (Rc_File)
        = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      for I in Petal_Rc'Range loop
         Rc_Text (Storage_Offset (I - Petal_Rc'First + 1)) :=
           Character'Pos (Petal_Rc (I));
      end loop;
      Rc_Writer := Files.Rewrite (Rc_File);
      Writers.Write (Rc_Writer, Rc_Text);
      Writers.Release (Rc_Writer);
      Writers.Close (Rc_Writer);

      User := Rose.Interfaces.Users.User.Client
        .Get_Interface_Cap (User_Client);
      Home := Get_Interface_Cap (Directory);
   end Create_First_User;

   -----------------------------
   -- Create_System_Directory --
   -----------------------------

   procedure Create_System_Directory
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Media           : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      System          : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;

      Null_Launch      : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "null_stream");

      Fixed_Ancestor : Rose.Objects.Endpoint_Id
        renames Rose.Interfaces.Files.Writable_Directory
                  .Fixed_Directory_Interface;
      --  A Writable_Directory interface cap gives its ancestor
      --  Fixed_Directory, as the generated clients ask for it (#2206).

      function Launch_Command
        (Program : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability;
      --  Launch Program as a command, against init's own bank, and return
      --  its command endpoint, or the null cap.

      --------------------
      -- Launch_Command --
      --------------------

      function Launch_Command
        (Program : Rose.Capabilities.Capability)
         return Rose.Capabilities.Capability
      is
         Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      begin
         Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Program);
         return Rose.Interfaces.Processes.Launch.Client.Launch_Command
           (Launcher, Rose.Capabilities.Null_Capability);
      end Launch_Command;

      Params      : aliased Rose.Invocation.Invocation_Record;
      Endpoint    : Rose.Capabilities.Capability;
      Served      : Rose.Capabilities.Capability;
      Null_Cap    : Rose.Capabilities.Capability;
      Directory   : Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;
      Null_Stream : Rose.Interfaces.Streams.Stream.Client.Stream_Client;
      Linking        : Rose.Capabilities.Capability;
      Null_Dir_Cap   : Rose.Capabilities.Capability;
      Linker         : Rose.Interfaces.Files.Linking_Directory.Client
        .Linking_Directory_Client;
      Null_Directory : Rose.Interfaces.Files.Writable_Directory.Client
        .Writable_Directory_Client;

      procedure Write_Read_Only
        (Name : String;
         Text : String);
      --  Create the ordinary file Name in the system directory, write
      --  Text to it, and make it read-only, with the right that only
      --  init has (ADR 0036, section 8; #1121). Init keeps no cap to it.

      ---------------------
      -- Write_Read_Only --
      ---------------------

      procedure Write_Read_Only
        (Name : String;
         Text : String)
      is
         use Rose.Interfaces.Files.Writable_File.Client;
         use Rose.Interfaces.Streams.Releasable_Writer.Client;
         Piece     : constant := 256;
         --  Text is written in pieces of at most this many bytes, so that
         --  the stack is bounded (init is built with -Wstack-usage).
         File      : Writable_File_Client :=
           Rose.Interfaces.Files.Writable_Directory.Client.Create_File
             (Directory, Name);
         Protector : Rose.Interfaces.Files.Protecting_Directory.Client
           .Protecting_Directory_Client;
      begin
         if Get_Interface_Cap (File) /= Rose.Capabilities.Null_Capability
         then
            declare
               Writer : Releasable_Writer_Client := Rewrite (File);
               Data   : Storage_Array (1 .. Piece);
               Last   : Storage_Offset := 0;
            begin
               for Ch of Text loop
                  Last := Last + 1;
                  Data (Last) := Character'Pos (Ch);
                  if Last = Piece then
                     Write (Writer, Data);
                     Last := 0;
                  end if;
               end loop;
               if Last > 0 then
                  Write (Writer, Data (1 .. Last));
               end if;
               Release (Writer);
               Close (Writer);
            end;
            Close (File);
            Rose.Interfaces.Files.Protecting_Directory.Client.Open
              (Protector, Linking);
            Rose.Interfaces.Files.Protecting_Directory.Client.Make_Read_Only
              (Protector, Name);
         end if;
      end Write_Read_Only;

   begin
      System := Rose.Capabilities.Null_Capability;

      if Null_Launch = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Nothing holds the directory's Control, so the system directory
      --  isn't replaced by an update.

      Init.Library.Launch_Directory
        (Find_Cap, Create_Endpoint, Cap_Sets, Kinds, Served, Linking);
      if Served = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  The null stream command's roles, Create_Endpoint, Cap_Set_Service
      --  and Clock_Service, and its results Served, Null_Directory and
      --  Control (src/drivers/null_stream/rose-core-null_stream.idl). It
      --  deletes its own caps with the Delete flag (#1022), as every
      --  program does (#1023). Control is its Replaceable interface, which
      --  an update finds for itself (#1094), so init doesn't keep it.

      Endpoint := Launch_Command (Null_Launch);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Cap_Set_Service", Cap_Sets);
      Rose.Launch_Calls.Send_Cap (Params, "Time.Clock_Service", Clock);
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

      Null_Cap := Params.Caps (0);
      Null_Dir_Cap := Params.Caps (1);
      if Params.Caps (2) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Params.Caps (2));
      end if;

      Rose.Interfaces.Files.Writable_Directory.Client.Open
        (Directory, Served);
      Rose.Interfaces.Streams.Stream.Client.Open (Null_Stream, Null_Cap);
      Rose.Interfaces.Files.Writable_Directory.Client.Add_Special_File
        (Directory, "null", Null_Stream);

      if Rose.Interfaces.Files.Writable_Directory.Client.Find_Entry
        (Directory, "null") = 0
      then
         return;
      end if;

      --  The null directory, as null-directory, through the right to
      --  link into the system directory that only init has (#1045).

      Rose.Interfaces.Files.Writable_Directory.Client.Open
        (Null_Directory, Null_Dir_Cap);
      Rose.Interfaces.Files.Linking_Directory.Client.Open (Linker, Linking);
      Rose.Interfaces.Files.Linking_Directory.Client.Add_Directory
        (Linker, "null-directory", Null_Directory);

      --  The library, which petal names //library, and which is
      --  read-only to everyone through the system directory (ADR 0050).

      if Library /= Rose.Capabilities.Null_Capability then
         declare
            Library_Directory : Rose.Interfaces.Files.Writable_Directory
              .Client.Writable_Directory_Client;
         begin
            Rose.Interfaces.Files.Writable_Directory.Client.Open
              (Library_Directory, Library);
            Rose.Interfaces.Files.Linking_Directory.Client.Add_Directory
              (Linker, "library", Library_Directory);
         end;
      end if;

      --  The USB sticks' file systems, which petal names //media, and
      --  which are read-only to everyone (ADR 0078, section 2). The root
      --  is a Directory, which has no writable view to link.

      if Media /= Rose.Capabilities.Null_Capability then
         declare
            Media_Directory : Rose.Interfaces.Files.Directory.Client
              .Directory_Client;
         begin
            Rose.Interfaces.Files.Directory.Client.Open
              (Media_Directory, Media);
            Rose.Interfaces.Files.Linking_Directory.Client
              .Add_Read_Only_Directory (Linker, "media", Media_Directory);
         end;
      end if;

      --  The packages server's archives, which everyone can read as
      --  //system/packages, so that anyone can see what is installed (ADR
      --  0077, section 2). Only the packages server can change them.

      if Packages /= Rose.Capabilities.Null_Capability then
         declare
            Packages_Directory : Rose.Interfaces.Files.Writable_Directory
              .Client.Writable_Directory_Client;
         begin
            Rose.Interfaces.Files.Writable_Directory.Client.Open
              (Packages_Directory, Packages);
            Rose.Interfaces.Files.Linking_Directory.Client.Add_Directory
              (Linker, "packages", Packages_Directory);
         end;
      end if;

      --  version, the Rose version and build id, and views, the views
      --  that the interfaces declare, which petal reads to pass a command
      --  the view of its bound (ADR 0048, section 5; #1226), as ordinary
      --  files that nobody can change.

      Write_Read_Only ("version", Rose.Build.Full_Name & ASCII.LF);
      Write_Read_Only ("views", Rose.Views.Text);

      System := Rose.System_Calls.Ancestor_Cap (Served, Fixed_Ancestor);
   end Create_System_Directory;

   -------------------
   -- Find_Commands --
   -------------------

   function Find_Commands
     (Registry : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is
   begin
      if Packages_Lookup = Rose.Capabilities.Null_Capability then
         return Registry;
      end if;
      return Packages_Lookup;
   end Find_Commands;

   ------------
   -- Forget --
   ------------

   procedure Forget
     (Console : in out Rose.Interfaces.Screens.Terminal.Client.Terminal_Client)
   is
      use Rose.Interfaces.Screens.Terminal.Client;
      Caps : constant Rose.Capabilities.Capability_Array :=
        (Get_Read_Cap (Console), Get_Write_Cap (Console),
         Get_Get_Size_Cap (Console), Get_Move_Cursor_Cap (Console),
         Get_Clear_Cap (Console), Get_Clear_To_End_Of_Line_Cap (Console),
         Get_Scroll_Cap (Console), Get_Set_Attributes_Cap (Console),
         Get_Read_Key_Cap (Console),
         Get_Disable_Line_Editing_Cap (Console),
         Get_Enable_Line_Editing_Cap (Console),
         Get_Enable_Echo_Cap (Console), Get_Disable_Echo_Cap (Console));
   begin
      for Cap of Caps loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;
   end Forget;

   --------------------
   -- Package_Layers --
   --------------------

   function Package_Layers return Rose.Capabilities.Capability is
   begin
      return Packages_Layers;
   end Package_Layers;

   ---------------
   -- Read_Line --
   ---------------

   procedure Read_Line
     (Console : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
      Line    : out String;
      Last    : out Natural)
   is
      Buffer : Storage_Array (1 .. 256);
      Count  : Storage_Offset;
   begin
      Last := Line'First - 1;
      loop
         Rose.Interfaces.Screens.Terminal.Client.Read (Console, Buffer, Count);
         exit when Count < Buffer'First;
         for Byte of Buffer (Buffer'First .. Count) loop
            if Byte = 10 then
               return;
            elsif Byte /= 13 and then Last < Line'Last then
               Last := Last + 1;
               Line (Last) := Character'Val (Byte);
            end if;
         end loop;
      end loop;
   end Read_Line;

   -------------
   -- Root_Of --
   -------------

   function Root_Of
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability;
      Tracer    : Boolean)
      return Rose.Capabilities.Capability
   is
      package Banks renames Rose.Interfaces.Storage.Bank.Client;
      package Stores renames Rose.Interfaces.Storage.Store.Client;
      package Ways renames Rose.Interfaces.Processes.Observing.Client;
      Store     : Stores.Store_Client;
      Way       : Ways.Observing_Client;
      Root_Bank : Banks.Bank_Client;
      Token     : Rose.Words.Word_64;
      Call      : aliased Rose.Invocation.Invocation_Record;
      Result    : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   begin
      if Storage = Rose.Capabilities.Null_Capability
        or else Observing = Rose.Capabilities.Null_Capability
      then
         return Result;
      end if;

      --  Init keeps Storage and Observing, so it deletes only the caps
      --  that opening their clients made.

      Stores.Open (Store, Storage);
      Root_Bank := Stores.Get_Root_Bank (Store);
      Token := Banks.Observer_Token (Root_Bank);
      Banks.Close (Root_Bank);
      Rose.System_Calls.Delete_Cap
        (Stores.Get_Add_Backing_Store_Cap (Store));
      Rose.System_Calls.Delete_Cap (Stores.Get_Get_Root_Bank_Cap (Store));

      --  The observer's or tracer's client would make a cap for each of
      --  its endpoints, which the broker makes for itself, so init asks
      --  for the interface alone.

      Ways.Open (Way, Observing);
      Rose.System_Calls.Initialize_Send
        (Call,
         (if Tracer then Ways.Get_Trace_Cap (Way)
          else Ways.Get_Observe_Cap (Way)));
      Rose.System_Calls.Send_Word (Call, Token);
      Rose.System_Calls.Receive_Caps (Call, 1);
      Rose.System_Calls.Invoke_Capability (Call);
      if not Call.Control.Flags (Rose.Invocation.Error) then
         Result := Rose.Invocation.Sent_Cap (Call, 0);
      end if;
      Rose.System_Calls.Delete_Cap (Ways.Get_Observe_Cap (Way));
      Rose.System_Calls.Delete_Cap (Ways.Get_Trace_Cap (Way));
      return Result;
   end Root_Of;

   -------------------
   -- Root_Observer --
   -------------------

   function Root_Observer
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is (Root_Of (Storage, Observing, Tracer => False));

   -----------------
   -- Root_Tracer --
   -----------------

   function Root_Tracer
     (Storage   : Rose.Capabilities.Capability;
      Observing : Rose.Capabilities.Capability)
      return Rose.Capabilities.Capability
   is (Root_Of (Storage, Observing, Tracer => True));

   ----------------
   -- Start_Auth --
   ----------------

   procedure Start_Auth
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Auth            : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "auth");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      Auth := Rose.Capabilities.Null_Capability;
      Admin := Rose.Capabilities.Null_Capability;
      Control := Rose.Capabilities.Null_Capability;

      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/utilities/auth/rose-core-auth.idl
      --  declares them, each named (ADR 0052); its argument Kinds; and
      --  its results Auth, Admin and Control. There are more than four
      --  caps, so they are named first and sent together.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Kinds");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Commands,
          Cap_Sets,
          Clock,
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

      Auth := Params.Caps (0);
      Admin := Params.Caps (1);
      Control := Params.Caps (2);
   end Start_Auth;

   -------------------
   -- Start_Console --
   -------------------

   procedure Start_Console (Control : Rose.Capabilities.Capability) is
      Supervisor : Rose.Interfaces.Screens.Supervisor.Client
        .Supervisor_Client;
   begin
      Rose.Interfaces.Screens.Supervisor.Client.Open (Supervisor, Control);
      Rose.Interfaces.Screens.Supervisor.Client.Start (Supervisor);
   end Start_Console;

   ----------------
   -- Start_Http --
   ----------------

   procedure Start_Http
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Http            : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Http_Launch   : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "http");
      Reader_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "http_reader");
      Writer_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "http_writer");
      Launcher      : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint      : Rose.Capabilities.Capability;
      Params        : aliased Rose.Invocation.Invocation_Record;
   begin
      Http := Rose.Capabilities.Null_Capability;

      if Http_Launch = Rose.Capabilities.Null_Capability
        or else Reader_Launch = Rose.Capabilities.Null_Capability
        or else Writer_Launch = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Http_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/drivers/http/rose-core-http.idl declares
      --  them, each named (ADR 0052): Create_Endpoint and Create_Signal,
      --  which it gives each http_reader, with Random and Clock, which
      --  https needs (#1865), and Cap_Set_Service, for its handover to a
      --  new version (#1094); its arguments Reader_Launch and
      --  Writer_Launch, http_writer's (ADR 0057, section 7);
      --  and its results Service and Control. Control is its Replaceable
      --  interface, which an update finds for itself, so init doesn't
      --  keep it. There are more than four caps, so they are named first
      --  and sent together.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Entropy.Random_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Reader_Launch");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Writer_Launch");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Rose.Init_Capabilities.Create_Signal_Cap,
          Cap_Sets,
          Random,
          Clock,
          Reader_Launch,
          Writer_Launch));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Http := Params.Caps (0);
      if Params.Caps (1) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Params.Caps (1));
      end if;
   end Start_Http;

   -----------------
   -- Start_Kinds --
   -----------------

   procedure Start_Kinds
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Table           : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;

      package Registries renames
        Rose.Interfaces.Files.Viewing_Kind_Registry.Client;

      Kinds_Launch   : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "kinds");
      Records_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "records");
      Zip_Launch     : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "zip");
      View_Launch    : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "zip_view");

      Kind_Table_Ancestor         : Rose.Objects.Endpoint_Id
        renames Rose.Interfaces.Files.Viewing_Kind_Registry
                  .Kind_Table_Interface;
      Viewing_Kind_Table_Ancestor : Rose.Objects.Endpoint_Id
        renames Rose.Interfaces.Files.Viewing_Kind_Registry
                  .Viewing_Kind_Table_Interface;
      --  A Viewing_Kind_Registry interface cap gives its ancestors
      --  Kind_Table and Viewing_Kind_Table, as the generated clients ask
      --  for them (#2206).

      function Ancestor
        (Id : Rose.Objects.Endpoint_Id)
         return Rose.Capabilities.Capability;
      --  The registry's ancestor Id, or the null cap if it fails.

      Launcher : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Records  : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Zip      : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      View     : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Registry : Registries.Viewing_Kind_Registry_Client;
      Endpoint : Rose.Capabilities.Capability;
      Params   : aliased Rose.Invocation.Invocation_Record;

      --------------
      -- Ancestor --
      --------------

      function Ancestor
        (Id : Rose.Objects.Endpoint_Id)
         return Rose.Capabilities.Capability
      is (Rose.System_Calls.Ancestor_Cap
            (Registries.Get_Interface_Cap (Registry), Id));

   begin
      Table := Rose.Capabilities.Null_Capability;

      if Kinds_Launch = Rose.Capabilities.Null_Capability
        or else Records_Launch = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Kinds_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/drivers/kinds/rose-core-kinds.idl
      --  declares them, each named (ADR 0052); and its results Registry
      --  and Control. Nothing keeps Control: an update
      --  replaces kinds as it does every restored server that answers
      --  Replaceable (ADR 0031, section 4).

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap (Params, "Caps.Cap_Set_Service", Cap_Sets);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Rose.System_Calls.Delete_Cap (Params.Caps (1));
      Registries.Open
        (Registry, Params.Caps (0));

      --  The record file (ADR 0047, sections 4 and 5).

      Rose.Interfaces.Processes.Launch.Client.Open (Records, Records_Launch);
      Registries.Add_Kind
        (Registry, Rose.Interfaces.Records.Sequence.Sequence_Interface,
         Records);

      --  The zip archive (ADR 0074), if the system has its command.

      if Zip_Launch /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Processes.Launch.Client.Open (Zip, Zip_Launch);
         Registries.Add_Kind
           (Registry,
            Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface,
            Zip);
      end if;

      --  Its viewer (ADR 0074, section 9), if the system has it, whether
      --  or not it has the kind.

      if View_Launch /= Rose.Capabilities.Null_Capability then
         Rose.Interfaces.Processes.Launch.Client.Open (View, View_Launch);
         Registries.Add_Viewer
           (Registry,
            Rose.Interfaces.Archives.Zip_Archive.Zip_Archive_Interface,
            View);
      end if;

      if not Registries.Has_Error then
         Table := Ancestor (Kind_Table_Ancestor);
         Viewing_Table := Ancestor (Viewing_Kind_Table_Ancestor);
      end if;

      Registries.Close (Registry);
   end Start_Kinds;

   ----------------
   -- Start_Lock --
   ----------------

   function Start_Lock
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Console_Lock    : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "lock");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      Control := Rose.Capabilities.Null_Capability;
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps and its Console_Lock and Auth arguments, as
      --  src/utilities/lock/rose-core-lock.idl declares them, each named
      --  (ADR 0052); and its result, Control.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Handle_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Files.System_Directory");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Console_Lock");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Auth");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Rose.Init_Capabilities.Create_Signal_Cap,
          Rose.Init_Capabilities.Handle_Signal_Cap,
          Find_Commands (Commands),
          Timer,
          System,
          Console_Lock,
          Auth));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return False;
      end if;

      Control := Params.Caps (0);
      return True;
   end Start_Lock;

   -----------------
   -- Start_Media --
   -----------------

   procedure Start_Media
     (Find_Cap : Rose.Capabilities.Capability;
      Clock    : Rose.Capabilities.Capability;
      Zones    : Rose.Capabilities.Capability;
      Root     : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Media_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "media");
      Launcher     : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint     : Rose.Capabilities.Capability;
      Params       : aliased Rose.Invocation.Invocation_Record;
   begin
      Root := Rose.Capabilities.Null_Capability;

      if Media_Launch = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Media_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/drivers/media/rose-core-media.idl
      --  declares them, each named (ADR 0052), and its result, its root.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap (Params, "Time.Clock_Service", Clock);
      Rose.Launch_Calls.Send_Cap (Params, "Time.Zones_Service", Zones);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Root := Params.Caps (0);
   end Start_Media;

   ---------------
   -- Start_NTP --
   ---------------

   procedure Start_NTP
     (Find_Cap   : Rose.Capabilities.Capability;
      Cap_Sets   : Rose.Capabilities.Capability;
      Random     : Rose.Capabilities.Capability;
      Hosts      : Rose.Capabilities.Capability;
      Status     : Rose.Capabilities.Capability;
      Resolver   : Rose.Capabilities.Capability;
      Clock_Sync : Rose.Capabilities.Capability;
      Settings   : Rose.Capabilities.Capability;
      Admin      : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Null_Cap   : constant Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
      NTP_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "ntp");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Library    : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      Admin := Null_Cap;

      if NTP_Launch = Null_Cap or else Cap_Sets = Null_Cap
        or else Random = Null_Cap or else Hosts = Null_Cap
        or else Status = Null_Cap or else Resolver = Null_Cap
        or else Clock_Sync = Null_Cap or else Settings = Null_Cap
      then
         return;
      end if;

      Library := Init.Library.Package_Directory ("rose/core");
      if Library = Null_Cap then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, NTP_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Null_Cap);
      if Endpoint = Null_Cap then
         Rose.System_Calls.Delete_Cap (Library);
         return;
      end if;

      --  Its roles' caps, each named (ADR 0052), and its arguments
      --  Library and Settings: more than four, so they are named with
      --  Add_Name and sent together (#234).

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Entropy.Random_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Network.Remote_Hosts_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Network.Status_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Network.Resolver_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Time.Clock_Sync_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Library");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Settings");
      Rose.System_Calls.Send_Caps
        (Params,
         (Cap_Sets, Random, Hosts, Status, Resolver, Clock_Sync, Library,
          Settings));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.System_Calls.Delete_Cap (Library);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
      then
         return;
      end if;

      --  Its results: Admin, then the Replaceable.

      if Params.Control.Flags (Rose.Invocation.Send_Caps) then
         Admin := Params.Caps (0);
         if Params.Caps (1) /= Null_Cap then
            Rose.System_Calls.Delete_Cap (Params.Caps (1));
         end if;
      end if;
   end Start_NTP;

   -------------------
   -- Start_Observe --
   -------------------

   procedure Start_Observe
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Mem_Observer    : Rose.Capabilities.Capability;
      Store_Observer  : Rose.Capabilities.Capability;
      Log_Observer    : Rose.Capabilities.Capability;
      Statistics      : out Rose.Capabilities.Capability;
      Observing       : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Observe_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "observe");
      Launcher       : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint       : Rose.Capabilities.Capability;
      Params         : aliased Rose.Invocation.Invocation_Record;
   begin
      Statistics := Rose.Capabilities.Null_Capability;
      Observing := Rose.Capabilities.Null_Capability;

      if Observe_Launch = Rose.Capabilities.Null_Capability
        or else Mem_Observer = Rose.Capabilities.Null_Capability
        or else Store_Observer = Rose.Capabilities.Null_Capability
        or else Log_Observer = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open
        (Launcher, Observe_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/drivers/observe/rose-core-observe.idl
      --  declares them, each named (ADR 0052): Create_Endpoint,
      --  Rescind_Cap, which ends the caps to a released observer,
      --  Cap_Set_Service, for its handover to a new version (#1094), the
      --  kernel's Process_Readings, Process_Caps and Process_Trace (ADR
      --  0083, section 2), and the observer
      --  interfaces of mem, the store and the log server (#1930); and
      --  its results Statistics,
      --  Observing and Control. Control is its Replaceable interface,
      --  which an update finds for itself, so init doesn't keep it.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      --  Nine caps are more than one invocation carries, so Send_Caps
      --  sends them, as many as it takes.

      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Rescind_Cap");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Processes.Process_Readings");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Processes.Process_Caps");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Processes.Process_Trace");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Processes.Memory_Observer_Service");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Storage.Store_Observer_Service");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Checkpoints.Log_Observer_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint,
          Rose.Init_Capabilities.Rescind_Cap,
          Cap_Sets,
          Rose.Init_Capabilities.Process_Readings_Cap,
          Rose.Init_Capabilities.Process_Caps_Cap,
          Rose.Init_Capabilities.Process_Trace_Cap,
          Mem_Observer,
          Store_Observer,
          Log_Observer));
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

      Statistics := Params.Caps (0);
      Observing := Params.Caps (1);
      if Params.Caps (2) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Params.Caps (2));
      end if;
   end Start_Observe;

   --------------------
   -- Start_Packages --
   --------------------

   procedure Start_Packages
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Exec            : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Kinds           : Rose.Capabilities.Capability;
      Library         : Rose.Capabilities.Capability;
      Archives        : out Rose.Capabilities.Capability;
      Packages        : out Rose.Capabilities.Capability;
      Library_Admin   : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;

      Page_Limit   : constant := 16#4000#;
      Region_Limit : constant := 64;
      --  The packages server's own bank: 64 MiB, and as many regions as
      --  a process needs with room to spare. Its archives are the
      --  directory's, and the executables that it installs are exec's.

      Packages_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "packages");
      Bank            : Rose.Capabilities.Capability;
      Directory       : Rose.Capabilities.Capability;
      Linking         : Rose.Capabilities.Capability;
      Launcher        : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint        : Rose.Capabilities.Capability;
      Params          : aliased Rose.Invocation.Invocation_Record;

      Lookup_Ancestor    : Rose.Objects.Endpoint_Id
        renames Rose.Interfaces.Packages.Maintenance.Lookup_Interface;
      Installed_Ancestor : Rose.Objects.Endpoint_Id
        renames Rose.Interfaces.Packages.Maintenance.Installed_Interface;
      --  A Maintenance interface cap gives its ancestors Lookup and
      --  Installed, as the generated clients ask for them (#2206).

      function Ancestor
        (Interface_Cap : Rose.Capabilities.Capability;
         Id            : Rose.Objects.Endpoint_Id)
         return Rose.Capabilities.Capability
      is (Rose.System_Calls.Ancestor_Cap (Interface_Cap, Id));
      --  The view of Interface_Cap's object as its ancestor Id, or the
      --  null cap if it doesn't give one.
   begin
      Archives := Rose.Capabilities.Null_Capability;
      Packages := Rose.Capabilities.Null_Capability;
      Library_Admin := Rose.Capabilities.Null_Capability;

      if Packages_Launch = Rose.Capabilities.Null_Capability
        or else Exec = Rose.Capabilities.Null_Capability
        or else Commands = Rose.Capabilities.Null_Capability
        or else Kinds = Rose.Capabilities.Null_Capability
        or else Library = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Bank := Init.Grants.Bank (Page_Limit, Region_Limit);
      if Bank = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  system/packages. Nothing links into it, and nothing holds its
      --  Control, so it isn't replaced by an update. It has the kinds,
      --  so that the packages server can create its archives as files of
      --  the zip kind (#2193).

      Init.Library.Launch_Directory
        (Find_Cap, Create_Endpoint, Cap_Sets, Kinds, Directory, Linking);
      if Directory = Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Bank);
         return;
      end if;
      Rose.System_Calls.Delete_Cap (Linking);

      Rose.Interfaces.Processes.Launch.Client.Open
        (Launcher, Packages_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Bank);
      Rose.System_Calls.Delete_Cap (Bank);
      if Endpoint = Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Directory);
         return;
      end if;

      --  Its roles' caps, as src/drivers/packages/rose-core-packages.idl
      --  declares them, each named (ADR 0052): Create_Endpoint, and
      --  Cap_Set_Service, for its handover to a new version; its
      --  arguments Exec, Commands, Archives and Library; and its results
      --  System, Library_Admin, User_Layers and Control. Six caps are
      --  more than an
      --  invocation
      --  carries, so they are named first and sent with Send_Caps (#234).
      --  Control is
      --  its Replaceable interface, which an update finds for itself, so
      --  init doesn't keep it.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Caps.Cap_Set_Service");
      Rose.Launch_Calls.Add_Name (Rose.Launch_Manifests.Cap_Entry, "Exec");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Commands");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Archives");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Library");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint, Cap_Sets, Exec, Commands, Directory, Library));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         Rose.System_Calls.Delete_Cap (Directory);
         return;
      end if;

      Archives := Directory;
      Packages := Params.Caps (0);
      Library_Admin := Params.Caps (1);
      Packages_Layers := Params.Caps (2);
      if Params.Caps (3) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Params.Caps (3));
      end if;

      --  Its Commands.Lookup and Packages.Installed views (#2078), which
      --  init keeps after it gives Packages to the rights broker. Asked
      --  for an ancestor, the Maintenance interface cap gives Lookup for
      --  the first and Installed for the second, as the generated
      --  clients ask for them.

      Packages_Lookup := Ancestor (Packages, Lookup_Ancestor);
      Packages_Installed := Ancestor (Packages, Installed_Ancestor);
   end Start_Packages;

   ------------------
   -- Start_Rights --
   ------------------

   procedure Start_Rights
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Clock_Admin     : Rose.Capabilities.Capability;
      Storage         : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability;
      Local_Ports     : Rose.Capabilities.Capability;
      Packages        : Rose.Capabilities.Capability;
      Zones_Admin     : Rose.Capabilities.Capability;
      Servers_Admin   : Rose.Capabilities.Capability;
      Rights          : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "rights");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
      Observer   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
      Tracer     : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;


   begin
      Rights := Rose.Capabilities.Null_Capability;
      Admin := Rose.Capabilities.Null_Capability;

      if Launch_Cap = Rose.Capabilities.Null_Capability
        or else Clock_Admin = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return;
      end if;

      --  Its roles' caps, as src/utilities/rights/rose-core-rights.idl
      --  declares them, each named (ADR 0052). There are nine, more than
      --  an invocation carries, so they are named first and sent with
      --  Send_Caps (#234). The tracer of the root bank is for the
      --  System_Tracer_Service role (ADR 0083, section 2).

      Observer := Root_Observer (Storage, Observing);
      Tracer := Root_Tracer (Storage, Observing);
      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Streams.Standard_Output");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Time.Clock_Admin_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry,
         "Processes.System_Observer_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry,
         "Processes.System_Tracer_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Network.Local_Ports_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry,
         "Packages.System_Packages_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Time.Zones_Admin_Service");
      Rose.Launch_Calls.Add_Name
        (Rose.Launch_Manifests.Cap_Entry, "Time.Time_Servers_Admin_Service");
      Rose.System_Calls.Send_Caps
        (Params,
         (Create_Endpoint, Console, Clock_Admin, Observer, Tracer,
          Local_Ports, Packages, Zones_Admin, Servers_Admin));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);

      --  The launch sent the broker its own copies of the observer and
      --  the tracer.

      for Cap of Rose.Capabilities.Capability_Array'(Observer, Tracer) loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Rights := Params.Caps (0);
      Admin := Params.Caps (1);
   end Start_Rights;

   ----------------------
   -- Start_Supervisor --
   ----------------------

   function Start_Supervisor
     (Find_Cap        : Rose.Capabilities.Capability;
      Console         : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Rescind_Cap     : Rose.Capabilities.Capability;
      Commands        : Rose.Capabilities.Capability;
      Timer           : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Rights          : Rose.Capabilities.Capability;
      System          : Rose.Capabilities.Capability;
      Hosts           : Rose.Capabilities.Capability;
      Status          : Rose.Capabilities.Capability;
      Resolver        : Rose.Capabilities.Capability;
      Http            : Rose.Capabilities.Capability;
      Statistics      : Rose.Capabilities.Capability;
      Observing       : Rose.Capabilities.Capability;
      Zones           : Rose.Capabilities.Capability;
      Random          : Rose.Capabilities.Capability;
      Sink            : Rose.Capabilities.Capability;
      Auth            : Rose.Capabilities.Capability;
      Sessions        : Rose.Capabilities.Capability;
      Lock            : Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Words.Word;
      Launch_Cap : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "supervisor");
      Launcher   : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint   : Rose.Capabilities.Capability;
      Params     : aliased Rose.Invocation.Invocation_Record;
   begin
      Control := Rose.Capabilities.Null_Capability;
      if Launch_Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Launch_Cap);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      --  Its roles' caps and its Auth, Sessions, Lock and User_Layers
      --  arguments, as src/utilities/supervisor/rose-core-supervisor.idl
      --  declares them, each named (ADR 0052); and its result, Control.
      --  User_Layers is packages', or null if packages didn't start: the
      --  supervisor is the only process given it (#2083).

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Screens.Console");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Endpoint");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Rescind_Cap");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Create_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Caps.Handle_Signal");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Commands.Find_Command");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Timer_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Clock_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Users.Rights_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Files.System_Directory");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Network.Remote_Hosts_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.Status_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.Resolver_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Network.HTTP_Service");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Processes.System_Statistics_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Processes.Observing_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Files.Viewing_Kinds");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Time.Zones_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Entropy.Random_Service");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Packages.Installed_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Entropy.Sink_Service");
      Rose.Launch_Calls.Add_Name
        (Cap_Entry, "Processes.Accounting_Service");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Auth");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Sessions");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "Lock");
      Rose.Launch_Calls.Add_Name (Cap_Entry, "User_Layers");
      Rose.System_Calls.Send_Caps
        (Params,
         (Console,
          Create_Endpoint,
          Rescind_Cap,
          Rose.Init_Capabilities.Create_Signal_Cap,
          Rose.Init_Capabilities.Handle_Signal_Cap,
          Find_Commands (Commands),
          Timer,
          Clock,
          Rights,
          System,
          Hosts,
          Status,
          Resolver,
          Http,
          Statistics,
          Observing,
          Viewing_Table,
          Zones,
          Random,
          Packages_Installed,
          Sink,
          Rose.Init_Capabilities.Account_Service_Cap,
          Auth,
          Sessions,
          Lock,
          Packages_Layers));
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return False;
      end if;

      Control := Params.Caps (0);
      return True;
   end Start_Supervisor;

   -----------------
   -- Start_Zones --
   -----------------

   procedure Start_Zones
     (Find_Cap        : Rose.Capabilities.Capability;
      Create_Endpoint : Rose.Capabilities.Capability;
      Cap_Sets        : Rose.Capabilities.Capability;
      Settings        : Rose.Capabilities.Capability;
      Zones           : out Rose.Capabilities.Capability;
      Admin           : out Rose.Capabilities.Capability)
   is
      use type Rose.Words.Word;
      Zones_Launch : constant Rose.Capabilities.Capability :=
        Init.Calls.Find_In_Map (Find_Cap, "zones");
      Library      : constant Rose.Capabilities.Capability :=
        Init.Library.Package_Directory ("");
      Launcher     : Rose.Interfaces.Processes.Launch.Client.Launch_Client;
      Endpoint     : Rose.Capabilities.Capability;
      Params       : aliased Rose.Invocation.Invocation_Record;
   begin
      Zones := Rose.Capabilities.Null_Capability;
      Admin := Rose.Capabilities.Null_Capability;

      if Zones_Launch = Rose.Capabilities.Null_Capability
        or else Library = Rose.Capabilities.Null_Capability
      then
         return;
      end if;

      Rose.Interfaces.Processes.Launch.Client.Open (Launcher, Zones_Launch);
      Endpoint :=
        Rose.Interfaces.Processes.Launch.Client.Launch_Command
          (Launcher, Rose.Capabilities.Null_Capability);
      if Endpoint = Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Library);
         return;
      end if;

      --  Its roles' caps, as src/drivers/zones/rose-core-zones.idl
      --  declares them, each named (ADR 0052): Create_Endpoint, and
      --  Cap_Set_Service, for its handover to a new version; its argument
      --  Library, the library's root, read-only, which zones keeps; and
      --  its results Zones and Control. Control is its Replaceable
      --  interface, which an update finds for itself, so init doesn't
      --  keep it.

      Rose.System_Calls.Initialize_Send (Params, Endpoint);
      Rose.Launch_Calls.Start;
      Rose.Launch_Calls.Send_Cap
        (Params, "Caps.Create_Endpoint", Create_Endpoint);
      Rose.Launch_Calls.Send_Cap (Params, "Caps.Cap_Set_Service", Cap_Sets);
      Rose.Launch_Calls.Send_Cap (Params, "Library", Library);
      Rose.Launch_Calls.Send_Cap (Params, "Settings", Settings);
      Rose.Launch_Calls.Send_Names (Params);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Receive_Caps (Params, 3);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.System_Calls.Delete_Cap (Library);

      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) /= Completed
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then
         return;
      end if;

      Zones := Params.Caps (0);
      Admin := Params.Caps (1);
      if Params.Caps (2) /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Delete_Cap (Params.Caps (2));
      end if;
   end Start_Zones;

   --------------------
   -- Wait_For_Enter --
   --------------------

   procedure Wait_For_Enter
     (Console : Rose.Capabilities.Capability;
      Output  : Rose.Capabilities.Capability;
      Message : String)
   is
      Terminal : Rose.Interfaces.Screens.Terminal.Client.Terminal_Client;
      Line     : String (1 .. 80);
      Last     : Natural;
   begin
      Rose.Interfaces.Screens.Terminal.Client.Open (Terminal, Console);
      Init.Calls.Send_String (Output, Message);
      Read_Line (Terminal, Line, Last);
      Forget (Terminal);
   end Wait_For_Enter;

end Init.Users;
