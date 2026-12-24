with Ada.Streams;
with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Words;
with Rose.Capabilities;
with Rose.Invocation;
with Rose.Limits;
with Rose.System_Calls.Server;
with Rose.Core.Auth_Client;
with Rose.Core.Kinds_Client;
with Rose.Core.Replaceable_Test_Client;
with Rose.Objects;
with Rose.System_Calls;
with Rose.System_Calls.Own_Bank;

with Rose.Interfaces.Users.Auth.Client;
with Rose.Interfaces.Users.Auth_Admin.Client;
with Rose.Interfaces.Storage.Bank;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Caps.Constructor.Client;
with Rose.Interfaces.Files.Directory;
with Rose.Interfaces.Files.File;
with Rose.Interfaces.Held_Call.Client;
with Rose.Interfaces.Processes.Launch;
with Rose.Interfaces.Common.Named.Client;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Caps.Releasable_Cap_Set;
with Rose.Interfaces.Caps.Releasable_Cap_Set.Client;
with Rose.Interfaces.Streams.Releasable_Reader;
with Rose.Interfaces.Streams.Releasable_Writer;
with Rose.Interfaces.Processes.Replaceable.Client;
with Rose.Interfaces.Processes.Replacement.Client;
with Rose.Interfaces.Processes.Replacer.Client;
with Rose.Interfaces.Processes.Saveable.Client;
with Rose.Interfaces.Files.Transactional_Writable_File;
with Rose.Interfaces.Users.User.Client;
with Rose.Interfaces.Files.Viewing_Kind_Registry.Client;
with Rose.Interfaces.Files.Kind_Table.Client;
with Rose.Interfaces.Files.Kinded_Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_Directory.Client;
with Rose.Interfaces.Files.Writable_File.Client;

with Tests.Files;
with Tests.Registry;
with Tests.Users;

package body Tests.Replacement is

   use type Ada.Streams.Stream_Element_Array;
   use type Rose.Capabilities.Capability;
   use type Rose.Objects.Endpoint_Id;

   type Started is
      record
         Served  : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Control : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Saver   : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
         Held    : Rose.Capabilities.Capability :=
           Rose.Capabilities.Null_Capability;
      end record;
   --  The Named, Replaceable, Saveable and Held_Call interfaces of a
   --  server.

   Null_Cap : constant Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;

   function Start
     (Name        : String;
      Previous    : Rose.Capabilities.Capability := Null_Cap;
      Saved       : Rose.Capabilities.Capability := Null_Cap;
      Target      : Rose.Capabilities.Capability := Null_Cap;
      Bank        : Rose.Capabilities.Capability := Null_Cap;
      Replacement : Rose.Capabilities.Capability := Null_Cap)
      return Started;
   --  Launch replaceable_test as a command, with Name, with Previous and
   --  Saved if they are caps, and with Target, which makes it a helper
   --  that waits on Target, and return its interfaces, or null caps if
   --  the launch or its call failed. It is launched against Bank, or the
   --  test's own bank if Bank is null. If Replacement isn't null, it is
   --  the new version of that replacement, which is told of it (Allow)
   --  before its launch call.

   function Is_Started (Server : Started) return Boolean
   is (Server.Served /= Rose.Capabilities.Null_Capability
       and then Server.Control /= Rose.Capabilities.Null_Capability
       and then Server.Saver /= Rose.Capabilities.Null_Capability
       and then Server.Held /= Rose.Capabilities.Null_Capability);

   function Wait_Until_Ready
     (Replacement : in out Rose.Interfaces.Processes.Replacement
        .Replacement_Object'Class)
      return Boolean;
   --  Ask Replacement until the old version is between calls.

   function Name_Of (Server : Started) return String;
   --  What Server's Named interface says.

   function Wait_For_Caller
     (Server : Started;
      Count  : Positive := 1)
      return Boolean;
   --  Ask Server how many calls of Wait it has deferred until it has
   --  Count of them,
   --  which gives a helper started for it time to call. False if it never
   --  has one. A helper whose call has just failed takes a while to call
   --  again, since it unwinds an exception, and it runs only when a timer
   --  interrupt takes the processor from this test and its server, which
   --  call each other in turn, so the limit is high.

   function State_Of
     (Control : Rose.Capabilities.Capability)
      return Ada.Streams.Stream_Element_Array;
   --  The whole state, through the Replaceable interface Control.

   function After_Identifiers
     (State : Ada.Streams.Stream_Element_Array)
      return Ada.Streams.Stream_Element_Array;
   --  State without its header and identifiers. Each State's reader is
   --  an object with an identifier, and a released reader's identifier is
   --  retired, not given out again (#769), so the next state has one more
   --  identifier in use, which a new version must not give out either.
   --  The rest is the server's, and doesn't change.

   -----------------------
   -- After_Identifiers --
   -----------------------

   function After_Identifiers
     (State : Ada.Streams.Stream_Element_Array)
      return Ada.Streams.Stream_Element_Array
   is
      use Ada.Streams;
      Header : constant Stream_Element_Offset := 8;
      --  Rose.Replacement's header and version.
      Count  : Stream_Element_Offset := 0;
      Start  : Stream_Element_Offset;
   begin
      if State'Length < Header + 4 then
         return State;
      end if;

      --  The number of identifiers, a Natural, little-endian, and then
      --  each identifier in four bytes (#1228).

      for I in reverse Stream_Element_Offset range 1 .. 4 loop
         Count := Count * 256
           + Stream_Element_Offset (State (State'First + Header + I - 1));
      end loop;
      Start := State'First + Header + 4 + 4 * Count;
      if Start > State'Last + 1 then
         return State;
      end if;
      return State (Start .. State'Last);
   end After_Identifiers;

   -----------------------
   -- Commit_When_Ready --
   -----------------------

   function Commit_When_Ready
     (Replacement : in out Rose.Interfaces.Processes.Replacement
        .Replacement_Object'Class)
      return Boolean
   is
   begin
      return Wait_Until_Ready (Replacement) and then Replacement.Commit;
   end Commit_When_Ready;

   -------------------
   -- Deferral_Test --
   -------------------

   function Deferral_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      function Waiting_For
        (Held  : in out Rose.Interfaces.Held_Call.Held_Call_Object'Class;
         Count : Natural)
         return Boolean;
      --  Ask Held how many calls it has deferred until it has Count of
      --  them, as Wait_For_Caller does.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      -----------------
      -- Waiting_For --
      -----------------

      function Waiting_For
        (Held  : in out Rose.Interfaces.Held_Call.Held_Call_Object'Class;
         Count : Natural)
         return Boolean
      is
      begin
         for Attempt in 1 .. 100_000 loop
            if Held.Waiting >= Count then
               return True;
            end if;
         end loop;
         return False;
      end Waiting_For;

   begin
      Ada.Text_IO.Put ("Deferral test");

      if Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no cap set server)");
         return True;
      end if;

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Server    : constant Started :=
           Start ("deferral", Bank => Test_Bank.Bank_Cap);
      begin
         if not Is_Started (Server) then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": cannot start replaceable_test");
            return False;
         end if;

         declare
            First    : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
              Rose.Interfaces.Held_Call.Client.From_Cap (Server.Held);
            Second   : Rose.Interfaces.Held_Call.Held_Call_Object'Class :=
              First.Another;
            Second_Cap : constant Rose.Capabilities.Capability :=
              Second.Held_Call_Cap;
            A_Helper : constant Started :=
              Start ("helper", Target => Server.Held,
                     Bank => Test_Bank.Bank_Cap);
            B_Helper : constant Started :=
              Start ("helper", Target => Second_Cap,
                     Bank => Test_Bank.Bank_Cap);
         begin
            Check ("a helper did not start",
                   Is_Started (A_Helper) and then Is_Started (B_Helper));

            --  Each object holds its own helper's call, and both still
            --  answer other calls meanwhile: Waiting is one of them.

            Check ("the first object's call was not deferred",
                   Waiting_For (First, 1));
            Check ("the second object's call was not deferred",
                   Waiting_For (Second, 1));
            Check ("the first object holds other calls",
                   First.Waiting = 1);
            Check ("the second object holds other calls",
                   Second.Waiting = 1);

            --  Answer them the other way round: each answer reaches only
            --  its own object's call.

            Second.Answer (2);
            declare
               Name : constant String := Name_Of (B_Helper);
            begin
               Check ("second helper " & Name, Name = "waited 2");
            end;
            Check ("answering the second object answered the first",
                   First.Waiting = 1);

            First.Answer (1);
            declare
               Name : constant String := Name_Of (A_Helper);
            begin
               Check ("first helper " & Name, Name = "waited 1");
            end;

            --  An object that is released fails the call it holds.

            declare
               C_Helper : constant Started :=
                 Start ("helper", Target => Second_Cap,
                        Bank => Test_Bank.Bank_Cap);
            begin
               Check ("the third helper did not start",
                      Is_Started (C_Helper));
               Check ("the third helper's call was not deferred",
                      Waiting_For (Second, 1));
               Second.Release;
               declare
                  Name : constant String := Name_Of (C_Helper);
               begin
                  Check ("third helper " & Name, Name = "waited error");
               end;
            end;

            Check ("the first object holds a call after the release",
                   First.Waiting = 0);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;

   exception
      when others =>
         Ada.Text_IO.Put (": raised");
         return False;
   end Deferral_Test;

   -------------
   -- Name_Of --
   -------------

   function Name_Of (Server : Started) return String is
      Named : Rose.Interfaces.Common.Named.Client.Named_Client :=
        Rose.Interfaces.Common.Named.Client.From_Cap (Server.Served);
   begin
      return Named.Name;
   exception
      when others =>
         return "(no name)";
   end Name_Of;

   ---------------------
   -- Open_Calls_Test --
   ---------------------

   function Open_Calls_Test return Boolean is
      use type Rose.Invocation.Invocation_Error;
      use type Rose.Objects.Call_Number;

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      procedure Open_Call
        (Cap    : Rose.Capabilities.Capability;
         Number : out Rose.Objects.Call_Number;
         Error  : out Rose.Invocation.Invocation_Error);
      --  Make an open call to Cap, a Wait cap.

      procedure Receive_Reply
        (Receive_Cap : Rose.Capabilities.Capability;
         Number      : out Rose.Objects.Call_Number;
         Value       : out Natural;
         Ok          : out Boolean);
      --  Receive on every endpoint, which must give a reply to an open
      --  call, without an error.

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      ---------------
      -- Open_Call --
      ---------------

      procedure Open_Call
        (Cap    : Rose.Capabilities.Capability;
         Number : out Rose.Objects.Call_Number;
         Error  : out Rose.Invocation.Invocation_Error)
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Open_Call (Params, Cap);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         Number := Rose.System_Calls.Call_Number (Params);
         Error :=
           (if Params.Control.Flags (Rose.Invocation.Error)
            then Params.Control.Error
            else Rose.Invocation.OK);
      end Open_Call;

      -------------------
      -- Receive_Reply --
      -------------------

      procedure Receive_Reply
        (Receive_Cap : Rose.Capabilities.Capability;
         Number      : out Rose.Objects.Call_Number;
         Value       : out Natural;
         Ok          : out Boolean)
      is
         Params : aliased Rose.Invocation.Invocation_Record;
      begin
         Rose.System_Calls.Initialize_Receive (Params, Receive_Cap);
         Rose.System_Calls.Receive_Words (Params, 1);
         Rose.System_Calls.Invoke_Capability (Params);
         Number := Rose.System_Calls.Call_Number (Params);
         Ok := Params.Control.Flags (Rose.Invocation.Reply)
           and then not Params.Control.Flags (Rose.Invocation.Error);
         Value :=
           (if Ok then Natural (Rose.System_Calls.Get_Word (Params, 0))
            else 0);
      end Receive_Reply;

   begin
      Ada.Text_IO.Put ("Open calls test");

      if Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no cap set server)");
         return True;
      end if;

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         A         : constant Started :=
           Start ("open-a", Bank => Test_Bank.Bank_Cap);
         B         : constant Started :=
           Start ("open-b", Bank => Test_Bank.Bank_Cap);
      begin
         if not Is_Started (A) or else not Is_Started (B) then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": cannot start replaceable_test");
            return False;
         end if;

         declare
            A_Held      : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
              Rose.Interfaces.Held_Call.Client.From_Cap (A.Held);
            B_Held      : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
              Rose.Interfaces.Held_Call.Client.From_Cap (B.Held);
            A_Wait      : constant Rose.Capabilities.Capability :=
              Rose.Interfaces.Held_Call.Client.Get_Wait_Cap (A_Held);
            B_Wait      : constant Rose.Capabilities.Capability :=
              Rose.Interfaces.Held_Call.Client.Get_Wait_Cap (B_Held);
            Receive_Cap : constant Rose.Capabilities.Capability :=
              Rose.System_Calls.Server.Create_Receive_Cap
                (Rose.System_Calls.Create_Endpoint_Capability);
            A_Number    : Rose.Objects.Call_Number;
            B_Number    : Rose.Objects.Call_Number;
            Error       : Rose.Invocation.Invocation_Error;
            Number      : Rose.Objects.Call_Number;
            Value       : Natural;
            Ok          : Boolean;
         begin

            --  Both calls return at once, although neither server has
            --  answered, and both servers hold them.

            Open_Call (A_Wait, A_Number, Error);
            Check ("the open call to A failed", Error = Rose.Invocation.OK);
            Open_Call (B_Wait, B_Number, Error);
            Check ("the open call to B failed", Error = Rose.Invocation.OK);
            Check ("both open calls have one number", A_Number /= B_Number);
            Check ("A does not hold its call", A_Held.Waiting = 1);
            Check ("B does not hold its call", B_Held.Waiting = 1);

            --  Ordinary calls work beside them. B answers first, so its
            --  reply is received first.

            B_Held.Answer (2);
            A_Held.Answer (1);

            Receive_Reply (Receive_Cap, Number, Value, Ok);
            Check ("the first receive is not a reply", Ok);
            Check ("the first reply is not B's", Number = B_Number);
            Check ("B's reply is not its answer", Value = 2);

            Receive_Reply (Receive_Cap, Number, Value, Ok);
            Check ("the second receive is not a reply", Ok);
            Check ("the second reply is not A's", Number = A_Number);
            Check ("A's reply is not its answer", Value = 1);

            --  Every slot, and then one more, which is refused.

            declare
               Numbers : array (1 .. Rose.Limits.Max_Open_Calls)
                 of Rose.Objects.Call_Number;
               Seen    : array (Numbers'Range) of Boolean :=
                 (others => False);
            begin
               for I in Numbers'Range loop
                  Open_Call (A_Wait, Numbers (I), Error);
                  Check ("an open call failed", Error = Rose.Invocation.OK);
               end loop;

               Open_Call (A_Wait, Number, Error);
               Check ("an open call over the limit was not refused",
                      Error = Rose.Invocation.Request_Would_Block);

               Check ("A does not hold every call",
                      A_Held.Waiting = Rose.Limits.Max_Open_Calls);
               A_Held.Answer (3);

               for Count in Numbers'Range loop
                  Receive_Reply (Receive_Cap, Number, Value, Ok);
                  Check ("a receive is not a reply", Ok and then Value = 3);
                  for I in Numbers'Range loop
                     if Numbers (I) = Number then
                        Check ("a reply came twice", not Seen (I));
                        Seen (I) := True;
                     end if;
                  end loop;
               end loop;

               Check ("a reply is missing", (for all S of Seen => S));
            end;

            Rose.System_Calls.Delete_Cap (Receive_Cap);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;

   exception
      when others =>
         Ada.Text_IO.Put (": exception");
         return False;
   end Open_Calls_Test;

   -----------------------
   -- Replace_Auth_Test --
   -----------------------

   function Replace_Auth_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      procedure Start_Auth
        (Endpoint : Rose.Capabilities.Capability;
         Kinds    : Rose.Capabilities.Capability;
         Auth     : out Rose.Capabilities.Capability;
         Admin    : out Rose.Capabilities.Capability;
         Control  : out Rose.Capabilities.Capability;
         Previous : Rose.Capabilities.Capability := Null_Cap);
      --  Make the launch call of the auth command whose endpoint is
      --  Endpoint, with the test's caps for its roles and Kinds, or none,
      --  taking over from Previous, if it is a cap. Raises
      --  Invocation_Error if the call fails.

      function Makes_Record_File
        (User : in out Rose.Interfaces.Users.User.User_Object'Class)
         return Boolean;
      --  User's home directory creates a record file (#1157).

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      -----------------------
      -- Makes_Record_File --
      -----------------------

      function Makes_Record_File
        (User : in out Rose.Interfaces.Users.User.User_Object'Class)
         return Boolean
      is
         Home : Rose.Interfaces.Files.Writable_Directory
           .Writable_Directory_Object'Class :=
           User.Home_Directory;
         Kinded : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
           .Kinded_Writable_Directory_Client;
      begin
         Kinded.Open (Home.Writable_Directory_Cap);
         declare
            File : Rose.Interfaces.Files.Writable_File
              .Writable_File_Object'Class :=
              Kinded.Create_File_Of_Kind
                ("scores", Tests.Registry.Records_Kind);
         begin
            return File.Writable_File_Cap /= Null_Cap;
         end;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            return False;
      end Makes_Record_File;

      ----------------
      -- Start_Auth --
      ----------------

      procedure Start_Auth
        (Endpoint : Rose.Capabilities.Capability;
         Kinds    : Rose.Capabilities.Capability;
         Auth     : out Rose.Capabilities.Capability;
         Admin    : out Rose.Capabilities.Capability;
         Control  : out Rose.Capabilities.Capability;
         Previous : Rose.Capabilities.Capability := Null_Cap)
      is
         Fresh : constant Boolean := Previous = Null_Cap;

         function Given
           (Cap : Rose.Capabilities.Capability)
            return Rose.Capabilities.Capability
         is (if Fresh then Cap else Null_Cap);
         --  A new version takes its caps from the old one (#901).

      begin
         Rose.Core.Auth_Client.Call
           (Endpoint        => Endpoint,
            Create_Endpoint => Given (Tests.Registry.Create_Endpoint),
            Find_Command    => Given (Tests.Registry.Commands),
            Cap_Set_Service => Given (Tests.Registry.Cap_Sets),
            Clock_Service   => Given (Tests.Registry.Clock),
            Kinds           => Given (Kinds),
            Auth            => Auth,
            Admin           => Admin,
            Control         => Control,
            Previous        => Previous);
      end Start_Auth;

   begin
      Ada.Text_IO.Put ("Replace auth test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  Auth, and the user's bank, home directory and user server, which
      --  auth makes in its own bank, are in a bank of the test's own,
      --  which it destroys at the end (#724). That is four processes at
      --  once with the new version. The table of kinds, and a second
      --  user, with a record file, after the handover, add four more. The
      --  install's self tests come close to the kernel's limit of 96
      --  (#913, #1437), past which a launch is refused.

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Replacer  : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
         Launcher  : Rose.Interfaces.Processes.Launch.Launch_Object'Class
           renames Tests.Registry.Launcher ("auth").all;
         Endpoint  : constant Rose.Capabilities.Capability :=
           Launcher.Launch_Command (Test_Bank.Bank_Cap);
         Kinds     : constant Rose.Capabilities.Capability :=
           Tests.Registry.Test_Kinds (Test_Bank.Bank_Cap);
         Auth_Cap  : Rose.Capabilities.Capability := Null_Cap;
         Admin_Cap : Rose.Capabilities.Capability := Null_Cap;
         Control   : Rose.Capabilities.Capability := Null_Cap;
      begin
         if Endpoint /= Null_Cap and then Kinds /= Null_Cap then
            begin
               Start_Auth (Endpoint, Kinds, Auth_Cap, Admin_Cap, Control);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;

         if Auth_Cap = Null_Cap
           or else Admin_Cap = Null_Cap
           or else Control = Null_Cap
         then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": auth did not start");
            return False;
         end if;

         declare
            Auth        : Rose.Interfaces.Users.Auth.Client.Auth_Client :=
              Rose.Interfaces.Users.Auth.Client.From_Cap (Auth_Cap);
            Admin       : Rose.Interfaces.Users.Auth_Admin.Client
              .Auth_Admin_Client :=
                Rose.Interfaces.Users.Auth_Admin.Client.From_Cap (Admin_Cap);
            User        : Rose.Interfaces.Users.User.User_Object'Class :=
              Admin.New_User ("amy", "secret");
            Session     : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
              User.New_Session;
            --  A user and a session from before the handover.
            Replacement : Rose.Interfaces.Processes.Replacement
              .Replacement_Object'Class :=
                Replacer.Replace_Process (Control);
            Committed   : Boolean := False;
         begin
            Check ("no user", User.User_Cap /= Null_Cap);
            Check ("no replacement",
                   Replacement.Replacement_Cap /= Null_Cap);

            if Replacement.Replacement_Cap /= Null_Cap then
               declare
                  Ready       : Boolean := False;
                  Sibling     : Rose.Interfaces.Storage.Bank
                    .Bank_Object'Class :=
                    Replacement.Bank;
                  New_Version : Rose.Capabilities.Capability;
                  New_Auth    : Rose.Capabilities.Capability;
                  New_Admin   : Rose.Capabilities.Capability;
                  New_Control : Rose.Capabilities.Capability;
               begin
                  for Attempt in 1 .. 100_000 loop
                     Ready := Replacement.Ready;
                     exit when Ready;
                  end loop;
                  Check ("the old version is never ready", Ready);

                  New_Version :=
                    Launcher.Launch_Command (Sibling.Bank_Cap);
                  Check ("the new version did not launch",
                         New_Version /= Null_Cap);

                  if Ready and then New_Version /= Null_Cap then
                     Replacement.Allow (New_Version);
                     begin
                        Start_Auth
                          (New_Version, Null_Cap, New_Auth, New_Admin,
                           New_Control, Previous => Control);
                        Committed := Commit_When_Ready (Replacement);
                     exception
                        when Rose.Interfaces.Objects.Invocation_Error =>
                           Check ("the new version refused", False);
                     end;
                  end if;
               end;

               Check ("the replacement did not commit", Committed);
               Replacement.Release;
            end if;

            --  Until a replacement commits or is released, the old
            --  version's calls are held, so nothing is asked of auth
            --  unless it committed.

            if Committed then

               --  The new version has the user and the password's hash,
               --  and gives the same user's server.

               declare
                  Again : Rose.Interfaces.Users.User.User_Object'Class :=
                    Auth.Login ("amy", "secret");
                  Wrong : Rose.Interfaces.Users.User.User_Object'Class :=
                    Auth.Login ("amy", "wrong");
               begin
                  Check ("the user cannot log in",
                         Again.User_Cap /= Null_Cap
                         and then Again.Name = "amy");
                  Check ("a wrong password logs in",
                         Wrong.User_Cap = Null_Cap);
               end;

               --  The name is taken, which the new version knows without
               --  launching anything.

               declare
                  Twice : Rose.Interfaces.Users.User.User_Object'Class :=
                    Admin.New_User ("amy", "other");
               begin
                  Check ("the user was made twice",
                         Twice.User_Cap = Null_Cap);
               end;

               --  The new version has the table of kinds, which the
               --  handover passed on, and gives it to a new user's home.

               declare
                  Bea : Rose.Interfaces.Users.User.User_Object'Class :=
                    Admin.New_User ("bea", "secret");
               begin
                  Check ("no second user", Bea.User_Cap /= Null_Cap);
                  if Bea.User_Cap /= Null_Cap then
                     Check ("a home makes no record file",
                            Makes_Record_File (Bea));
                  end if;
               end;

               --  The user and the session from before still work.

               declare
                  Inner : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Session.Create_Sub_Bank (0, 0);
               begin
                  Check ("the user from before is wrong",
                         User.Name = "amy");
                  Check ("the session from before is gone",
                         Inner.Bank_Cap /= Null_Cap);
                  Inner.Destroy;
               end;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("a call to auth failed", False);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;
   end Replace_Auth_Test;

   ----------------------------
   -- Replace_Directory_Test --
   ----------------------------

   function Replace_Directory_Test return Boolean is
      use type System.Storage_Elements.Storage_Count;

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      Hello : constant Ada.Streams.Stream_Element_Array (1 .. 5) :=
        (Character'Pos ('h'), Character'Pos ('e'), Character'Pos ('l'),
         Character'Pos ('l'), Character'Pos ('o'));

   begin
      Ada.Text_IO.Put ("Replace directory test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  The directory and its entries are in a bank of the test's own,
      --  which it destroys at the end (#724).

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Replacer  : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
         Endpoint  : constant Rose.Capabilities.Capability :=
           Tests.Registry.Directory_Endpoint (Test_Bank.Bank_Cap);
         Kinds     : constant Rose.Capabilities.Capability :=
           Tests.Registry.Test_Kinds (Test_Bank.Bank_Cap);
         --  The table that the directory has, which a new version takes
         --  from the old one, with the kinds of its files (ADR 0047).
         Served    : Rose.Capabilities.Capability := Null_Cap;
         Control   : Rose.Capabilities.Capability := Null_Cap;
         Top       : Rose.Interfaces.Files.Writable_Directory.Client
           .Writable_Directory_Client;
         Kinded    : Rose.Interfaces.Files.Kinded_Writable_Directory.Client
           .Kinded_Writable_Directory_Client;
      begin
         if Endpoint /= Null_Cap and then Kinds /= Null_Cap then
            begin
               Tests.Registry.Start_Directory
                 (Endpoint, Served, Control, Kinds => Kinds);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;

         if Served = Null_Cap or else Control = Null_Cap then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": the directory did not start");
            return False;
         end if;

         Top.Open (Served);
         Kinded.Open (Served);

         --  A file with contents, and an empty subdirectory. The test
         --  keeps a writable and a read-only cap to each, which the
         --  directory gave out before the handover. It uses few processes
         --  at once, since the install's self tests come close to the
         --  kernel's 64, and running out hangs the system (#915).

         declare
            File      : Rose.Interfaces.Files.Writable_File
              .Writable_File_Object'Class :=
                Kinded.Create_File_Of_Kind ("a", Tests.Registry.Test_Kind);
            Sub       : Rose.Interfaces.Files.Writable_Directory
              .Writable_Directory_Object'Class :=
                Top.Create_Directory ("sub");
            Read_File : Rose.Interfaces.Files.File.File_Object'Class :=
              Top.Get_Ordinary_File (1);
            Read_Sub  : Rose.Interfaces.Files.Directory
              .Directory_Object'Class :=
              Top.Get_Directory (2);
            Created   : constant Rose.Interfaces.Core.Units.Time :=
              Top.Created;
            Modified  : constant Rose.Interfaces.Core.Units.Time :=
              Top.Modified;
            --  The directory's times, which are part of its state (ADR
            --  0053, section 3). They are read before the replacement
            --  starts, which holds calls to the old version.
            Replacement : Rose.Interfaces.Processes.Replacement
              .Replacement_Object'Class :=
                Replacer.Replace_Process (Control);
            Committed   : Boolean := False;
         begin
            Tests.Files.Append (File, Hello);
            Check ("no subdirectory", Sub.Writable_Directory_Cap /= Null_Cap);
            Check ("no replacement",
                   Replacement.Replacement_Cap /= Null_Cap);

            if Replacement.Replacement_Cap /= Null_Cap then
               declare
                  Ready       : Boolean := False;
                  Sibling     : Rose.Interfaces.Storage.Bank
                    .Bank_Object'Class :=
                    Replacement.Bank;
                  New_Version : Rose.Capabilities.Capability;
                  New_Served  : Rose.Capabilities.Capability;
                  New_Control : Rose.Capabilities.Capability;
               begin
                  for Attempt in 1 .. 100_000 loop
                     Ready := Replacement.Ready;
                     exit when Ready;
                  end loop;
                  Check ("the old version is never ready", Ready);

                  New_Version :=
                    Tests.Registry.Directory_Endpoint (Sibling.Bank_Cap);
                  Check ("the new version did not launch",
                         New_Version /= Null_Cap);

                  if Ready and then New_Version /= Null_Cap then
                     Replacement.Allow (New_Version);
                     begin
                        Tests.Registry.Start_Directory
                          (New_Version, New_Served, New_Control,
                           Previous => Control);
                        Committed := Commit_When_Ready (Replacement);
                     exception
                        when Rose.Interfaces.Objects.Invocation_Error =>
                           Check ("the new version refused", False);
                     end;
                  end if;
               end;

               Check ("the replacement did not commit", Committed);
               Replacement.Release;
            end if;

            --  Until a replacement commits or is released, the old
            --  version's calls are held, so nothing is asked of the
            --  directory unless it committed.

            if Committed then

               --  The new version has the entries, and its caps to them
               --  work.

               Check ("the entries are not the old version's",
                      Top.Entry_Count = 2
                      and then Top.Entry_Name (1) = "a"
                      and then Top.Entry_Name (2) = "sub"
                      and then Top.Find_Entry ("sub") = 2);
               Check ("the file's size is wrong",
                      Top.Entry_Size (1) = Hello'Length);
               Check ("the file lost its kind",
                      Kinded.Entry_Kind (1) = Tests.Registry.Test_Kind);
               declare
                  use type Rose.Interfaces.Core.Units.Time;
               begin
                  Check ("the directory's times changed in the handover",
                         Top.Created = Created
                         and then Top.Modified = Modified);
               end;

               --  The new version took the table from the old one.

               declare
                  Typed : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class :=
                      Kinded.Create_File_Of_Kind
                        ("b", Tests.Registry.Test_Kind);
               begin
                  Check ("the new version has no kinds",
                         Typed.Writable_File_Cap /= Null_Cap);
               end;
               Top.Delete_File ("b");
               declare
                  Again     : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class := Top.Get_Writable_File (1);
                  Sub_Again : Rose.Interfaces.Files.Writable_Directory
                    .Writable_Directory_Object'Class :=
                      Top.Get_Writable_Directory (2);
               begin
                  Check ("the file through the directory is wrong",
                         Again.Size = Hello'Length);
                  Check ("the subdirectory through the directory is wrong",
                         Sub_Again.Entry_Count = 0);
               end;

               --  The caps from before the handover work, and so do the
               --  read-only interfaces that it hands out again.

               Check ("the read-only file from before is wrong",
                      Read_File.Size = Hello'Length);
               Check ("the read-only directory from before is wrong",
                      Read_Sub.Entry_Count = 0);
               declare
                  Read_Again : Rose.Interfaces.Files.File.File_Object'Class :=
                    Top.Get_Ordinary_File (1);
               begin
                  Check ("the read-only file is wrong",
                         Read_Again.Size = Hello'Length);
               end;

               --  Deleting an entry that the old version created destroys
               --  its bank, which the state handed over, and ends it. It
               --  is deleted first, so that the file made next doesn't
               --  need one more process.

               Top.Delete_File ("a");
               begin
                  Ada.Text_IO.Put
                    (System.Storage_Elements.Storage_Count'Image (File.Size));
                  Check ("the deleted file still answers", False);
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;

               --  Entries can still be created, renamed and deleted.

               declare
                  Made : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class := Top.Create_File ("b");
               begin
                  Check ("cannot create a file",
                         Made.Writable_File_Cap /= Null_Cap
                         and then Top.Entry_Count = 2);
                  Top.Rename ("b", "c");
                  Check ("the rename was lost", Top.Find_Entry ("c") = 2);
                  Top.Delete_File ("c");
               end;

               Top.Delete_Directory ("sub");
               Check ("the entries were not deleted",
                      Top.Entry_Count = 0);
               begin
                  Ada.Text_IO.Put
                    (Natural'Image (Read_Sub.Entry_Count));
                  Check ("the deleted directory still answers", False);
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("a call to the directory failed", False);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;
   end Replace_Directory_Test;

   -----------------------
   -- Replace_File_Test --
   -----------------------

   function Replace_File_Test return Boolean is
      use Ada.Streams;
      use System.Storage_Elements;

      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      function Bytes (Text : String) return Stream_Element_Array;

      function Read_All
        (Reader : in out Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class)
         return String;
      --  What Reader reads until it reaches the end.

      -----------
      -- Bytes --
      -----------

      function Bytes (Text : String) return Stream_Element_Array is
         Result : Stream_Element_Array (1 .. Text'Length);
      begin
         for I in Text'Range loop
            Result (Stream_Element_Offset (I - Text'First + 1)) :=
              Character'Pos (Text (I));
         end loop;
         return Result;
      end Bytes;

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      --------------
      -- Read_All --
      --------------

      function Read_All
        (Reader : in out Rose.Interfaces.Streams.Releasable_Reader
           .Releasable_Reader_Object'Class)
         return String
      is
         Buffer : Stream_Element_Array (1 .. 64);
         Last   : Stream_Element_Offset;
         Result : String (1 .. 256);
         Length : Natural := 0;
      begin
         loop
            Reader.Read (Buffer, Last);
            exit when Last < Buffer'First;
            for Item of Buffer (Buffer'First .. Last) loop
               exit when Length = Result'Last;
               Length := Length + 1;
               Result (Length) := Character'Val (Item);
            end loop;
         end loop;
         return Result (1 .. Length);
      end Read_All;

   begin
      Ada.Text_IO.Put ("Replace file test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  As in Replace_Process_Test, everything is in a bank of the
      --  test's own, which it destroys at the end (#724).

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Replacer  : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
         Endpoint  : constant Rose.Capabilities.Capability :=
           Tests.Registry.File_Endpoint (Test_Bank.Bank_Cap);
         Served    : Rose.Capabilities.Capability := Null_Cap;
         Control   : Rose.Capabilities.Capability := Null_Cap;
         File      : Rose.Interfaces.Files.Writable_File.Client
           .Writable_File_Client;
      begin
         if Endpoint /= Null_Cap then
            begin
               Tests.Registry.Start_File (Endpoint, Served, Control);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;

         if Served = Null_Cap or else Control = Null_Cap then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": the file did not start");
            return False;
         end if;

         File.Open (Served);

         declare
            First   : Rose.Interfaces.Streams.Releasable_Writer
              .Releasable_Writer_Object'Class := File.Rewrite;
            Writer  : Rose.Interfaces.Streams.Releasable_Writer
              .Releasable_Writer_Object'Class := File.Append;
            Reader  : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := File.Open_Reader;
            Start   : Stream_Element_Array (1 .. 2);
            Last    : Stream_Element_Offset;
         begin
            First.Write (Bytes ("hello"));
            First.Release;
            Reader.Read (Start, Last);
            Check ("the reader did not start", Last = Start'Last);

            --  A version, with a writer of its own, which is open across
            --  the handover too.

            declare
               Version        : Rose.Interfaces.Files
                 .Transactional_Writable_File
                 .Transactional_Writable_File_Object'Class :=
                   File.New_Version;
               Version_Writer : Rose.Interfaces.Streams.Releasable_Writer
                 .Releasable_Writer_Object'Class := Version.Append;
               Created        : constant Rose.Interfaces.Core.Units.Time :=
                 File.Created;
               Modified       : constant Rose.Interfaces.Core.Units.Time :=
                 File.Modified;
               --  The file's times, which are part of its state (ADR 0053,
               --  section 3), so the new version has them.
               Replacement    : Rose.Interfaces.Processes.Replacement
                 .Replacement_Object'Class :=
                   Replacer.Replace_Process (Control);
               Committed      : Boolean := False;
            begin
               Check ("no replacement",
                      Replacement.Replacement_Cap /= Null_Cap);

               if Replacement.Replacement_Cap /= Null_Cap then
                  declare
                     Ready       : Boolean := False;
                     Sibling     : Rose.Interfaces.Storage.Bank
                       .Bank_Object'Class :=
                       Replacement.Bank;
                     New_Version : Rose.Capabilities.Capability;
                     New_Served  : Rose.Capabilities.Capability;
                     New_Control : Rose.Capabilities.Capability;
                  begin
                     for Attempt in 1 .. 100_000 loop
                        Ready := Replacement.Ready;
                        exit when Ready;
                     end loop;
                     Check ("the old version is never ready", Ready);

                     New_Version :=
                       Tests.Registry.File_Endpoint (Sibling.Bank_Cap);
                     Check ("the new version did not launch",
                            New_Version /= Null_Cap);

                     if Ready and then New_Version /= Null_Cap then
                        Replacement.Allow (New_Version);
                        begin
                           Tests.Registry.Start_File
                             (New_Version, New_Served, New_Control,
                              Previous => Control);
                           Committed :=
                             Commit_When_Ready (Replacement);
                        exception
                           when Rose.Interfaces.Objects.Invocation_Error =>
                              Check ("the new version refused", False);
                        end;
                     end if;
                  end;

                  Check ("the replacement did not commit", Committed);
                  Replacement.Release;
               end if;

               --  Until a replacement commits or is released, the old
               --  version's calls are held, so nothing is asked of the
               --  file unless it committed.

               if Committed then
                  declare
                     use type Rose.Interfaces.Core.Units.Time;
                  begin
                     Check ("the file's times changed in the handover",
                            File.Created = Created
                            and then File.Modified = Modified);
                  end;

                  Writer.Write (Bytes (" world"));
                  Check ("the reader did not go on",
                         Read_All (Reader) = "llo world");
                  Check ("the size is wrong", File.Size = 11);

                  Version_Writer.Write (Bytes ("!"));
                  Version.Commit;
                  Check ("the version did not commit",
                         File.Size = 6);

                  declare
                     Again : Rose.Interfaces.Streams.Releasable_Reader
                       .Releasable_Reader_Object'Class := File.Open_Reader;
                  begin
                     Check ("the file is not the version's",
                            Read_All (Again) = "hello!");
                     Again.Release;
                  end;

                  Version_Writer.Release;
                  Version.Release;
                  Writer.Release;
                  Reader.Release;
               end if;
            end;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("a call to the file failed", False);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;
   end Replace_File_Test;

   ------------------------
   -- Replace_Kinds_Test --
   ------------------------

   function Replace_Kinds_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Replace kinds test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  Kinds, its new version, and a directory with a record file, in a
      --  bank of the test's own, which it destroys at the end.

      declare
         Own          : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank    : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Replacer     : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
         Launcher     : Rose.Interfaces.Processes.Launch
           .Launch_Object'Class renames
           Tests.Registry.Launcher ("kinds").all;
         Endpoint     : constant Rose.Capabilities.Capability :=
           Launcher.Launch_Command (Test_Bank.Bank_Cap);
         Registry_Cap : Rose.Capabilities.Capability := Null_Cap;
         Control      : Rose.Capabilities.Capability := Null_Cap;
      begin
         if Endpoint /= Null_Cap then
            begin
               Rose.Core.Kinds_Client.Call
                 (Endpoint        => Endpoint,
                  Create_Endpoint => Tests.Registry.Create_Endpoint,
                  Cap_Set_Service => Tests.Registry.Cap_Sets,
                  Registry        => Registry_Cap,
                  Control         => Control);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;

         if Registry_Cap = Null_Cap or else Control = Null_Cap then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": kinds did not start");
            return False;
         end if;

         declare
            Registry  : Rose.Interfaces.Files.Viewing_Kind_Registry.Client
              .Viewing_Kind_Registry_Client :=
              Rose.Interfaces.Files.Viewing_Kind_Registry.Client.From_Cap
                (Registry_Cap);
            Table_Cap : constant Rose.Capabilities.Capability :=
              Registry.Kind_Table_Cap;
            Table     : Rose.Interfaces.Files.Kind_Table.Client
              .Kind_Table_Client :=
              Rose.Interfaces.Files.Kind_Table.Client.From_Cap (Table_Cap);
            File      : Rose.Interfaces.Processes.Launch
              .Launch_Object'Class renames
              Tests.Registry.Launcher ("file").all;
            Records   : Rose.Interfaces.Processes.Launch
              .Launch_Object'Class renames
              Tests.Registry.Launcher ("records").all;
            Zip_View  : Rose.Interfaces.Processes.Launch
              .Launch_Object'Class renames
              Tests.Registry.Launcher ("zip_view").all;
            Committed : Boolean := False;
         begin
            Registry.Add_Kind (Tests.Registry.Test_Kind, File);
            Registry.Add_Kind (Tests.Registry.Records_Kind, Records);
            Registry.Add_Viewer (Tests.Registry.Zip_Kind, Zip_View);

            declare
               Replacement : Rose.Interfaces.Processes.Replacement
                 .Replacement_Object'Class :=
                   Replacer.Replace_Process (Control);
            begin
               Check ("no replacement",
                      Replacement.Replacement_Cap /= Null_Cap);

               if Replacement.Replacement_Cap /= Null_Cap then
                  declare
                     Ready        : Boolean := False;
                     Sibling      : Rose.Interfaces.Storage.Bank
                       .Bank_Object'Class :=
                       Replacement.Bank;
                     New_Version  : Rose.Capabilities.Capability;
                     New_Registry : Rose.Capabilities.Capability;
                     New_Control  : Rose.Capabilities.Capability;
                  begin
                     for Attempt in 1 .. 100_000 loop
                        Ready := Replacement.Ready;
                        exit when Ready;
                     end loop;
                     Check ("the old version is never ready", Ready);

                     New_Version :=
                       Launcher.Launch_Command (Sibling.Bank_Cap);
                     Check ("the new version did not launch",
                            New_Version /= Null_Cap);

                     if Ready and then New_Version /= Null_Cap then
                        Replacement.Allow (New_Version);
                        begin
                           Rose.Core.Kinds_Client.Call
                             (Endpoint        => New_Version,
                              Create_Endpoint => Null_Cap,
                              Cap_Set_Service => Null_Cap,
                              Registry        => New_Registry,
                              Control         => New_Control,
                              Previous        => Control);
                           Committed := Commit_When_Ready (Replacement);
                        exception
                           when Rose.Interfaces.Objects.Invocation_Error =>
                              Check ("the new version refused", False);
                        end;
                     end if;
                  end;

                  Check ("the replacement did not commit", Committed);
                  Replacement.Release;
               end if;
            end;

            --  The new version has the table, through the caps from
            --  before: it has both kinds and the viewer, refuses one of
            --  the kinds again, and a directory given the old Kind_Table
            --  cap creates a record file.

            if Committed then
               declare
                  Launch : Rose.Interfaces.Processes.Launch
                    .Launch_Object'Class :=
                    Table.Launch_For (Tests.Registry.Records_Kind);
               begin
                  Check ("the records kind is gone",
                         Launch.Launch_Cap /= Null_Cap);
               end;

               declare
                  Viewer : Rose.Interfaces.Processes.Launch
                    .Launch_Object'Class :=
                    Registry.View_For (Tests.Registry.Zip_Kind);
               begin
                  Check ("the zip viewer is gone",
                         Viewer.Launch_Cap /= Null_Cap);
               end;

               begin
                  Registry.Add_Kind (Tests.Registry.Test_Kind, File);
                  Check ("a kind was added twice", False);
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     null;
               end;

               declare
                  Top : Rose.Interfaces.Files.Kinded_Writable_Directory
                    .Client.Kinded_Writable_Directory_Client;
               begin
                  Top.Open
                    (Tests.Registry.Launch_Directory
                       (Test_Bank.Bank_Cap, Table_Cap));
                  declare
                     Made : Rose.Interfaces.Files.Writable_File
                       .Writable_File_Object'Class :=
                       Top.Create_File_Of_Kind
                         ("rows", Tests.Registry.Records_Kind);
                  begin
                     Check ("no record file",
                            Made.Writable_File_Cap /= Null_Cap
                            and then Top.Entry_Kind (1)
                              = Tests.Registry.Records_Kind);
                  end;
               end;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("a call to kinds failed", False);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;
   end Replace_Kinds_Test;

   --------------------------
   -- Replace_Process_Test --
   --------------------------

   function Replace_Process_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Replace process test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  Everything runs in a bank of the test's own, which ends every
      --  process launched in it when it is destroyed, so that the test
      --  leaves no servers behind (#724).

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         In_Bank   : constant Rose.Capabilities.Capability :=
           Test_Bank.Bank_Cap;
         Replacer  : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
      begin
         Check ("no test bank", In_Bank /= Null_Cap);

         --  A replacement that commits.

         declare
            Old_Version : constant Started :=
              Start ("gina", Bank => In_Bank);
         begin
            Check ("the old version did not start",
                   Is_Started (Old_Version));

            if Is_Started (Old_Version) then
               declare
                  Name : constant String := Name_Of (Old_Version);
               begin
                  Check ("old " & Name, Name = "gina 0");
               end;

               declare
                  Deferred    : constant Started :=
                    Start ("helper", Target => Old_Version.Held,
                           Bank => In_Bank);
                  Replacement : Rose.Interfaces.Processes.Replacement
                    .Replacement_Object'Class :=
                      Replacer.Replace_Process (Old_Version.Control);
               begin
                  Check ("the deferred call was not made",
                         Is_Started (Deferred));

                  --  The helper's call is deferred before the hold, which
                  --  lets no call reach the old version but the new
                  --  version's.

                  Check ("no replacement",
                         Replacement.Replacement_Cap /= Null_Cap);

                  if Replacement.Replacement_Cap /= Null_Cap then
                     declare
                        Held_Up : constant Started :=
                          Start ("repeat", Target => Old_Version.Held,
                                 Bank => In_Bank);
                        --  Its call, to Wait_With, is made while the old
                        --  version's calls are held, and waits. It isn't
                        --  Wait, which has room for one deferred call.
                        Ready   : constant Boolean :=
                          Wait_Until_Ready (Replacement);
                        Sibling : Rose.Interfaces.Storage.Bank
                          .Bank_Object'Class :=
                          Replacement.Bank;
                        New_Version : constant Started :=
                          Start ("ignored",
                                 Previous    => Old_Version.Control,
                                 Bank        => Sibling.Bank_Cap,
                                 Replacement =>
                                   Replacement.Replacement_Cap);
                        Committed   : Boolean;
                     begin
                        Check ("the second helper did not start",
                               Is_Started (Held_Up));
                        Check ("the old version is never ready", Ready);
                        Check ("the new version did not start",
                               Is_Started (New_Version));
                        Committed :=
                          Is_Started (New_Version)
                          and then Commit_When_Ready (Replacement);
                        Check ("the replacement did not commit", Committed);

                        --  Until a replacement commits or is released,
                        --  the old version's calls are held, and a call
                        --  to it would wait for good.

                        if not Committed then
                           Replacement.Release;
                           Test_Bank.Destroy;
                           return False;
                        end if;

                        --  The old version's caps reach the new version,
                        --  which took its name and count. The new
                        --  version's own launch-time caps reached the
                        --  process that has that object id now, the old
                        --  version, which has ended.

                        declare
                           Name : constant String := Name_Of (Old_Version);
                        begin
                           Check ("replaced " & Name, Name = "gina 1");
                        end;

                        declare
                           Name : constant String := Name_Of (New_Version);
                        begin
                           Check ("the retired one answered " & Name,
                                  Name = "(no name)");
                        end;

                        --  The new version answers both calls: the one it
                        --  took over, and the one made during the
                        --  handover, which it deferred in turn.

                        declare
                           Held : Rose.Interfaces.Held_Call.Client
                             .Held_Call_Client :=
                               Rose.Interfaces.Held_Call.Client.From_Cap
                                 (Old_Version.Held);
                        begin
                           Check ("the new version has not both calls",
                                  Wait_For_Caller (Old_Version, 2));
                           Held.Answer (11);
                        end;

                        declare
                           Name : constant String := Name_Of (Deferred);
                        begin
                           Check ("deferred " & Name, Name = "waited 11");
                        end;

                        declare
                           Name : constant String := Name_Of (Held_Up);
                        begin
                           Check ("held " & Name,
                                  Name = "waited 11 after 0 errors");
                        end;
                     end;

                     Replacement.Release;
                  end if;
               end;
            end if;
         end;

         --  A replacement that the new version refuses, by failing its
         --  launch, doesn't commit, and releasing it leaves the old
         --  version as it was, with the call that it deferred.

         declare
            Old_Version : constant Started :=
              Start ("refuse", Bank => In_Bank);
         begin
            Check ("the refused one did not start",
                   Is_Started (Old_Version));

            if Is_Started (Old_Version) then
               declare
                  Deferred    : constant Started :=
                    Start ("helper", Target => Old_Version.Held,
                           Bank => In_Bank);
                  Waited      : constant Boolean :=
                    Wait_For_Caller (Old_Version);
                  Replacement : Rose.Interfaces.Processes.Replacement
                    .Replacement_Object'Class :=
                      Replacer.Replace_Process (Old_Version.Control);
               begin
                  Check ("the third helper's call was not deferred",
                         Is_Started (Deferred) and then Waited);
                  Check ("no second replacement",
                         Replacement.Replacement_Cap /= Null_Cap);

                  if Replacement.Replacement_Cap /= Null_Cap then
                     declare
                        Ready   : constant Boolean :=
                          Wait_Until_Ready (Replacement);
                        Sibling : Rose.Interfaces.Storage.Bank
                          .Bank_Object'Class :=
                          Replacement.Bank;
                     begin
                        Check ("the refused one is never ready", Ready);
                        Check ("a version took over from refuse",
                               not Is_Started
                                 (Start ("barry",
                                         Previous    => Old_Version.Control,
                                         Bank        => Sibling.Bank_Cap,
                                         Replacement =>
                                           Replacement.Replacement_Cap)));
                        Check ("a refused replacement committed",
                               not Commit_When_Ready (Replacement));
                     end;
                     Replacement.Release;
                  end if;

                  declare
                     Name : constant String := Name_Of (Old_Version);
                  begin
                     Check ("kept " & Name, Name = "refuse 0");
                  end;

                  declare
                     Held : Rose.Interfaces.Held_Call.Client
                       .Held_Call_Client :=
                         Rose.Interfaces.Held_Call.Client.From_Cap
                           (Old_Version.Held);
                  begin
                     Check ("the old version lost its deferred call",
                            Held.Waiting = 1);
                     Held.Answer (12);
                  end;

                  declare
                     Name : constant String := Name_Of (Deferred);
                  begin
                     Check ("kept deferred " & Name, Name = "waited 12");
                  end;
               end;
            end if;
         end;

         Test_Bank.Destroy;
      end;

      return Passed;

   exception
      when others =>
         Ada.Text_IO.Put (": raised");
         return False;
   end Replace_Process_Test;

   -----------------------
   -- Replace_User_Test --
   -----------------------

   function Replace_User_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

   begin
      Ada.Text_IO.Put ("Replace user test");

      if Tests.Registry.Replacer = Null_Cap
        or else Tests.Registry.Cap_Sets = Null_Cap
      then
         Ada.Text_IO.Put (" (skipped: no Replacer)");
         return True;
      end if;

      --  The user, its home directory and its sessions are all in a bank
      --  of the test's own, which it destroys at the end (#724), as auth
      --  launches a user in the user's bank.

      declare
         Own       : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
         Test_Bank : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
           Own.Create_Sub_Bank (0, 0);
         Replacer  : Rose.Interfaces.Processes.Replacer.Client
           .Replacer_Client renames
           Tests.Registry.Replacer_Client.all;
         Launcher  : Rose.Interfaces.Processes.Launch.Launch_Object'Class
           renames Tests.Registry.Launcher ("user").all;
         Home      : Rose.Interfaces.Files.Writable_Directory.Client
           .Writable_Directory_Client;
         Endpoint  : constant Rose.Capabilities.Capability :=
           Launcher.Launch_Command (Test_Bank.Bank_Cap);
         Served    : Rose.Capabilities.Capability := Null_Cap;
         Control   : Rose.Capabilities.Capability := Null_Cap;
         User      : Rose.Interfaces.Users.User.Client.User_Client;
      begin
         Home.Open (Tests.Registry.Launch_Directory (Test_Bank.Bank_Cap));

         if Endpoint /= Null_Cap
           and then Home.Get_Interface_Cap /= Null_Cap
         then
            begin
               Tests.Users.Start_User
                 (Endpoint, "rhona", Home.Get_Interface_Cap,
                  Test_Bank.Bank_Cap, Served, Control);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  null;
            end;
         end if;

         if Served = Null_Cap or else Control = Null_Cap then
            Test_Bank.Destroy;
            Ada.Text_IO.Put (": the user did not start");
            return False;
         end if;

         User.Open (Served);

         declare
            Before      : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
              User.New_Session;
            --  A session that is open across the handover.
            Packages    : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
              User.Packages_Bank;
            --  The user's packages bank, which the new version is handed
            --  (#2076).
            Replacement : Rose.Interfaces.Processes.Replacement
              .Replacement_Object'Class :=
                Replacer.Replace_Process (Control);
            Committed   : Boolean := False;
         begin
            Check ("no replacement",
                   Replacement.Replacement_Cap /= Null_Cap);

            if Replacement.Replacement_Cap /= Null_Cap then
               declare
                  Ready       : Boolean := False;
                  Sibling     : Rose.Interfaces.Storage.Bank
                    .Bank_Object'Class :=
                    Replacement.Bank;
                  New_Version : Rose.Capabilities.Capability;
                  New_Served  : Rose.Capabilities.Capability;
                  New_Control : Rose.Capabilities.Capability;
               begin
                  for Attempt in 1 .. 100_000 loop
                     Ready := Replacement.Ready;
                     exit when Ready;
                  end loop;
                  Check ("the old version is never ready", Ready);

                  New_Version :=
                    Launcher.Launch_Command (Sibling.Bank_Cap);
                  Check ("the new version did not launch",
                         New_Version /= Null_Cap);

                  if Ready and then New_Version /= Null_Cap then
                     Replacement.Allow (New_Version);
                     begin
                        Tests.Users.Start_User
                          (New_Version, "", Null_Cap, Null_Cap,
                           New_Served, New_Control, Previous => Control);
                        Committed := Commit_When_Ready (Replacement);
                     exception
                        when Rose.Interfaces.Objects.Invocation_Error =>
                           Check ("the new version refused", False);
                     end;
                  end if;
               end;

               Check ("the replacement did not commit", Committed);
               Replacement.Release;
            end if;

            --  Until a replacement commits or is released, the old
            --  version's calls are held, so nothing is asked of the user
            --  unless it committed.

            if Committed then
               Check ("the name is not the old version's",
                      User.Name = "rhona");

               declare
                  User_Home : Rose.Interfaces.Files.Writable_Directory
                    .Writable_Directory_Object'Class :=
                      User.Home_Directory;
                  Created   : Rose.Interfaces.Files.Writable_File
                    .Writable_File_Object'Class :=
                      User_Home.Create_File ("after");
               begin
                  Check ("cannot create a file in the home directory",
                         Created.Writable_File_Cap /= Null_Cap);
                  Check ("the home directory is not the old version's",
                         Home.Find_Entry ("after") = 1);
               end;

               --  The session from before the handover is still a bank
               --  of the user's, and a new one is too.

               declare
                  After : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    User.New_Session;
                  Inner : Rose.Interfaces.Storage.Bank.Bank_Object'Class :=
                    Before.Create_Sub_Bank (0, 0);
               begin
                  Check ("no session after the handover",
                         After.Bank_Cap /= Null_Cap);
                  Check ("the session from before is gone",
                         Inner.Bank_Cap /= Null_Cap);
                  Inner.Destroy;
                  After.Destroy;
               end;

               declare
                  use type Rose.Words.Word;
                  Packages_After : Rose.Interfaces.Storage.Bank
                    .Bank_Object'Class := User.Packages_Bank;
               begin
                  Check ("the packages bank is not the old version's",
                         Packages_After.Index = Packages.Index);
               end;

               Before.Destroy;
            end if;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Check ("a call to the user failed", False);
         end;

         Test_Bank.Destroy;
      end;

      return Passed;
   end Replace_User_Test;

   ----------------------
   -- Replacement_Test --
   ----------------------

   function Replacement_Test return Boolean is
      Passed : Boolean := True;

      procedure Check (Name : String; Ok : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check (Name : String; Ok : Boolean) is
      begin
         if not Ok then
            Ada.Text_IO.Put (": " & Name);
            Passed := False;
         end if;
      end Check;

      function New_Bank return Rose.Interfaces.Storage.Bank.Bank_Object'Class;
      --  A new sub-bank of run_self_tests' own bank. Each part of the test
      --  launches in one, and destroys it when the part is done, which
      --  ends every process launched in it, so that only a few
      --  replaceable_test processes are alive at once (#941, #724).

      --------------
      -- New_Bank --
      --------------

      function New_Bank return Rose.Interfaces.Storage.Bank
        .Bank_Object'Class is
         Own : Rose.Interfaces.Storage.Bank.Client.Bank_Client renames
           Tests.Registry.Own_Bank_Client.all;
      begin
         return Own.Create_Sub_Bank (0, 0);
      end New_Bank;

   begin
      Ada.Text_IO.Put ("Replacement test");

      if Tests.Registry.Cap_Sets = Rose.Capabilities.Null_Capability then
         Ada.Text_IO.Put (" (skipped: no cap set server)");
         return True;
      end if;

      declare
         Fred_Bank   : Rose.Interfaces.Storage.Bank
           .Bank_Object'Class := New_Bank;
         Old_Version : constant Started :=
           Start ("fred", Bank => Fred_Bank.Bank_Cap);
      begin
         if not Is_Started (Old_Version) then
            Fred_Bank.Destroy;
            Ada.Text_IO.Put (": cannot start replaceable_test");
            return False;
         end if;

         declare
            Name : constant String := Name_Of (Old_Version);
         begin
            Check ("name " & Name, Name = "fred 0");
         end;

         --  A helper waits on the old version, which defers its call, so
         --  that the old version owes a reply when it is replaced (#879).

         declare
            Helper_Bank : Rose.Interfaces.Storage.Bank
              .Bank_Object'Class := New_Bank;
            Helper      : constant Started :=
              Start ("helper",
                     Target => Old_Version.Held,
                     Bank   => Helper_Bank.Bank_Cap);
         begin
            Check ("the helper did not start", Is_Started (Helper));
            Check ("the helper's call was not deferred",
                   Wait_For_Caller (Old_Version));

            --  Reading the state twice gives the same state, and doesn't
            --  change what the server serves.

            declare
               First  : constant Ada.Streams.Stream_Element_Array :=
                 State_Of (Old_Version.Control);
               Second : constant Ada.Streams.Stream_Element_Array :=
                 State_Of (Old_Version.Control);
            begin
               Check ("no state", First'Length > 8);
               Check ("state changed",
                      After_Identifiers (First) = After_Identifiers (Second));
            end;

            declare
               Name : constant String := Name_Of (Old_Version);
            begin
               Check ("then " & Name, Name = "fred 1");
            end;

            --  The caps are the one it holds, the cap set server's
            --  Constructor, which works, and then its command's other cap
            --  argument, Create_Endpoint, which a new version can take
            --  (#901), and not the reply cap of the deferred call.
            --  Releasing them leaves the call deferred.

            declare
               Old : Rose.Interfaces.Processes.Replaceable.Client
                 .Replaceable_Client :=
                 Rose.Interfaces.Processes.Replaceable.Client.From_Cap
                   (Old_Version.Control);
               Set : Rose.Interfaces.Caps.Releasable_Cap_Set
                 .Releasable_Cap_Set_Object'Class := Old.Caps;
            begin
               Check ("the caps are not two caps", Set.Length = 2);
               if Set.Length = 2 then
                  declare
                     Service : Rose.Interfaces.Caps.Constructor.Client
                       .Constructor_Client :=
                         Rose.Interfaces.Caps.Constructor.Client.From_Cap
                           (Set.Get_Cap (1));
                     Made    : Rose.Interfaces.Caps.Releasable_Cap_Set.Client
                       .Releasable_Cap_Set_Client :=
                         Rose.Interfaces.Caps.Releasable_Cap_Set.Client
                           .From_Cap
                           (Service.Create);
                  begin
                     Check ("the cap-set-service cap does not work",
                            Made.Length = 0);
                     Made.Release;
                  end;
               end if;
               Set.Release;
            end;

            Check ("releasing the caps ended the deferred call",
                   Wait_For_Caller (Old_Version));

            --  A second one takes over from the first, and starts from
            --  its name and count, not from the name that it is given. It
            --  answers the call that the first one deferred.

            declare
               New_Version : constant Started :=
                 Start ("anne",
                        Previous => Old_Version.Control,
                        Bank     => Fred_Bank.Bank_Cap);
            begin
               Check ("the new version did not start",
                      Is_Started (New_Version));

               if Is_Started (New_Version) then
                  declare
                     Name : constant String := Name_Of (New_Version);
                  begin
                     Check ("new " & Name, Name = "fred 2");
                  end;

                  declare
                     Held : Rose.Interfaces.Held_Call.Client
                       .Held_Call_Client :=
                         Rose.Interfaces.Held_Call.Client.From_Cap
                           (New_Version.Held);
                  begin
                     Check ("the new version has not the deferred call",
                            Held.Waiting = 1);
                     Held.Answer (7);
                  end;

                  declare
                     Name : constant String := Name_Of (Helper);
                  begin
                     Check ("the helper " & Name, Name = "waited 7");
                  end;
               end if;
            end;

            Helper_Bank.Destroy;
         end;

         declare
            Name : constant String := Name_Of (Old_Version);
         begin
            Check ("old " & Name, Name = "fred 2");
         end;

         --  A third one restores the first's saved state, which it gets
         --  through the Saveable interface. It starts from the first's
         --  name and count, takes its cap from its own argument, as the
         --  state carries none, and is a new instance: the first goes on
         --  as it was (ADR 0032, section 10, #881).

         declare
            Saveable : Rose.Interfaces.Processes.Saveable.Client
              .Saveable_Client :=
              Rose.Interfaces.Processes.Saveable.Client.From_Cap (Old_Version
                .Saver);
            Saved    : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := Saveable.State;
            Restore_Bank : Rose.Interfaces.Storage.Bank
              .Bank_Object'Class := New_Bank;
            Restored     : constant Started :=
              Start ("anne",
                     Saved => Saved.Reader_Cap,
                     Bank  => Restore_Bank.Bank_Cap);
         begin
            Saved.Release;
            Check ("the restored one did not start", Is_Started (Restored));

            if Is_Started (Restored) then
               declare
                  Name : constant String := Name_Of (Restored);
               begin
                  Check ("restored " & Name, Name = "fred 3");
               end;

               declare
                  Copy : Rose.Interfaces.Processes.Replaceable.Client
                    .Replaceable_Client :=
                      Rose.Interfaces.Processes.Replaceable.Client.From_Cap
                        (Restored.Control);
                  Set  : Rose.Interfaces.Caps.Releasable_Cap_Set
                    .Releasable_Cap_Set_Object'Class := Copy.Caps;
               begin
                  Check ("the restored one doesn't have its two caps",
                         Set.Length = 2);
                  Set.Release;
               end;
            end if;

            Restore_Bank.Destroy;
         end;

         declare
            Name : constant String := Name_Of (Old_Version);
         begin
            Check ("first after restore " & Name, Name = "fred 3");
         end;

         --  Both a version to take over and a saved state fail the
         --  launch, and so does a stream that isn't a state: here, a state
         --  without its first word.

         declare
            Saveable : Rose.Interfaces.Processes.Saveable.Client
              .Saveable_Client :=
              Rose.Interfaces.Processes.Saveable.Client.From_Cap (Old_Version
                .Saver);
            Saved     : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := Saveable.State;
            Both_Bank : Rose.Interfaces.Storage.Bank
              .Bank_Object'Class := New_Bank;
         begin
            Check ("both a version and a state started",
                   not Is_Started
                     (Start ("both",
                             Previous => Old_Version.Control,
                             Saved    => Saved.Reader_Cap,
                             Bank     => Both_Bank.Bank_Cap)));
            Saved.Release;
            Both_Bank.Destroy;
         end;

         declare
            Saveable : Rose.Interfaces.Processes.Saveable.Client
              .Saveable_Client :=
              Rose.Interfaces.Processes.Saveable.Client.From_Cap (Old_Version
                .Saver);
            Saved    : Rose.Interfaces.Streams.Releasable_Reader
              .Releasable_Reader_Object'Class := Saveable.State;
            Skipped  : Ada.Streams.Stream_Element_Array (1 .. 4);
            Last     : Ada.Streams.Stream_Element_Offset;
            Bad_Bank : Rose.Interfaces.Storage.Bank
              .Bank_Object'Class := New_Bank;
         begin
            Saved.Read (Skipped, Last);
            Check ("a bad state started",
                   not Is_Started
                     (Start ("bad",
                             Saved => Saved.Reader_Cap,
                             Bank  => Bad_Bank.Bank_Cap)));
            Saved.Release;
            Bad_Bank.Destroy;
         end;

         --  Releasing a set that holds a reply cap fails the call, rather
         --  than leaving its caller blocked for good, and frees the slot
         --  where the server has the caller's buffer. The helper's calls
         --  send a buffer, and there are more rounds than a server has
         --  slots (8), so a slot that isn't freed stops the kernel. The
         --  reply caps are given out once.

         declare
            Rounds      : constant := 10;
            Repeat_Bank : Rose.Interfaces.Storage.Bank
              .Bank_Object'Class := New_Bank;
            Helper      : constant Started :=
              Start ("repeat",
                     Target => Old_Version.Held,
                     Bank   => Repeat_Bank.Bank_Cap);
            Old    : Rose.Interfaces.Processes.Replaceable.Client
              .Replaceable_Client :=
              Rose.Interfaces.Processes.Replaceable.Client.From_Cap
                (Old_Version.Control);
         begin
            Check ("the second helper did not start", Is_Started (Helper));

            for Round in 1 .. Rounds loop
               if not Wait_For_Caller (Old_Version) then
                  Check ("round" & Natural'Image (Round) & " not deferred",
                         False);
                  exit;
               end if;

               declare
                  Replies : Rose.Interfaces.Caps.Releasable_Cap_Set
                    .Releasable_Cap_Set_Object'Class := Old.Replies;
               begin
                  if Round = 1 then
                     Check ("the replies are not one cap",
                            Replies.Length = 1);

                     declare
                        Twice : Boolean;
                     begin
                        begin
                           declare
                              Second : Rose.Interfaces.Caps.Releasable_Cap_Set
                                .Releasable_Cap_Set_Object'Class :=
                                  Old.Replies;
                           begin
                              Second.Release;
                           end;
                           Twice := True;
                        exception
                           when others =>
                              Twice := False;
                        end;
                        Check ("the replies were given out twice",
                               not Twice);
                     end;
                  end if;

                  Replies.Release;
               end;
            end loop;

            if Wait_For_Caller (Old_Version) then
               declare
                  Held : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
                    Rose.Interfaces.Held_Call.Client.From_Cap
                      (Old_Version.Held);
               begin
                  Held.Answer (5);
               end;
            end if;

            declare
               Name : constant String := Name_Of (Helper);
            begin
               Check ("helper 2: " & Name,
                      Name = "waited 5 after 10 errors");
            end;

            Repeat_Bank.Destroy;
         end;

         Fred_Bank.Destroy;
      end;

      --  A version that refuses to take over leaves the old one to answer
      --  the call that it deferred.

      declare
         Refuse_Bank : Rose.Interfaces.Storage.Bank
           .Bank_Object'Class := New_Bank;
         Refused     : constant Started :=
           Start ("refuse", Bank => Refuse_Bank.Bank_Cap);
      begin
         Check ("the refused version's old version did not start",
                Is_Started (Refused));

         if Is_Started (Refused) then
            declare
               Helper : constant Started :=
                 Start ("helper",
                        Target => Refused.Held,
                        Bank   => Refuse_Bank.Bank_Cap);
            begin
               Check ("the third helper did not start", Is_Started (Helper));
               Check ("the third helper's call was not deferred",
                      Wait_For_Caller (Refused));

               Check ("a version took over from refuse",
                      not Is_Started
                        (Start ("barry",
                                Previous => Refused.Control,
                                Bank     => Refuse_Bank.Bank_Cap)));

               declare
                  Held : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
                    Rose.Interfaces.Held_Call.Client.From_Cap (Refused.Held);
               begin
                  Check ("the old version lost the deferred call",
                         Held.Waiting = 1);
                  Held.Answer (9);
               end;

               declare
                  Name : constant String := Name_Of (Helper);
               begin
                  Check ("the third helper " & Name, Name = "waited 9");
               end;
            end;
         end if;

         Refuse_Bank.Destroy;
      end;

      return Passed;

   exception
      when others =>
         Ada.Text_IO.Put (": raised");
         return False;
   end Replacement_Test;

   -----------
   -- Start --
   -----------

   function Start
     (Name        : String;
      Previous    : Rose.Capabilities.Capability := Null_Cap;
      Saved       : Rose.Capabilities.Capability := Null_Cap;
      Target      : Rose.Capabilities.Capability := Null_Cap;
      Bank        : Rose.Capabilities.Capability := Null_Cap;
      Replacement : Rose.Capabilities.Capability := Null_Cap)
      return Started
   is
      Launcher : Rose.Interfaces.Processes.Launch.Launch_Object'Class renames
        Tests.Registry.Launcher ("replaceable_test").all;
      Endpoint : constant Rose.Capabilities.Capability :=
        Launcher.Launch_Command
          ((if Bank /= Null_Cap then Bank
            else Rose.System_Calls.Own_Bank.Cap));
      Result   : Started;
   begin
      if Endpoint = Rose.Capabilities.Null_Capability then
         return (others => <>);
      end if;

      if Replacement /= Null_Cap then
         declare
            R : Rose.Interfaces.Processes.Replacement.Client
              .Replacement_Client :=
              Rose.Interfaces.Processes.Replacement.Client
                .From_Cap (Replacement);
         begin
            R.Allow (Endpoint);
         end;
      end if;

      --  The launch call, which names what it sends (ADR 0052): the
      --  create endpoint cap, the cap set server's Constructor, the
      --  target, which is null unless it is a helper, the version to take
      --  over from and the saved state, each if there is one, and the
      --  name.

      Rose.Core.Replaceable_Test_Client.Call
        (Endpoint        => Endpoint,
         Create_Endpoint => Tests.Registry.Create_Endpoint,
         Cap_Set_Service => Tests.Registry.Cap_Sets,
         Name            => Name,
         Target          => Target,
         Served          => Result.Served,
         Control         => Result.Control,
         Saver           => Result.Saver,
         Held            => Result.Held,
         Previous        => Previous,
         Saved           => Saved);
      return Result;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return (others => <>);
   end Start;

   --------------
   -- State_Of --
   --------------

   function State_Of
     (Control : Rose.Capabilities.Capability)
      return Ada.Streams.Stream_Element_Array
   is
      use Ada.Streams;
      Old    : Rose.Interfaces.Processes.Replaceable.Client
        .Replaceable_Client :=
        Rose.Interfaces.Processes.Replaceable.Client.From_Cap (Control);
      Reader : Rose.Interfaces.Streams.Releasable_Reader
        .Releasable_Reader_Object'Class := Old.State;
      Data   : Stream_Element_Array (1 .. 4096);
      Length : Stream_Element_Offset := 0;
      Last   : Stream_Element_Offset;
   begin
      while Length < Data'Last loop
         Reader.Read (Data (Length + 1 .. Data'Last), Last);
         exit when Last <= Length;
         Length := Last;
      end loop;
      Reader.Release;
      return Data (1 .. Length);
   end State_Of;

   ---------------------
   -- Wait_For_Caller --
   ---------------------

   function Wait_For_Caller
     (Server : Started;
      Count  : Positive := 1)
      return Boolean
   is
      Held : Rose.Interfaces.Held_Call.Client.Held_Call_Client :=
        Rose.Interfaces.Held_Call.Client.From_Cap (Server.Held);
   begin
      for Attempt in 1 .. 100_000 loop
         if Held.Waiting >= Count then
            return True;
         end if;
      end loop;
      return False;
   end Wait_For_Caller;

   ----------------------
   -- Wait_Until_Ready --
   ----------------------

   function Wait_Until_Ready
     (Replacement : in out Rose.Interfaces.Processes.Replacement
        .Replacement_Object'Class)
      return Boolean
   is
   begin
      for Attempt in 1 .. 100_000 loop
         if Replacement.Ready then
            return True;
         end if;
      end loop;
      return False;
   end Wait_Until_Ready;

end Tests.Replacement;
