with Ada.Command_Line;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Rose.Keys;
with Rose.Words;                 use Rose.Words;

with Trellis_Layout;
with Trellis_Scripts;            use Trellis_Scripts;
with Trellis_Workspaces;         use Trellis_Workspaces;

procedure Test_Trellis_Scripts is

   --  The tests of trellis's scripts (#1475, ADR 0065), run on the host
   --  with Leander built for it: the installed scripts, layouts that
   --  loop or fail, scripts that fail to load, and onKey. Each check is
   --  reported, and the exit status is 1 if any failed.
   --
   --     test_trellis_scripts SHARE
   --
   --  SHARE is the directory of Leander's library with its images, which
   --  the build makes in build/leander-images: "make test-trellis-host"
   --  at the top builds and runs this test.

   use Ada.Strings.Unbounded;
   use type Trellis_Layout.Rectangle;

   LF : constant Character := ASCII.LF;

   Settings : constant String := "../../../../display/settings/";
   --  The installed settings, from the tests' directory.

   Area : constant Trellis_Workspaces.Rectangle := (0, 0, 1024, 768);

   Chord : constant Word_32 :=
     Word_32 (Rose.Keys.Control) + Word_32 (Rose.Keys.Alt);
   Shift : constant Word_32 := Word_32 (Rose.Keys.Shift);
   Down : constant Word_32 := Word_32 (Rose.Keys.Down);
   Up : constant Word_32 := Word_32 (Rose.Keys.Up);

   Header : constant String :=
              "import Trellis" & LF
              & "import qualified Trellis.Host as Host" & LF & LF;
   --  What a script imports, after its module line.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   Reports      : Natural := 0;
   Last_Report  : Unbounded_String;
   All_Reports  : Unbounded_String;

   Share : Unbounded_String;

   procedure Check (Name : String; Ok : Boolean);

   procedure Collect (Message : String);
   --  The report handler: counts what trellis reports, and keeps it.

   function Contains (Text, Part : String) return Boolean
   is (Ada.Strings.Fixed.Index (Text, Part) > 0);

   function Display_Of
     (Windows : Window_Count;
      Layout  : String := "tall")
      return Display;
   --  A display with Windows windows on the shown workspace, the last
   --  focused, with Layout.

   function Exporting
     (Module : String;
      Export : String;
      Body_Text : String)
      return String;
   --  A layout script: the module Module, with Body_Text, which defines
   --  the layout f, exported as Export.

   procedure Load_Installed (Loaded : out Boolean);
   --  Load the installed scripts in the order trellis does: the library,
   --  the layouts by name, then the keys.

   procedure Load_Texts
     (First  : String;
      Second : String;
      Loaded : out Boolean);
   --  Load the script First, and then Second if it isn't empty.

   procedure Load_Text (Text : String; Loaded : out Boolean);

   procedure Load_With_User
     (User_Layout : String;
      User_Keys   : String;
      Loaded      : out Boolean);
   --  Load the installed scripts as Load_Installed does, with a user's
   --  own leaves in front of them, as trellis reads them through the
   --  overrides (ADR 0068, section 3): User_Layout, if it isn't empty,
   --  as scripts/layouts/mine, among the installed layouts by name, and
   --  User_Keys, if it isn't empty, in place of the installed keys.

   function Read_File (Path : String) return String;

   procedure Test_Failed_Loads;
   procedure Test_Fixed_Chords;
   --  The chords no script binds (ADR 0068, section 5) act with a keys
   --  that passes every key, with one that fails, and never call onKey.
   procedure Test_Installed_Keys;
   procedure Test_Installed_Layouts;
   procedure Test_Long_Names;
   procedure Test_Looping;
   procedure Test_No_Machine;
   procedure Test_On_Key_Failures;
   procedure Test_Reload;
   procedure Test_User_Scripts;
   --  A user's own layout and keys over the installed scripts, a user's
   --  keys that fail and the installed scripts loaded alone after them,
   --  and a workspace whose layout is gone (ADR 0068, sections 3, 6).

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   -------------
   -- Collect --
   -------------

   procedure Collect (Message : String) is
   begin
      Reports := Reports + 1;
      Last_Report := To_Unbounded_String (Message);
      Append (All_Reports, Message & LF);
      Ada.Text_IO.Put_Line ("      report: " & Message);
   end Collect;

   ----------------
   -- Display_Of --
   ----------------

   function Display_Of
     (Windows : Window_Count;
      Layout  : String := "tall")
      return Display
   is
      D : Display;
   begin
      for W in 1 .. Windows loop
         Add (D, W);
      end loop;
      Apply (D, (Kind => Set_Layout, Layout => To_Name (Layout),
                 others => <>),
             (To_Name (Layout), To_Name ("full")));
      return D;
   end Display_Of;

   ---------------
   -- Exporting --
   ---------------

   function Exporting
     (Module : String;
      Export : String;
      Body_Text : String)
      return String
   is
   begin
      return "module " & Module & " where" & LF & LF & Header
        & Body_Text & LF
        & "hostF :: Host.Layout" & LF
        & "hostF = layout f" & LF
        & "foreign export skit """ & Export & """ hostF :: Host.Layout"
        & LF;
   end Exporting;

   --------------------
   -- Load_Installed --
   --------------------

   procedure Load_Installed (Loaded : out Boolean) is
      D : constant Display := Display_Of (0);
   begin
      Start_Load (D, Library_Path => To_String (Share));
      Load_Script ("scripts/library/layouts",
                   Read_File (Settings & "scripts/library/layouts"));
      for Name of Name_Array'(To_Name ("full"), To_Name ("grid"),
                              To_Name ("tall"), To_Name ("wide"))
      loop
         Load_Script ("scripts/layouts/" & Image (Name),
                      Read_File (Settings & "scripts/layouts/"
                                 & Image (Name)));
      end loop;
      Load_Script ("scripts/keys", Read_File (Settings & "scripts/keys"));
      Finish_Load (D, Area, Loaded);
   end Load_Installed;

   ---------------
   -- Load_Text --
   ---------------

   procedure Load_Text (Text : String; Loaded : out Boolean) is
   begin
      Load_Texts (Text, "", Loaded);
   end Load_Text;

   ----------------
   -- Load_Texts --
   ----------------

   procedure Load_Texts
     (First  : String;
      Second : String;
      Loaded : out Boolean)
   is
      D : constant Display := Display_Of (0);
   begin
      Start_Load (D, Library_Path => To_String (Share));
      Load_Script ("test/first", First);
      if Second /= "" then
         Load_Script ("test/second", Second);
      end if;
      Finish_Load (D, Area, Loaded);
   end Load_Texts;

   --------------------
   -- Load_With_User --
   --------------------

   procedure Load_With_User
     (User_Layout : String;
      User_Keys   : String;
      Loaded      : out Boolean)
   is
      D : constant Display := Display_Of (0);
   begin
      Start_Load (D, Library_Path => To_String (Share));
      Load_Script ("scripts/library/layouts",
                   Read_File (Settings & "scripts/library/layouts"));
      for Name of Name_Array'(To_Name ("full"), To_Name ("grid"),
                              To_Name ("mine"), To_Name ("tall"),
                              To_Name ("wide"))
      loop
         if Image (Name) /= "mine" then
            Load_Script ("scripts/layouts/" & Image (Name),
                         Read_File (Settings & "scripts/layouts/"
                                    & Image (Name)));
         elsif User_Layout /= "" then
            Load_Script ("scripts/layouts/mine", User_Layout);
         end if;
      end loop;
      if User_Keys /= "" then
         Load_Script ("scripts/keys", User_Keys);
      else
         Load_Script ("scripts/keys",
                      Read_File (Settings & "scripts/keys"));
      end if;
      Finish_Load (D, Area, Loaded);
   end Load_With_User;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Path : String) return String is
      File : Ada.Text_IO.File_Type;
      Text : Unbounded_String;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         Append (Text, Ada.Text_IO.Get_Line (File) & LF);
      end loop;
      Ada.Text_IO.Close (File);
      return To_String (Text);
   end Read_File;

   -----------------------
   -- Test_Failed_Loads --
   -----------------------

   procedure Test_Failed_Loads is
      Loaded : Boolean;
      Kept   : constant String :=
                 Exporting ("Kept", "kept",
                            "f :: Layout" & LF
                            & "f _ x y w h n = if n == 0 then []"
                            & " else [(1, x, y, w, h)]" & LF);
   begin
      Set_Layout_Names ("kept full");
      Load_Text (Kept, Loaded);
      Check ("a script with a layout loads", Loaded);

      Reports := 0;
      Load_Text ("module Other where" & LF & Header
                 & "other :: Int" & LF
                 & "other = noSuchFunction 1" & LF,
                 Loaded);
      Check ("a script with an undefined name doesn't load",
             not Loaded and then Reports > 1);
      Check ("and the error names the script and its line",
             Contains (To_String (All_Reports), "test/first:6:"));
      Check ("and the handle loaded before stays",
             Is_Loaded and then Layouts'Length = 2
             and then Image (Layouts (1)) = "kept");

      Load_Text ("module Typed where" & LF & Header
                 & "typed :: Int" & LF & "typed = ""text""" & LF,
                 Loaded);
      Check ("a script with a type error doesn't load", not Loaded);

      Load_Text ("typed = 1" & LF, Loaded);
      Check ("a script with no module header doesn't load", not Loaded);

      Load_Texts (Kept, Kept, Loaded);
      Check ("two scripts that are the same module don't load",
             not Loaded);

      Load_Text ("module Trellis.Scripts where" & LF, Loaded);
      Check ("a script can't be trellis's own module", not Loaded);

      Reports := 0;
      Load_Text ("module Wrong where" & LF & Header
                 & "wrong :: Int -> Int" & LF & "wrong n = n" & LF
                 & "foreign export skit ""kept"" wrong :: Int -> Int" & LF,
                 Loaded);
      Check ("a layout of the setting exported with the wrong type"
             & " fails the load",
             not Loaded
             and then Contains (To_String (All_Reports), "not of type"));

      Load_Text ("module Wrong where" & LF & Header
                 & "wrong :: Int -> Int" & LF & "wrong n = n" & LF
                 & "foreign export skit ""onKey"" wrong :: Int -> Int" & LF,
                 Loaded);
      Check ("onKey exported with the wrong type fails the load",
             not Loaded);

      Fail_Load ("test: a script that couldn't be read");
      Finish_Load (Display_Of (0), Area, Loaded);
      Check ("Fail_Load without a load started fails it", not Loaded);

      Check ("the handle loaded before still stays",
             Is_Loaded and then Image (Layouts (1)) = "kept");
   end Test_Failed_Loads;

   -----------------------
   -- Test_Fixed_Chords --
   -----------------------

   procedure Test_Fixed_Chords is
      D      : constant Display := Display_Of (2);
      Loaded : Boolean;
      Result : Key_Result;

      function Gives (Kind : Action_Kind) return Boolean
      is (Result.Count = 1 and then Result.Actions (1).Kind = Kind
          and then not Result.Pass);

      procedure Check_Fixed (Name : String);
      --  Check the three chords, and that nothing was reported.

      -----------------
      -- Check_Fixed --
      -----------------

      procedure Check_Fixed (Name : String) is
      begin
         Reports := 0;
         On_Key (D, Character'Pos ('q'), Chord, Result);
         Check (Name & ": Ctrl+Alt+Q reloads", Gives (Reload));
         On_Key (D, Character'Pos ('Q'), Chord + Shift, Result);
         Check (Name & ": Shift+Ctrl+Alt+Q signs out", Gives (Sign_Out));
         On_Key (D, 17, Chord + Shift, Result);
         Check (Name & ": Shift+Ctrl+Alt+Q, as its control code, signs out",
                Gives (Sign_Out));
         On_Key (D, 4, Chord, Result);
         Check (Name & ": Ctrl+Alt+D, as its control code, is text mode",
                Gives (Text_Mode));
         Check (Name & ": onKey isn't called for them", Reports = 0);
      end Check_Fixed;

   begin
      Load_Text
        ("module PassKeys where" & LF & Header
         & "onKey :: Env -> Int -> Int -> [Action]" & LF
         & "onKey env key mods = [Pass]" & LF
         & "hostKeys :: Host.OnKey" & LF
         & "hostKeys = keys onKey" & LF
         & "foreign export skit ""onKey"" hostKeys :: Host.OnKey" & LF,
         Loaded);
      Check ("a keys that passes every key loads", Loaded);
      On_Key (D, Down, Chord, Result);
      Check ("it passes Ctrl+Alt+Down",
             Result.Count = 0 and then Result.Pass);
      Check_Fixed ("passing keys");

      Load_Text
        ("module FailKeys where" & LF & Header
         & "onKey :: Env -> Int -> Int -> [Action]" & LF
         & "onKey env key mods = error ""no keys""" & LF
         & "hostKeys :: Host.OnKey" & LF
         & "hostKeys = keys onKey" & LF
         & "foreign export skit ""onKey"" hostKeys :: Host.OnKey" & LF,
         Loaded);
      Check ("a keys that fails loads", Loaded);
      Reports := 0;
      On_Key (D, Down, Chord, Result);
      Check ("it fails for Ctrl+Alt+Down",
             Result.Count = 0 and then not Result.Pass and then Reports > 0);
      Check_Fixed ("failing keys");
   end Test_Fixed_Chords;

   -------------------------
   -- Test_Installed_Keys --
   -------------------------

   procedure Test_Installed_Keys is
      D      : constant Display := Display_Of (3);
      Result : Key_Result;

      function Gives
        (Kind      : Action_Kind;
         Workspace : Workspace_Number := 1)
         return Boolean
      is (Result.Count = 1 and then not Result.Pass
          and then Result.Actions (1).Kind = Kind
          and then Result.Actions (1).Workspace = Workspace);

   begin
      On_Key (D, Down, Chord, Result);
      Check ("keys: Ctrl+Alt+Down focuses the next window",
             Gives (Focus_Next));
      On_Key (D, Up, Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Up swaps with the previous",
             Gives (Swap_Previous));
      On_Key (D, 13, Chord, Result);
      Check ("keys: Ctrl+Alt+Return asks for a terminal",
             Gives (New_Terminal));
      On_Key (D, 13, Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Return swaps with the master",
             Gives (Swap_Master));
      On_Key (D, Character'Pos (' '), Chord, Result);
      Check ("keys: Ctrl+Alt+Space is the next layout",
             Gives (Next_Layout));
      On_Key (D, Character'Pos ('3'), Chord, Result);
      Check ("keys: Ctrl+Alt+3 views workspace 3", Gives (View, 3));
      On_Key (D, Character'Pos ('#'), Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+3 moves to workspace 3",
             Gives (Shift_To, 3));
      On_Key (D, 23, Chord, Result);
      Check ("keys: Ctrl+Alt+W, as its control code, closes",
             Gives (Close));
      On_Key (D, Character'Pos ('q'), Chord, Result);
      Check ("keys: Ctrl+Alt+Q reloads", Gives (Reload));
      On_Key (D, Character'Pos ('Q'), Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Q signs out", Gives (Sign_Out));
      On_Key (D, 17, Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Q, as its control code, signs out",
             Gives (Sign_Out));
      On_Key (D, 4, Chord, Result);
      Check ("keys: Ctrl+Alt+D, as its control code, is text mode",
             Gives (Text_Mode));

      On_Key (D, Character'Pos (']'), Chord, Result);
      Check ("keys: Ctrl+Alt+] sets the ratio to 55",
             Gives (Set_Parameter)
             and then Image (Result.Actions (1).Key) = "ratio"
             and then Result.Actions (1).Value = 55);

      declare
         Narrow : Display := D;
      begin
         Apply (Narrow, (Kind => Set_Parameter, Key => Ratio, Value => 12,
                         others => <>),
                Built_In_Layouts);
         On_Key (Narrow, Character'Pos ('['), Chord, Result);
         Check ("keys: Ctrl+Alt+[ at a ratio of 12 sets it to 10",
                Gives (Set_Parameter)
                and then Result.Actions (1).Value = 10);
      end;

      On_Key (D, Character'Pos ('x'), Chord, Result);
      Check ("keys: Ctrl+Alt+X passes", Result.Pass
             and then Result.Count = 0);
      On_Key (D, Character'Pos ('a'), 0, Result);
      Check ("keys: a key without the chord passes",
             Result.Pass and then Result.Count = 0);
   end Test_Installed_Keys;

   ----------------------------
   -- Test_Installed_Layouts --
   ----------------------------

   procedure Test_Installed_Layouts is
      Names : constant Name_Array := Layouts;

      Tested_Windows : constant := 8;
      --  The layouts are checked for 1 to this many windows. Trellis
      --  takes up to Trellis_Layout.Max_Windows, but past about 20 the
      --  windows of tall and wide can't all be Min_Size, and a layout
      --  that can't place them falls back to full (checked below).
   begin
      Check ("the layouts are tall, wide, full and grid",
             Names'Length = 4
             and then Image (Names (1)) = "tall"
             and then Image (Names (2)) = "wide"
             and then Image (Names (3)) = "full"
             and then Image (Names (4)) = "grid");

      for Layout of Names loop
         for Windows in 1 .. Tested_Windows loop
            declare
               D      : constant Display :=
                          Display_Of (Windows, Image (Layout));
               Result : Places;
            begin
               Reports := 0;
               Lay_Out (D, Shown (D), Area, Result);
               Check ("layout " & Image (Layout) & " for"
                      & Natural'Image (Windows) & " windows",
                      Reports = 0
                      and then Is_Valid (Result, Area, Windows)
                      and then Result.Count =
                        (if Image (Layout) = "full" then 1 else Windows));
            end;
         end loop;
      end loop;

      declare
         D      : constant Display := Display_Of (2, "wide");
         Result : Places;
      begin
         Lay_Out (D, Shown (D), Area, Result);
         Check ("wide puts the master along the top",
                Result.Items (1).Window = 1
                and then Result.Items (1).Area = (0, 0, 1024, 382));
      end;

      declare
         D      : Display := Display_Of (2, "tall");
         Result : Places;
      begin
         Apply (D, (Kind => Set_Parameter, Key => Ratio, Value => 60,
                    others => <>),
                Built_In_Layouts);
         Lay_Out (D, Shown (D), Area, Result);
         Check ("tall gives the master the workspace's ratio",
                Result.Items (1).Window = 1
                and then Result.Items (1).Area = (0, 0, 612, 768));
      end;

      declare
         D      : constant Display := Display_Of (3, "full");
         Result : Places;
      begin
         Lay_Out (D, Shown (D), Area, Result);
         Check ("full places the focused window",
                Result.Count = 1
                and then Result.Items (1).Window = Focus (D, Shown (D)));
      end;

      declare
         D      : constant Display :=
                    Display_Of (Trellis_Layout.Max_Windows, "tall");
         Result : Places;
      begin
         Reports := 0;
         Lay_Out (D, Shown (D), Area, Result);
         Check ("tall for" & Natural'Image (Trellis_Layout.Max_Windows)
                & " windows, which don't fit, falls back to full",
                Reports = 1
                and then Is_Valid (Result, Area, Trellis_Layout.Max_Windows)
                and then Result.Count = 1
                and then Result.Items (1).Window = Focus (D, Shown (D)));
      end;
   end Test_Installed_Layouts;

   ---------------------
   -- Test_Long_Names --
   ---------------------

   procedure Test_Long_Names is
      Loaded : Boolean;
   begin
      Reports := 0;
      Set_Layout_Names ("");
      Load_Text (Exporting ("Long", "a_name_that_is_too_long",
                            "f :: Layout" & LF & "f _ _ _ _ _ _ = []" & LF),
                 Loaded);
      Check ("a layout whose name is too long is left out",
             Loaded
             and then Contains (To_String (Last_Report), "left out")
             and then Layouts = Built_In_Layouts);
   end Test_Long_Names;

   ------------------
   -- Test_Looping --
   ------------------

   procedure Test_Looping is
      Loaded : Boolean;
   begin
      Set_Budget (100_000);

      Reports := 0;
      All_Reports := Null_Unbounded_String;
      Load_Text
        ("module Loops where" & LF & Header
         & "spin :: Layout" & LF
         & "spin env x y w h n = spin env x y w h n" & LF
         & "later :: Layout" & LF
         & "later env x y w h n" & LF
         & "  | n > 3     = spin env x y w h n" & LF
         & "  | n == 0    = []" & LF
         & "  | otherwise = [(1, x, y, w, h)]" & LF
         & "wrong :: Layout" & LF
         & "wrong _ x y _ _ _ = [(1, x, y, 10, 10)]" & LF
         & "failing :: Layout" & LF
         & "failing _ _ _ _ _ _ = error ""no places""" & LF
         & "outside :: Layout" & LF
         & "outside _ x y w h _ = [(9, x, y, w, h)]" & LF
         & "hostSpin, hostLater, hostWrong, hostFailing, hostOutside"
         & " :: Host.Layout" & LF
         & "hostSpin = layout spin" & LF
         & "hostLater = layout later" & LF
         & "hostWrong = layout wrong" & LF
         & "hostFailing = layout failing" & LF
         & "hostOutside = layout outside" & LF
         & "foreign export skit ""spin"" hostSpin :: Host.Layout" & LF
         & "foreign export skit ""later"" hostLater :: Host.Layout" & LF
         & "foreign export skit ""wrong"" hostWrong :: Host.Layout" & LF
         & "foreign export skit ""failing"" hostFailing :: Host.Layout"
         & LF
         & "foreign export skit ""outside"" hostOutside :: Host.Layout"
         & LF,
         Loaded);
      Set_Layout_Names ("spin later wrong failing outside full");
      Check ("a layout that loops is left out at the load",
             Loaded and then Contains (To_String (All_Reports),
                                       "layout spin left out"));
      Check ("as is one whose places fail the checks",
             Contains (To_String (All_Reports), "layout wrong left out"));
      Check ("as is one that fails",
             Contains (To_String (All_Reports), "layout failing left out")
             and then Contains (To_String (All_Reports), "no places"));
      Check ("as is one that places a window that isn't there",
             Contains (To_String (All_Reports), "layout outside left out"));
      Check ("and the layouts are the ones that work",
             Layouts'Length = 2 and then Image (Layouts (1)) = "later");

      declare
         D      : constant Display := Display_Of (4, "later");
         Result : Places;
      begin
         Reports := 0;
         Lay_Out (D, Shown (D), Area, Result);
         Check ("a layout that loops in a call is stopped at the budget",
                Reports = 1
                and then Contains (To_String (Last_Report), "STEP_LIMIT"));
         Check ("and full is used in its place",
                Result.Count = 1 and then Result.Items (1).Area = Area);
      end;

      Set_Budget (Default_Budget);
   end Test_Looping;

   ---------------------
   -- Test_No_Machine --
   ---------------------

   procedure Test_No_Machine is
      D      : constant Display := Display_Of (2);
      Result : Key_Result;
      Placed : Places;
   begin
      Check ("no handle before a load", not Is_Loaded);

      On_Key (D, Down, Chord, Result);
      Check ("the built-in keys without one",
             Result.Count = 1 and then Result.Actions (1).Kind = Focus_Next
             and then not Result.Pass);
      On_Key (D, Character'Pos ('q'), Chord, Result);
      Check ("Ctrl+Alt+Q reloads without one",
             Result.Count = 1 and then Result.Actions (1).Kind = Reload
             and then not Result.Pass);
      On_Key (D, Character'Pos ('x'), Chord, Result);
      Check ("a chord bound to nothing passes",
             Result.Count = 0 and then Result.Pass);

      Lay_Out (D, Shown (D), Area, Placed);
      Check ("the built-in tall without one",
             Placed.Count = 2 and then Is_Valid (Placed, Area, 2));

      Check ("the layouts are the built-in ones",
             Layouts'Length = 2 and then Layouts (1) = Tall
             and then Layouts (2) = Full);

      Set_Layout_Names ("tall nothing full");
      Check ("a name that is no layout is left out",
             Layouts'Length = 2);
      Set_Layout_Names ("");
   end Test_No_Machine;

   --------------------------
   -- Test_On_Key_Failures --
   --------------------------

   procedure Test_On_Key_Failures is
      D      : Display := Display_Of (2);
      Loaded : Boolean;
      Result : Key_Result;
   begin
      --  onKey written against Trellis.Host, to give trellis what the
      --  library module Trellis never would.

      Load_Text
        ("module RawKeys where" & LF & Header
         & "forever :: Int -> Int" & LF
         & "forever x = forever x" & LF
         & "raw :: Host.OnKey" & LF
         & "raw ps w name count focused key mods" & LF
         & "  | key == 1 = [(1, """", 0), (99, """", 0)]" & LF
         & "  | key == 2 = [(1, """", forever 0)]" & LF
         & "  | key == 3 = replicate 17 (1, """", 0)" & LF
         & "  | key == 11 = [(1, """", 0), (16, """", 0)]" & LF
         & "  | key == 5 = [(7, """", 10)]" & LF
         & "  | key == 6 = []" & LF
         & "  | key == 7 = [(10, ""a_name_that_is_too_long"", 0)]" & LF
         & "  | key == 8 = [ (11, ""w"", w), (11, ""n"", count)" & LF
         & "             , (11, ""f"", focused), (11, ""l"", length name)"
         & LF
         & "             , (11, ""r"", maybe 0 id (lookup ""ratio"" ps))"
         & LF
         & "             , (11, ""k"", key), (11, ""m"", mods) ]" & LF
         & "  | otherwise = error ""no binding""" & LF
         & "foreign export skit ""onKey"" raw :: Host.OnKey" & LF,
         Loaded);
      Check ("a script with onKey loads", Loaded);

      Reports := 0;
      On_Key (D, 1, Chord, Result);
      Check ("an unknown action after one applies none",
             Result.Count = 0 and then not Result.Pass and then Reports > 0);

      Set_Budget (100_000);
      On_Key (D, 2, Chord, Result);
      Check ("onKey that loops is stopped, and does nothing",
             Result.Count = 0 and then not Result.Pass
             and then Contains (To_String (Last_Report), "STEP_LIMIT"));
      Set_Budget (Default_Budget);

      On_Key (D, 3, Chord, Result);
      Check ("more than Max_Actions actions is an error",
             Result.Count = 0 and then not Result.Pass);
      On_Key (D, 11, Chord, Result);
      Check ("an action and a pass",
             Result.Count = 1 and then Result.Pass);
      On_Key (D, 5, Chord, Result);
      Check ("a workspace that isn't one is an error",
             Result.Count = 0 and then not Result.Pass);
      On_Key (D, 6, Chord, Result);
      Check ("onKey that gives nothing passes",
             Result.Count = 0 and then Result.Pass);
      On_Key (D, 7, Chord, Result);
      Check ("a name too long is an error",
             Result.Count = 0 and then not Result.Pass);
      On_Key (D, 9, Chord, Result);
      Check ("onKey that fails does nothing",
             Result.Count = 0 and then not Result.Pass
             and then Contains (To_String (Last_Report), "no binding"));

      Apply (D, (Kind => Set_Parameter, Key => Ratio, Value => 60,
                 others => <>),
             Built_In_Layouts);
      On_Key (D, 8, Chord + Shift, Result);
      Check ("onKey is told the state",
             Result.Count = 7
             and then Result.Actions (1).Value = 1
             and then Result.Actions (2).Value = 2
             and then Result.Actions (3).Value = Focus (D, Shown (D))
             and then Result.Actions (4).Value = 4
             and then Result.Actions (5).Value = 60
             and then Result.Actions (6).Value = 8
             and then Result.Actions (7).Value =
               Integer (Chord + Shift));
   end Test_On_Key_Failures;

   -----------------
   -- Test_Reload --
   -----------------

   procedure Test_Reload is
      Loaded : Boolean;
   begin
      Load_Installed (Loaded);
      Check ("the installed scripts load again", Loaded);
      Load_Installed (Loaded);
      Check ("and again, unchanged", Loaded and then Layouts'Length = 4);
   end Test_Reload;

   -----------------------
   -- Test_User_Scripts --
   -----------------------

   procedure Test_User_Scripts is
      D      : Display := Display_Of (2, "mine");
      Loaded : Boolean;
      Result : Key_Result;

      Mine : constant String :=
               Exporting
                 ("Mine", "mine",
                  "import Layouts (tall)" & LF & LF
                  & "f :: Layout" & LF
                  & "f = tall" & LF);
      --  A user's layout, which imports the installed library.

      User_Keys : constant String :=
                    "module UserKeys where" & LF & Header
                    & "onKey :: Env -> Int -> Int -> [Action]" & LF
                    & "onKey env key mods = "
                    & "if key == 120 then [NextLayout] else []" & LF
                    & "hostKeys :: Host.OnKey" & LF
                    & "hostKeys = keys onKey" & LF
                    & "foreign export skit ""onKey"" hostKeys :: Host.OnKey"
                    & LF;
      --  A user's keys: Ctrl+Alt+X is the next layout, and nothing else
      --  is bound, sign-out among them.

      function Gives (Kind : Action_Kind) return Boolean
      is (Result.Count = 1 and then Result.Actions (1).Kind = Kind
          and then not Result.Pass);

   begin
      Set_Layout_Names ("mine tall full");
      Reports := 0;
      Load_With_User (Mine, User_Keys, Loaded);
      Check ("a user's layout and keys load over the installed scripts",
             Loaded and then Reports = 0);
      Check ("the user's layout, which imports the installed library, "
             & "is the first",
             Layouts'Length = 3 and then Image (Layouts (1)) = "mine");

      On_Key (D, Character'Pos ('x'), Chord, Result);
      Check ("the user's keys: Ctrl+Alt+X is the next layout",
             Gives (Next_Layout));
      On_Key (D, Down, Chord, Result);
      Check ("the user's keys: Ctrl+Alt+Down, which they don't bind, "
             & "passes",
             Result.Count = 0 and then Result.Pass);
      On_Key (D, Character'Pos ('Q'), Chord + Shift, Result);
      Check ("the user's keys: Shift+Ctrl+Alt+Q still signs out",
             Gives (Sign_Out));

      --  A user's keys that fail: the load fails, and trellis loads the
      --  installed scripts alone (ADR 0068, section 6).

      Reports := 0;
      Load_With_User ("", "module BrokenKeys where" & LF & "onKey = (" & LF,
                      Loaded);
      Check ("a user's keys that don't compile fail the load",
             not Loaded and then Reports > 0);
      Set_Layout_Names (Read_File (Settings & "layouts"));
      Load_Installed (Loaded);
      Check ("the installed scripts then load alone", Loaded);
      On_Key (D, Down, Chord, Result);
      Check ("the installed keys: Ctrl+Alt+Down focuses the next window",
             Gives (Focus_Next));
      On_Key (D, Character'Pos ('x'), Chord, Result);
      Check ("the installed keys: Ctrl+Alt+X passes",
             Result.Count = 0 and then Result.Pass);

      --  The user's layout is gone, and its workspace takes the first.

      Check ("the user's layout is gone",
             (for all Name of Layouts => Image (Name) /= "mine"));
      Keep_Layouts (D, Layouts);
      Check ("its workspace takes the first layout, tall",
             Image (Layout_Of (D, 1)) = "tall");
   end Test_User_Scripts;

   Loaded : Boolean;

begin
   if Ada.Command_Line.Argument_Count /= 1 then
      Ada.Text_IO.Put_Line ("usage: test_trellis_scripts SHARE");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;
   Share := To_Unbounded_String (Ada.Command_Line.Argument (1));

   Set_Report (Collect'Unrestricted_Access);

   Test_No_Machine;

   Load_Installed (Loaded);
   Check ("the installed scripts load", Loaded and then Is_Loaded);
   Set_Layout_Names (Read_File (Settings & "layouts"));
   Test_Installed_Layouts;
   Test_Installed_Keys;

   Test_Looping;
   Test_Failed_Loads;
   Test_On_Key_Failures;
   Test_Fixed_Chords;
   Test_Long_Names;
   Test_User_Scripts;

   Set_Layout_Names (Read_File (Settings & "layouts"));
   Test_Reload;

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Trellis_Scripts;
