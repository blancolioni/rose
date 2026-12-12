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

   --  The tests of trellis's scripts (#1475), run on the host: the
   --  installed scripts, a layout that loops, scripts that fail to load,
   --  and on-key. Each check is reported, and the exit status is 1 if
   --  any failed.

   use Ada.Strings.Unbounded;
   use type Trellis_Layout.Rectangle;

   LF : constant Character := ASCII.LF;

   Settings : constant String := "../../../../display/settings/";
   --  The installed settings, from the tests' directory.

   Raven_Libraries : constant String :=
                       "../../../library/raven/raven/share/raven/libraries";
   --  Raven's scheme library, from the tests' directory, which on Rose
   --  is installed in //library/language-raven.

   Area : constant Trellis_Workspaces.Rectangle := (0, 0, 1024, 768);

   Chord : constant Word_32 := Rose.Keys.Control + Rose.Keys.Alt;
   Shift : constant Word_32 := Rose.Keys.Shift;

   Failures : Natural := 0;
   Checks   : Natural := 0;

   Reports      : Natural := 0;
   Last_Report  : Unbounded_String;
   All_Reports  : Unbounded_String;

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

   procedure Key
     (D      : Display;
      Code   : Word_32;
      State  : Word_32;
      Result : out Key_Result);

   procedure Load_Installed (Loaded : out Boolean);
   --  Load the installed scripts in the order trellis does: the library,
   --  the layouts by name, then the keys.

   function Read_File (Path : String) return String;

   procedure Load_Text (Texts : String; Loaded : out Boolean);
   --  Load one script, Texts.

   procedure Test_Failed_Loads;
   procedure Test_Installed_Keys;
   procedure Test_Installed_Layouts;
   procedure Test_Looping;
   procedure Test_No_Machine;
   procedure Test_On_Key_Failures;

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

   ---------
   -- Key --
   ---------

   procedure Key
     (D      : Display;
      Code   : Word_32;
      State  : Word_32;
      Result : out Key_Result)
   is
   begin
      On_Key (D, Code, State, Result);
   end Key;

   --------------------
   -- Load_Installed --
   --------------------

   procedure Load_Installed (Loaded : out Boolean) is
      D : constant Display := Display_Of (0);
   begin
      Start_Load (D, Library_Path => Raven_Libraries);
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

   procedure Load_Text (Texts : String; Loaded : out Boolean) is
      D : constant Display := Display_Of (0);
   begin
      Start_Load (D, Library_Path => Raven_Libraries);
      Load_Script ("test", Texts);
      Finish_Load (D, Area, Loaded);
   end Load_Text;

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
   begin
      Load_Text ("(import (scheme base))" & LF
                 & "(define-layout 'kept (lambda (x y w h n)" & LF
                 & "  (if (= n 0) '() (list (list 1 x y w h)))))" & LF,
                 Loaded);
      Check ("a script with a layout loads", Loaded);
      Set_Layout_Names ("kept full");

      Reports := 0;
      Load_Text ("(define-layout 'other (lambda (x y w h n) '()))" & LF
                 & "(no-such-procedure 1)" & LF,
                 Loaded);
      Check ("a script with an undefined name doesn't load",
             not Loaded and then Reports > 0);
      Check ("and the machine loaded before stays",
             Is_Loaded and then Layouts'Length = 2
             and then Image (Layouts (1)) = "kept");

      Load_Text ("(import (scheme base))" & LF & "(car 1)" & LF, Loaded);
      Check ("a script with an error doesn't load", not Loaded);

      Load_Text ("(import (scheme base))" & LF & "(focus-next)" & LF,
                 Loaded);
      Check ("an action outside on-key fails the load", not Loaded);

      Load_Text ("(import (scheme base))" & LF
                 & "(define-layout 'a-name-that-is-too-long car)" & LF,
                 Loaded);
      Check ("a name too long fails the load", not Loaded);

      Load_Text ("(import (scheme base))" & LF
                 & "(define (f) (f))" & LF & "(f)" & LF,
                 Loaded);
      Check ("a script that loops fails the load at the budget",
             not Loaded);

      Check ("the machine loaded before still stays",
             Is_Loaded and then Image (Layouts (1)) = "kept");
   end Test_Failed_Loads;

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
      Key (D, Rose.Keys.Down, Chord, Result);
      Check ("keys: Ctrl+Alt+Down focuses the next window",
             Gives (Focus_Next));
      Key (D, Rose.Keys.Up, Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Up swaps with the previous",
             Gives (Swap_Previous));
      Key (D, 13, Chord, Result);
      Check ("keys: Ctrl+Alt+Return asks for a terminal",
             Gives (New_Terminal));
      Key (D, 13, Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+Return swaps with the master",
             Gives (Swap_Master));
      Key (D, Character'Pos (' '), Chord, Result);
      Check ("keys: Ctrl+Alt+Space is the next layout", Gives (Next_Layout));
      Key (D, Character'Pos ('3'), Chord, Result);
      Check ("keys: Ctrl+Alt+3 views workspace 3", Gives (View, 3));
      Key (D, Character'Pos ('#'), Chord + Shift, Result);
      Check ("keys: Ctrl+Alt+Shift+3 moves to workspace 3",
             Gives (Shift_To, 3));
      Key (D, 23, Chord, Result);
      Check ("keys: Ctrl+Alt+W, as its control code, closes",
             Gives (Close));
      Key (D, Character'Pos ('q'), Chord, Result);
      Check ("keys: Ctrl+Alt+Q reloads", Gives (Reload));

      Key (D, Character'Pos (']'), Chord, Result);
      Check ("keys: Ctrl+Alt+] sets the ratio to 55",
             Gives (Set_Parameter)
             and then Image (Result.Actions (1).Key) = "ratio"
             and then Result.Actions (1).Value = 55);

      Key (D, Character'Pos ('x'), Chord, Result);
      Check ("keys: Ctrl+Alt+X passes", Result.Pass
             and then Result.Count = 0);
      Key (D, Character'Pos ('a'), 0, Result);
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

   ------------------
   -- Test_Looping --
   ------------------

   procedure Test_Looping is
      Loaded : Boolean;
   begin
      Set_Budget (100_000);

      Reports := 0;
      Load_Text ("(import (scheme base))" & LF
                 & "(define-layout 'spin" & LF
                 & "  (lambda (x y w h n) (let loop () (loop))))" & LF
                 & "(define-layout 'later" & LF
                 & "  (lambda (x y w h n)" & LF
                 & "    (if (> n 3)" & LF
                 & "        (let loop () (loop))" & LF
                 & "        (if (= n 0) '() (list (list 1 x y w h))))))"
                 & LF
                 & "(define-layout 'wrong" & LF
                 & "  (lambda (x y w h n) (list (list 1 x y 10 10))))"
                 & LF,
                 Loaded);
      Set_Layout_Names ("spin later wrong full");
      Check ("a layout that loops is left out at the load",
             Loaded and then Contains (To_String (All_Reports),
                                       "layout spin left out"));
      Check ("as is one whose places fail the checks",
             Contains (To_String (All_Reports), "layout wrong left out"));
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
      Check ("no machine before a load", not Is_Loaded);

      On_Key (D, Rose.Keys.Down, Chord, Result);
      Check ("the built-in keys without one",
             Result.Count = 1 and then Result.Actions (1).Kind = Focus_Next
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
      D      : constant Display := Display_Of (2);
      Loaded : Boolean;
      Result : Key_Result;
   begin
      Load_Text ("(import (scheme base))" & LF
                 & "(define (on-key key modifiers)" & LF
                 & "  (cond ((= key 1) (focus-next) (car 1))" & LF
                 & "        ((= key 2) (let loop () (loop)))" & LF
                 & "        ((= key 3) (define-layout 'x car))" & LF
                 & "        ((= key 4) (focus-next) (pass))" & LF
                 & "        ((= key 5) (view 10))" & LF
                 & "        (else #f)))" & LF,
                 Loaded);
      Check ("a script with on-key loads", Loaded);

      Reports := 0;
      Key (D, 1, Chord, Result);
      Check ("on-key that fails after an action applies none",
             Result.Count = 0 and then not Result.Pass and then Reports > 0);
      Key (D, 2, Chord, Result);
      Check ("on-key that loops is stopped, and does nothing",
             Result.Count = 0 and then not Result.Pass);
      Key (D, 3, Chord, Result);
      Check ("define-layout in on-key is an error",
             Result.Count = 0 and then not Result.Pass);
      Key (D, 4, Chord, Result);
      Check ("an action and a pass",
             Result.Count = 1 and then Result.Pass);
      Key (D, 5, Chord, Result);
      Check ("a workspace that isn't one is an error",
             Result.Count = 0 and then not Result.Pass);
      Key (D, 6, Chord, Result);
      Check ("on-key that does nothing passes",
             Result.Count = 0 and then Result.Pass);
   end Test_On_Key_Failures;

   Loaded : Boolean;

begin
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

   Ada.Text_IO.Put_Line
     (Natural'Image (Checks - Failures) & " of" & Natural'Image (Checks)
      & " checks passed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Test_Trellis_Scripts;
