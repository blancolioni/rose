with Ada.Command_Line;
with Ada.Text_IO;

with Rose.Keys;
with Rose.Words;                 use Rose.Words;

with Trellis_Workspaces;         use Trellis_Workspaces;

procedure Test_Trellis_Workspaces is

   --  The tests of trellis's workspaces, built-in layouts and key bindings
   --  (#1474), run on the host. Each check is reported, and the exit
   --  status is 1 if any failed.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   function Order (D : Display; Number : Workspace_Number) return String;
   --  The windows of workspace Number, master first, as digits, with the
   --  focused one in brackets.

   function Simple (Kind : Action_Kind) return Action
   is ((Kind => Kind, others => <>));

   function On (Kind : Action_Kind; Number : Workspace_Number) return Action
   is ((Kind => Kind, Workspace => Number, others => <>));

   Chord : constant Word := Rose.Keys.Control + Rose.Keys.Alt;
   Shift : constant Word := Rose.Keys.Shift;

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

   -----------
   -- Order --
   -----------

   function Order (D : Display; Number : Workspace_Number) return String is

      function Item (P : Position) return String;

      ----------
      -- Item --
      ----------

      function Item (P : Position) return String is
         Digit : constant String :=
                   (1 => Character'Val
                      (Character'Pos ('0') + Window_At (D, Number, P)));
      begin
         return (if P = Focus (D, Number) then "[" & Digit & "]" else Digit);
      end Item;

      function From (P : Position) return String
      is (if P > Count (D, Number) then "" else Item (P) & From (P + 1));

   begin
      return From (1);
   end Order;

   D : Display;

   Area : constant Rectangle := (0, 0, 320, 200);

begin

   --  Windows come and go.

   Check ("starts empty", Focused (D) = 0 and then Shown (D) = 1);
   Add (D, 1);
   Check ("the first window is the master", Order (D, 1) = "[1]");
   Add (D, 2);
   Check ("a new window goes in front of the focus", Order (D, 1) = "[2]1");
   Apply (D, Simple (Focus_Next), Built_In_Layouts);
   Add (D, 3);
   Check ("in front of the focus, not at the master",
          Order (D, 1) = "2[3]1");
   Remove (D, 3);
   Check ("removing the focus focuses the next", Order (D, 1) = "2[1]");
   Remove (D, 1);
   Check ("or else the one before", Order (D, 1) = "[2]");
   Add (D, 1);
   Add (D, 3);
   Apply (D, Simple (Focus_Next), Built_In_Layouts);
   Check ("three windows", Order (D, 1) = "3[1]2");
   Remove (D, 3);
   Check ("removing before the focus keeps it", Order (D, 1) = "[1]2");
   Check ("contains", Contains (D, 1) and then not Contains (D, 3));
   Check ("position of", Position_Of (D, 2) = 2);

   --  Focus and swaps.

   Add (D, 3);
   Check ("before swaps", Order (D, 1) = "[3]12");
   Apply (D, Simple (Focus_Previous), Built_In_Layouts);
   Check ("focus previous wraps", Order (D, 1) = "31[2]");
   Apply (D, Simple (Focus_Next), Built_In_Layouts);
   Check ("focus next wraps", Order (D, 1) = "[3]12");
   Apply (D, Simple (Swap_Next), Built_In_Layouts);
   Check ("swap next", Order (D, 1) = "1[3]2");
   Apply (D, Simple (Swap_Master), Built_In_Layouts);
   Check ("swap master", Order (D, 1) = "[3]12");
   Apply (D, Simple (Swap_Previous), Built_In_Layouts);
   Check ("swap previous wraps", Order (D, 1) = "21[3]");
   Apply (D, Simple (Focus_Master), Built_In_Layouts);
   Check ("focus master", Order (D, 1) = "[2]13");
   Set_Focus (D, 3);
   Check ("set focus", Focused (D) = 3);

   --  Workspaces.

   Apply (D, On (Shift_To, 2), Built_In_Layouts);
   Check ("shift takes the focused window",
          Order (D, 1) = "2[1]" and then Order (D, 2) = "[3]");
   Check ("and stays", Shown (D) = 1 and then Workspace_Of (D, 3) = 2);
   Check ("is shown", Is_Shown (D, 1) and then not Is_Shown (D, 3));
   Apply (D, On (View, 2), Built_In_Layouts);
   Check ("view", Shown (D) = 2 and then Focused (D) = 3);
   Add (D, 4);
   Check ("a new window goes on the shown workspace",
          Workspace_Of (D, 4) = 2 and then Order (D, 2) = "[4]3");
   Set_Focus (D, 1);
   Check ("no focus on a hidden workspace", Focused (D) = 4);
   Apply (D, On (Shift_To, 2), Built_In_Layouts);
   Check ("shift to the shown one does nothing", Order (D, 2) = "[4]3");
   Remove (D, 4);
   Remove (D, 3);
   Check ("an empty workspace", Focused (D) = 0 and then Count (D, 2) = 0);
   Apply (D, Simple (Focus_Next), Built_In_Layouts);
   Apply (D, Simple (Swap_Master), Built_In_Layouts);
   Apply (D, On (Shift_To, 1), Built_In_Layouts);
   Check ("actions on an empty workspace", Count (D, 1) = 2);
   Apply (D, On (View, 1), Built_In_Layouts);

   --  Layouts and parameters.

   Check ("tall first", Layout_Of (D, 1) = Tall);
   Apply (D, Simple (Next_Layout), Built_In_Layouts);
   Check ("then full", Layout_Of (D, 1) = Full);
   Apply (D, Simple (Next_Layout), Built_In_Layouts);
   Check ("and round", Layout_Of (D, 1) = Tall);
   Apply (D, (Kind => Set_Layout, Layout => To_Name ("spiral"),
              others => <>),
          Built_In_Layouts);
   Check ("no such layout", Layout_Of (D, 1) = Tall);
   Apply (D, (Kind => Set_Layout, Layout => Full, others => <>),
          Built_In_Layouts);
   Check ("set layout", Layout_Of (D, 1) = Full
          and then Layout_Of (D, 2) = Tall);
   Check ("image", Image (Layout_Of (D, 1)) = "full");

   Check ("parameter default", Parameter (D, 1, Ratio, 7) = 7);
   Apply (D, (Kind => Set_Parameter, Key => Ratio, Value => 30,
              others => <>),
          Built_In_Layouts);
   Check ("set parameter", Parameter (D, 1, Ratio, 7) = 30
          and then Parameter (D, 2, Ratio, 7) = 7);
   Apply (D, (Kind => Adjust, Key => To_Name ("gap"), Value => 3,
              Default => 10, Low => 0, High => 12, others => <>),
          Built_In_Layouts);
   Check ("adjust from the default, kept in range",
          Parameter (D, 1, To_Name ("gap"), 0) = 12);
   Apply (D, (Kind => Adjust, Key => To_Name ("gap"), Value => -20,
              Default => 10, Low => 0, High => 12, others => <>),
          Built_In_Layouts);
   Check ("adjust is kept in range",
          Parameter (D, 1, To_Name ("gap"), 5) = 0);

   --  The built-in layouts.

   declare
      P : constant Places := Layout_Tall (Area, 3, 55);
   begin
      Check ("tall places them all", P.Count = 3);
      Check ("tall master", P.Items (1) = (1, (0, 0, 173, 200)));
      Check ("tall first of the stack",
             P.Items (2) = (2, (177, 0, 143, 98)));
      Check ("tall last of the stack takes the rest",
             P.Items (3) = (3, (177, 102, 143, 98)));
      Check ("tall is valid", Is_Valid (P, Area, 3));
   end;

   Check ("tall alone", Layout_Tall (Area, 1, 55).Items (1) = (1, Area));
   Check ("tall ratio is kept in range",
          Layout_Tall (Area, 2, 100).Items (1).Area.Width = 316 * 90 / 100);
   Check ("tall too small places none",
          Layout_Tall ((0, 0, 60, 200), 2, 50).Count = 0);
   Check ("tall too many for the height places none",
          Layout_Tall ((0, 0, 320, 100), 4, 50).Count = 0);

   declare
      P : constant Places := Layout_Full (Area, 3, 2);
   begin
      Check ("full places the focus only",
             P.Count = 1 and then P.Items (1) = (2, Area));
   end;

   --  Checking a layout's places.

   declare
      P : Places;
   begin
      Check ("no places for no windows", Is_Valid (P, Area, 0));
      Check ("no places for a window", not Is_Valid (P, Area, 1));
      Add_Place (P, 1, (0, 0, 100, 100));
      Check ("one place", Is_Valid (P, Area, 2));
      Add_Place (P, 2, (99, 0, 100, 100));
      Check ("overlap", not Is_Valid (P, Area, 2));
      P.Items (2) := (1, (100, 0, 100, 100));
      Check ("placed twice", not Is_Valid (P, Area, 2));
      P.Items (2) := (3, (100, 0, 100, 100));
      Check ("no such window", not Is_Valid (P, Area, 2));
      P.Items (2) := (2, (250, 0, 100, 100));
      Check ("outside", not Is_Valid (P, Area, 2));
      P.Items (2) := (2, (100, 0, 31, 100));
      Check ("too narrow", not Is_Valid (P, Area, 2));
      P.Items (2) := (2, (100, 0, 32, 32));
      Check ("small enough", Is_Valid (P, Area, 2));
   end;

   --  Lay_Out falls back to full.

   Check ("lay out full", Lay_Out (D, 1, Area).Count = 1);
   Apply (D, (Kind => Set_Layout, Layout => Tall, others => <>),
          Built_In_Layouts);
   Check ("lay out tall reads the ratio",
          Lay_Out (D, 1, Area).Items (1).Area.Width = 316 * 30 / 100);
   Check ("lay out falls back to full",
          Lay_Out (D, 1, (0, 0, 60, 200)).Count = 1);

   --  Key bindings.

   Check ("no chord", Key_Action (Rose.Keys.Down, 0).Kind = No_Action);
   Check ("control alone",
          Key_Action (Rose.Keys.Down, Rose.Keys.Control).Kind = No_Action);
   Check ("down", Key_Action (Rose.Keys.Down, Chord).Kind = Focus_Next);
   Check ("up", Key_Action (Rose.Keys.Up, Chord).Kind = Focus_Previous);
   Check ("shift down",
          Key_Action (Rose.Keys.Down, Chord + Shift).Kind = Swap_Next);
   Check ("shift up",
          Key_Action (Rose.Keys.Up, Chord + Shift).Kind = Swap_Previous);
   Check ("return", Key_Action (10, Chord).Kind = New_Terminal);
   Check ("shift return", Key_Action (13, Chord + Shift).Kind = Swap_Master);
   Check ("space", Key_Action (32, Chord).Kind = Next_Layout);
   Check ("[", Key_Action (Character'Pos ('['), Chord)
          = (Kind => Adjust, Key => Ratio, Value => -5, Default => 50,
             Low => 10, High => 90, others => <>));
   Check ("}", Key_Action (Character'Pos ('}'), Chord + Shift).Value = 5);
   Check ("w", Key_Action (23, Chord).Kind = Close);
   Check ("W", Key_Action (Character'Pos ('W'), Chord).Kind = Close);
   Check ("q", Key_Action (17, Chord).Kind = Reload);
   Check ("3", Key_Action (Character'Pos ('3'), Chord) = On (View, 3));
   Check ("9", Key_Action (Character'Pos ('9'), Chord) = On (View, 9));
   Check ("shift 3", Key_Action (Character'Pos ('#'), Chord + Shift)
          = On (Shift_To, 3));
   Check ("shift 9", Key_Action (Character'Pos ('('), Chord + Shift)
          = On (Shift_To, 9));
   Check ("0 is not bound",
          Key_Action (Character'Pos ('0'), Chord).Kind = No_Action);
   Check ("d passes", Key_Action (4, Chord).Kind = No_Action);
   Check ("left passes", Key_Action (Rose.Keys.Left, Chord).Kind = No_Action);

   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Trellis_Workspaces;
