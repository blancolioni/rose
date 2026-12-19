with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;

with Rose.Keys;
with Rose.Words;                 use Rose.Words;

with Trellis_Layout;

with Trellis_Workspaces;         use Trellis_Workspaces;

procedure Test_Trellis_Workspaces is

   --  The tests of trellis's workspaces, built-in layouts and key bindings
   --  (#1474), run on the host. Each check is reported, and the exit
   --  status is 1 if any failed.

   use type Ada.Streams.Stream_Element_Offset;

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

   Chord : constant Word_32 :=
     Word_32 (Rose.Keys.Control) + Word_32 (Rose.Keys.Alt);
   Shift : constant Word_32 := Word_32 (Rose.Keys.Shift);
   Control : constant Word_32 := Word_32 (Rose.Keys.Control);
   Down : constant Word_32 := Word_32 (Rose.Keys.Down);
   Left : constant Word_32 := Word_32 (Rose.Keys.Left);
   Up : constant Word_32 := Word_32 (Rose.Keys.Up);

   type Memory_Stream is new Ada.Streams.Root_Stream_Type with
      record
         Data  : Ada.Streams.Stream_Element_Array (1 .. 65_536);
         Last  : Ada.Streams.Stream_Element_Offset := 0;
         Next  : Ada.Streams.Stream_Element_Offset := 1;
      end record;
   --  Trellis's handover state, as the tests write it and read it back.

   overriding procedure Read
     (Stream : in out Memory_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Memory_Stream;
      Item   : Ada.Streams.Stream_Element_Array);

   procedure Check_Streams;
   --  The workspaces in the handover state (#1479): format 7 as written,
   --  format 6 as its default 'Write had it, and states that are refused.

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

   -------------------
   -- Check_Streams --
   -------------------

   procedure Check_Streams is

      procedure Put (S : in out Memory_Stream; Value : Integer);
      --  An Integer, as a Natural component's default 'Write writes it.

      procedure Put_Name (S : in out Memory_Stream; Text : String);
      --  A Name, as its default 'Write writes it.

      function Refused (S : in out Memory_Stream) return Boolean;
      --  True if Read_Display of S raises Constraint_Error.

      ---------
      -- Put --
      ---------

      procedure Put (S : in out Memory_Stream; Value : Integer) is
      begin
         Integer'Write (S'Access, Value);
      end Put;

      --------------
      -- Put_Name --
      --------------

      procedure Put_Name (S : in out Memory_Stream; Text : String) is
         Padded : String (1 .. Name_Length) := (others => ' ');
      begin
         Padded (1 .. Text'Length) := Text;
         String'Write (S'Access, Padded);
         Put (S, Text'Length);
      end Put_Name;

      -------------
      -- Refused --
      -------------

      function Refused (S : in out Memory_Stream) return Boolean is
         R : Display;
      begin
         Read_Display (S'Access, R);
         return False;
      exception
         when Constraint_Error =>
            return True;
      end Refused;

      Out_D : Display;
      In_D  : Display;

   begin

      --  Format 7: windows above the old limit of 8, on more than one
      --  workspace, and a parameter.

      declare
         S : aliased Memory_Stream;
      begin
         Add (Out_D, 1);
         Add (Out_D, Trellis_Layout.Max_Windows);
         Apply (Out_D, Simple (Focus_Next), Built_In_Layouts);
         Apply (Out_D, Key_Action (Character'Pos (']'), Chord),
                Built_In_Layouts);
         View (Out_D, 3);
         Add (Out_D, 9);
         Apply (Out_D, Simple (Next_Layout), Built_In_Layouts);

         Write_Display (S'Access, Out_D);
         Read_Display (S'Access, In_D);
         Check ("format 7 reads back", In_D = Out_D);
         Check ("format 7 window 64",
                Window_At (In_D, 1, 1) = Trellis_Layout.Max_Windows
                and then Focus (In_D, 1) = 2
                and then Window_At (In_D, 3, 1) = 9
                and then Shown (In_D) = 3);
         Check ("format 7 parameter",
                Parameter (In_D, 1, Ratio, 0) = Default_Ratio + 5);
         Check ("format 7 layout", Layout_Of (In_D, 3) = Full);
         Check ("format 7 read to the end", S.Next = S.Last + 1);
      end;

      --  Format 6: eight slots a workspace, then the count; eight
      --  parameters, then the number used. Windows 2 and 1 on the first,
      --  3 on the second, which is shown.

      declare
         S : aliased Memory_Stream;
      begin
         for N in Workspace_Number loop
            for Slot in 1 .. Trellis_Layout.Old_Max_Windows loop
               Put (S, (if N = 1 and then Slot = 1 then 2
                        elsif N = 1 and then Slot = 2 then 1
                        elsif N = 2 and then Slot = 1 then 3
                        else 0));
            end loop;
            Put (S, (if N = 1 then 2 elsif N = 2 then 1 else 0));
            Put (S, (if N = 1 then 2 elsif N = 2 then 1 else 0));
            Put_Name (S, "tall");
            for I in 1 .. 8 loop
               Put_Name (S, (if N = 1 and then I = 1 then "ratio" else ""));
               Put (S, (if N = 1 and then I = 1 then 70 else 0));
            end loop;
            Put (S, (if N = 1 then 1 else 0));
         end loop;
         Put (S, 2);

         Read_Display_6 (S'Access, In_D);
         Check ("format 6 first workspace", Order (In_D, 1) = "2[1]");
         Check ("format 6 second workspace", Order (In_D, 2) = "[3]");
         Check ("format 6 shown", Shown (In_D) = 2);
         Check ("format 6 parameter", Parameter (In_D, 1, Ratio, 0) = 70);
         Check ("format 6 read to the end", S.Next = S.Last + 1);
      end;

      --  Refused: a window on two workspaces, too many windows, a window
      --  out of range, a focus past the count.

      declare
         S : aliased Memory_Stream;
      begin
         for N in Workspace_Number loop
            Put (S, 1);
            Put (S, 5);
            Put (S, 1);
            Put_Name (S, "tall");
            Put (S, 0);
         end loop;
         Put (S, 1);
         Check ("refuses a window twice", Refused (S));
      end;

      declare
         S : aliased Memory_Stream;
      begin
         Put (S, Trellis_Layout.Max_Windows + 1);
         Check ("refuses too many windows", Refused (S));
      end;

      declare
         S : aliased Memory_Stream;
      begin
         Put (S, 1);
         Put (S, Trellis_Layout.Max_Windows + 1);
         Check ("refuses a window out of range", Refused (S));
      end;

      declare
         S : aliased Memory_Stream;
      begin
         Put (S, 1);
         Put (S, 4);
         Put (S, 2);
         Check ("refuses a focus past the count", Refused (S));
      end;
   end Check_Streams;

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

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Memory_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      Count : constant Ada.Streams.Stream_Element_Offset :=
                Ada.Streams.Stream_Element_Offset'Min
                  (Item'Length, Stream.Last - Stream.Next + 1);
   begin
      Item (Item'First .. Item'First + Count - 1) :=
        Stream.Data (Stream.Next .. Stream.Next + Count - 1);
      Stream.Next := Stream.Next + Count;
      Last := Item'First + Count - 1;
   end Read;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Stream : in out Memory_Stream;
      Item   : Ada.Streams.Stream_Element_Array)
   is
   begin
      Stream.Data (Stream.Last + 1 .. Stream.Last + Item'Length) := Item;
      Stream.Last := Stream.Last + Item'Length;
   end Write;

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

   --  A workspace whose layout is gone takes the first there is (ADR
   --  0068, section 3).

   Apply (D, (Kind => Set_Layout, Layout => To_Name ("mine"),
              others => <>),
          (To_Name ("mine"), Tall, Full));
   Check ("a user's layout", Image (Layout_Of (D, 1)) = "mine");
   Keep_Layouts (D, (Full, Tall));
   Check ("a gone layout takes the first", Layout_Of (D, 1) = Full);
   Check ("a layout there is stays", Layout_Of (D, 2) = Tall);
   Keep_Layouts (D, (1 .. 0 => Full));
   Check ("no layouts changes nothing", Layout_Of (D, 1) = Full
          and then Layout_Of (D, 2) = Tall);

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

   Check ("fixed: Ctrl+Alt+Q reloads",
          Fixed_Action (Character'Pos ('q'), Chord).Kind = Reload);
   Check ("fixed: Shift+Ctrl+Alt+Q signs out",
          Fixed_Action (Character'Pos ('Q'), Chord + Shift).Kind = Sign_Out);
   Check ("fixed: Shift+Ctrl+Alt+Q, as its control code, signs out",
          Fixed_Action (17, Chord + Shift).Kind = Sign_Out);
   Check ("fixed: Ctrl+Alt+D, as its control code, is text mode",
          Fixed_Action (4, Chord).Kind = Text_Mode);
   Check ("fixed: Ctrl+Q alone is no chord",
          Fixed_Action (Character'Pos ('q'), Control).Kind
          = No_Action);
   Check ("fixed: Ctrl+Alt+Down isn't fixed",
          Fixed_Action (Down, Chord).Kind = No_Action);
   Check ("built-in: Ctrl+Alt+Q reloads",
          Key_Action (Character'Pos ('q'), Chord).Kind = Reload);
   Check ("built-in: Ctrl+Alt+D is text mode",
          Key_Action (Character'Pos ('d'), Chord).Kind = Text_Mode);

   Check ("no chord", Key_Action (Down, 0).Kind = No_Action);
   Check ("control alone",
          Key_Action (Down, Control).Kind = No_Action);
   Check ("down", Key_Action (Down, Chord).Kind = Focus_Next);
   Check ("up", Key_Action (Up, Chord).Kind = Focus_Previous);
   Check ("shift down",
          Key_Action (Down, Chord + Shift).Kind = Swap_Next);
   Check ("shift up",
          Key_Action (Up, Chord + Shift).Kind = Swap_Previous);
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
   Check ("shift q signs out",
          Key_Action (17, Chord + Shift).Kind = Sign_Out);
   Check ("Q signs out",
          Key_Action (Character'Pos ('Q'), Chord + Shift).Kind = Sign_Out);
   Check ("3", Key_Action (Character'Pos ('3'), Chord) = On (View, 3));
   Check ("9", Key_Action (Character'Pos ('9'), Chord) = On (View, 9));
   Check ("shift 3", Key_Action (Character'Pos ('#'), Chord + Shift)
          = On (Shift_To, 3));
   Check ("shift 9", Key_Action (Character'Pos ('('), Chord + Shift)
          = On (Shift_To, 9));
   Check ("0 is not bound",
          Key_Action (Character'Pos ('0'), Chord).Kind = No_Action);
   Check ("d is text mode", Key_Action (4, Chord).Kind = Text_Mode);
   Check ("D is text mode",
          Key_Action (Character'Pos ('D'), Chord + Shift).Kind = Text_Mode);
   Check ("left passes", Key_Action (Left, Chord).Kind = No_Action);

   --  The handover state (#1479).

   Check_Streams;

   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Trellis_Workspaces;
