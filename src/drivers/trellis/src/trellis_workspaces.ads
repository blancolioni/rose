with Ada.Streams;

with Rose.Words;

with Trellis_Layout;

package Trellis_Workspaces with Pure is

   --  Trellis's windows as xmonad has them (ADR 0059, #1474): nine
   --  workspaces, one of them shown, each an ordered list of windows with
   --  one focused, a layout and named parameters; the actions that change
   --  them; and the built-in layouts and key bindings. It does no I/O, so
   --  that it can be tested on the host; its tests left the core with
   --  #2294.

   subtype Rectangle is Trellis_Layout.Rectangle;
   subtype Window_Count is Trellis_Layout.Window_Count;
   subtype Window_Index is Trellis_Layout.Window_Index;

   Workspace_Count : constant := 9;

   subtype Workspace_Number is Positive range 1 .. Workspace_Count;

   subtype Position is Window_Count;
   --  A window's place in its workspace's list, counting from 1 at the
   --  master, or 0 for none.

   ----------------------------------
   --  Names of layouts and parameters
   ----------------------------------

   Name_Length : constant := 16;

   type Name is private;

   function To_Name (Text : String) return Name
     with Pre => Text'Length <= Name_Length;

   function Image (Item : Name) return String;

   function Full return Name;
   function Tall return Name;
   --  The built-in layouts' names.

   function Ratio return Name;
   --  The parameter that Tall reads: the master's share of the width, in
   --  hundredths. It starts at half, as in xmonad's Tall.

   Default_Ratio : constant := 50;
   Least_Ratio   : constant := 10;
   Most_Ratio    : constant := 90;

   type Name_Array is array (Positive range <>) of Name;

   Built_In_Layouts : constant Name_Array;
   --  The built-in layouts, in Next_Layout's order: Tall, then Full. A
   --  workspace starts with the first.

   -------------
   -- Display --
   -------------

   type Display is private;
   --  Every workspace empty, and the first shown.

   function Shown (D : Display) return Workspace_Number;

   function Count
     (D         : Display;
      Workspace : Workspace_Number)
      return Window_Count;

   function Window_At
     (D         : Display;
      Workspace : Workspace_Number;
      At_Place  : Position)
      return Window_Index
     with Pre => At_Place in 1 .. Count (D, Workspace);

   function Focus
     (D         : Display;
      Workspace : Workspace_Number)
      return Position;
   --  The position of the workspace's focused window, or 0 if it has
   --  none.

   function Focused (D : Display) return Window_Count;
   --  The focused window of the shown workspace, or 0.

   function Contains
     (D      : Display;
      Window : Window_Index)
      return Boolean;

   function Workspace_Of
     (D      : Display;
      Window : Window_Index)
      return Workspace_Number
     with Pre => Contains (D, Window);

   function Position_Of
     (D      : Display;
      Window : Window_Index)
      return Position
     with Pre => Contains (D, Window);

   function Is_Shown
     (D      : Display;
      Window : Window_Index)
      return Boolean
   is (Contains (D, Window) and then Workspace_Of (D, Window) = Shown (D));
   --  True if Window is on the shown workspace. The layout decides
   --  whether it is drawn.

   function Layout_Of
     (D         : Display;
      Workspace : Workspace_Number)
      return Name;

   function Parameter
     (D         : Display;
      Workspace : Workspace_Number;
      Key       : Name;
      Default   : Integer)
      return Integer;
   --  The workspace's parameter Key, or Default if it has none.

   function Parameter_Count
     (D         : Display;
      Workspace : Workspace_Number)
      return Natural;
   --  How many parameters the workspace has: the scripts are given
   --  them all (ADR 0065, section 2).

   function Parameter_Key
     (D         : Display;
      Workspace : Workspace_Number;
      Index     : Positive)
      return Name
     with Pre => Index <= Parameter_Count (D, Workspace);

   function Parameter_Value
     (D         : Display;
      Workspace : Workspace_Number;
      Index     : Positive)
      return Integer
     with Pre => Index <= Parameter_Count (D, Workspace);
   --  The workspace's parameter Index, in the order they were set.

   procedure Add
     (D      : in out Display;
      Window : Window_Index)
     with Pre  => not Contains (D, Window),
          Post => Contains (D, Window) and then Focused (D) = Window;
   --  Put Window on the shown workspace, in front of its focused window,
   --  and focus it.

   procedure Remove
     (D      : in out Display;
      Window : Window_Index)
     with Post => not Contains (D, Window);
   --  Take Window off its workspace. If it had the focus there, the
   --  window after it takes it, or else the one before.

   procedure Set_Focus
     (D      : in out Display;
      Window : Window_Index);
   --  Focus Window, if it is on the shown workspace.

   procedure View
     (D         : in out Display;
      Workspace : Workspace_Number);
   --  Show Workspace.

   procedure Write_Display
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : Display);
   --  Write D as trellis's handover state has it from format 7 (#1479):
   --  for each workspace, the number of its windows and their indices,
   --  its focus, its layout, and the number of its parameters and their
   --  keys and values; then the shown workspace. Only the windows there
   --  are are written, so the format doesn't change with Max_Windows.

   procedure Read_Display
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display);
   --  Read what Write_Display wrote.

   procedure Read_Display_6
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display);
   --  Read a Display as format 6 wrote it, with its default 'Write, when
   --  each workspace's list had Trellis_Layout.Old_Max_Windows slots and
   --  every parameter slot was written.
   --
   --  Both raise Constraint_Error if a count, window, focus, name or
   --  workspace is out of range, or a window is on two workspaces or
   --  twice on one.

   -------------
   -- Actions --
   -------------

   type Action_Kind is
     (No_Action,
      Focus_Next, Focus_Previous, Focus_Master,
      Swap_Next, Swap_Previous, Swap_Master,
      View, Shift_To,
      Next_Layout, Set_Layout,
      Set_Parameter, Adjust,
      Close, New_Terminal, Reload, Pass, Sign_Out, Text_Mode);
   --  ADR 0059, section 4. No_Action is a chord that is bound to nothing
   --  here: it goes to the focused window, as Pass does. Sign_Out and
   --  Text_Mode ask the console to end the session signed in at it, and
   --  to move back onto the screen (#1715): during a session on the
   --  display, the console has no window of its own, and sees no key.

   subtype Server_Action is Action_Kind range Close .. Text_Mode;
   --  The actions that Apply leaves to the server.

   type Action is
      record
         Kind      : Action_Kind := No_Action;
         Workspace : Workspace_Number := 1;
         --  View and Shift_To's workspace.
         Layout    : Name;
         --  Set_Layout's layout.
         Key       : Name;
         --  Set_Parameter and Adjust's parameter.
         Value     : Integer := 0;
         --  Set_Parameter's value, or Adjust's step.
         Default   : Integer := 0;
         Low       : Integer := Integer'First;
         High      : Integer := Integer'Last;
         --  Adjust starts from Default if the parameter has no value,
         --  and keeps it in Low .. High.
      end record;

   procedure Apply
     (D       : in out Display;
      Item    : Action;
      Layouts : Name_Array);
   --  Do Item to the shown workspace, or to Item.Workspace. Layouts are
   --  the layouts there are, in Next_Layout's order: Set_Layout of any
   --  other does nothing. A Server_Action, or No_Action, changes nothing.

   procedure Keep_Layouts
     (D       : in out Display;
      Layouts : Name_Array);
   --  Give each workspace whose layout isn't one of Layouts the first of
   --  them (ADR 0068, section 3): a user's own layout leaves with their
   --  overrides, and so does a layout that a reload no longer finds.
   --  Nothing changes if Layouts is empty.

   function Fixed_Action
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32)
      return Action;
   --  The chords that no script binds (ADR 0068, section 5): Sign_Out for
   --  Shift+Ctrl+Alt+Q, Reload for Ctrl+Alt+Q and Text_Mode for
   --  Ctrl+Alt+D, the way off the display and back from a script that
   --  has gone wrong. No_Action for any other key.

   function Key_Action
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32)
      return Action;
   --  The built-in key bindings (ADR 0059, section 4): the action of the
   --  key Code, typed with the modifiers State (Rose.Keys), or No_Action
   --  if it isn't one of them. Every binding needs Control and Alt.
   --  The fixed chords (Fixed_Action) are among them.

   ------------
   -- Places --
   ------------

   type Place is
      record
         Window : Position := 0;
         --  The window's position in its workspace's list.
         Area   : Rectangle;
      end record;

   type Place_Array is array (Window_Index) of Place;

   type Places is
      record
         Items : Place_Array;
         Count : Window_Count := 0;
      end record;
   --  Where a layout puts the windows of a workspace: Items (1 .. Count).
   --  A window it doesn't place isn't shown.

   procedure Add_Place
     (Result : in out Places;
      Window : Position;
      Area   : Rectangle)
     with Pre => Result.Count < Trellis_Layout.Max_Windows;

   function Is_Valid
     (Result : Places;
      Area   : Rectangle;
      Count  : Window_Count)
      return Boolean;
   --  True if each place is of one of Count windows, no window is placed
   --  twice, each is inside Area and at least Trellis_Layout.Min_Size
   --  each way, and no two overlap (ADR 0059, section 3); and, if there
   --  are windows, at least one is placed.

   function Layout_Full
     (Area  : Rectangle;
      Count : Window_Count;
      Focus : Position)
      return Places;
   --  The focused window has Area, and no other is shown.

   function Layout_Tall
     (Area      : Rectangle;
      Count     : Window_Count;
      Ratio_Use : Integer)
      return Places;
   --  The master on the left, Ratio_Use hundredths of the width after the
   --  gutter, kept in Least_Ratio .. Most_Ratio; the others one above
   --  the other on the right, sharing the height. A gutter of
   --  Trellis_Layout.Gutter pixels separates them. No window is placed if
   --  they don't fit at Trellis_Layout.Min_Size.

   function Lay_Out
     (D         : Display;
      Workspace : Workspace_Number;
      Area      : Rectangle)
      return Places;
   --  Where Workspace's built-in layout puts its windows in Area. A
   --  layout whose places aren't valid, or that isn't built in, is
   --  replaced by Full.

private

   type Name is
      record
         Text   : String (1 .. Name_Length) := (others => ' ');
         Length : Natural range 0 .. Name_Length := 0;
      end record;

   Max_Parameters : constant := 8;

   type Parameter_Entry is
      record
         Key   : Name;
         Value : Integer := 0;
      end record;

   type Parameter_Array is array (1 .. Max_Parameters) of Parameter_Entry;

   type Window_List is array (Window_Index) of Window_Count;

   type Space is
      record
         Windows    : Window_List := (others => 0);
         Count      : Window_Count := 0;
         Focus      : Position := 0;
         Layout     : Name := (Text => "tall            ", Length => 4);
         Parameters : Parameter_Array;
         Used       : Natural range 0 .. Max_Parameters := 0;
      end record;

   type Space_Array is array (Workspace_Number) of Space;

   type Display is
      record
         Spaces    : Space_Array;
         Shown_One : Workspace_Number := 1;
      end record;

   Built_In_Layouts : constant Name_Array :=
                        ((Text => "tall            ", Length => 4),
                         (Text => "full            ", Length => 4));

end Trellis_Workspaces;
