with Rose.Words;

with Trellis_Workspaces;

package Trellis_Scripts is

   --  Trellis's layouts and key bindings as Scheme procedures, in one
   --  Raven machine (ADR 0059, sections 2, 3, 4 and 6; #1475). It
   --  reads no settings and draws nothing: the server hands it the
   --  scripts' text and the state, and applies what it answers. So it
   --  is tested on the host ("make test-surfaces").
   --
   --  Trellis gives the machine numbers, symbols and lists, and no
   --  foreign values (section 2). The procedures it gives the scripts
   --  are:
   --
   --  * the state: (workspace), (window-count), (window-count-of w),
   --    (focused-window), (layout-name) and (parameter name default);
   --
   --  * (define-layout name procedure), while the scripts are loading,
   --    and (layout name), which gives a layout defined so;
   --
   --  * the actions of section 4, inside on-key: (focus-next),
   --    (focus-previous), (focus-master), (swap-next), (swap-previous),
   --    (swap-master), (view w), (shift-to w), (next-layout),
   --    (set-layout name), (set-parameter name value), (adjust name by),
   --    (close), (new-terminal), (reload) and (pass).
   --
   --  A name is a symbol or a string, of at most
   --  Trellis_Workspaces.Name_Length characters.

   type Report_Handler is access procedure (Message : String);

   procedure Set_Report (Handler : Report_Handler);
   --  Where errors go, a line at a time (section 6): what Raven says
   --  is wrong with a script, and what trellis says about a load or a
   --  call that failed. Until this is called, they go to standard
   --  output. What a script writes itself goes to standard output.

   Default_Budget : constant := 1_000_000;

   procedure Set_Budget (Steps : Positive);
   --  The instructions that a call may take, and each form of a script
   --  while it loads: the setting scripts/budget.

   Default_Heap : constant := 65_536;
   --  Raven's default: the setting scripts/heap, in cells.

   -------------
   -- Loading --
   -------------

   --  The scripts are loaded into a new machine, and the one in use
   --  stays until the new one has loaded (section 6):
   --
   --     Start_Load (D, Heap);
   --     Load_Script ("scripts/library/layouts", Text);
   --     ...
   --     Finish_Load (D, Area, Loaded);

   procedure Start_Load
     (D            : Trellis_Workspaces.Display;
      Heap_Size    : Positive := Default_Heap;
      Library_Path : String := "");
   --  Make the new machine, with Raven's library and trellis's
   --  procedures. Raven reads its library from Library_Path, or if it is
   --  empty, from where it is installed: on Rose, //library/language-raven,
   --  which the library role Language.Raven_Library gives (ADR 0062).

   procedure Load_Script
     (Name : String;
      Text : String);
   --  Evaluate every form of Text in the new machine. Name is what an
   --  error says the form came from. A form that raises, or that Raven
   --  gives up on, fails the load, and the scripts after it are not
   --  read.

   procedure Finish_Load
     (D      : Trellis_Workspaces.Display;
      Area   : Trellis_Workspaces.Rectangle;
      Loaded : out Boolean);
   --  If every script loaded, try each layout for 1, 2 and 3 windows
   --  on Area, leave out and report each that fails, and use the new
   --  machine in place of the one in use. Otherwise report it, and go
   --  on with the machine in use, or with the built-ins if there is
   --  none.

   procedure Fail_Load (Message : String);
   --  Report Message, and fail the load that has started, as a script
   --  that fails to load does: for a script that couldn't be read.

   function Is_Loaded return Boolean;
   --  True if a machine is in use.

   procedure Set_Layout_Names (Names : String);
   --  The setting layouts: names, separated by spaces or lines, in
   --  Next_Layout's order. Empty is "tall full".

   function Layouts return Trellis_Workspaces.Name_Array;
   --  The names of Set_Layout_Names that are layouts, built in or
   --  defined by the machine in use, in their order. If none of them
   --  is, the built-in layouts.

   -----------
   -- Calls --
   -----------

   procedure Lay_Out
     (D         : Trellis_Workspaces.Display;
      Workspace : Trellis_Workspaces.Workspace_Number;
      Area      : Trellis_Workspaces.Rectangle;
      Result    : out Trellis_Workspaces.Places);
   --  Where Workspace's layout puts its windows in Area: the machine's
   --  layout of that name, called as (layout x y width height count),
   --  or else the built-in one (Trellis_Workspaces.Lay_Out). A layout
   --  that fails, by an error, the budget, or places that fail the
   --  checks, is reported, and Full is used in its place.

   Max_Actions : constant := 16;

   type Action_Array is
     array (1 .. Max_Actions) of Trellis_Workspaces.Action;

   type Key_Result is
      record
         Actions : Action_Array;
         Count   : Natural range 0 .. Max_Actions := 0;
         Pass    : Boolean := False;
      end record;
   --  What a key does: Actions (1 .. Count), in the order on-key asked
   --  for them, and whether the key goes on to the focused window.

   procedure On_Key
     (D      : Trellis_Workspaces.Display;
      Code   : Rose.Words.Word_32;
      State  : Rose.Words.Word_32;
      Result : out Key_Result);
   --  The actions of the key Code with the modifiers State (Rose.Keys).
   --  A key without both Control and Alt passes. The machine's on-key
   --  is called as (on-key code modifiers) if it has one, and the
   --  built-in bindings (Trellis_Workspaces.Key_Action) are used if it
   --  hasn't. A chord that on-key does nothing with passes, as does one
   --  that asks for (pass). On-key that fails is reported, does
   --  nothing, and doesn't pass.

end Trellis_Scripts;
