with Rose.Words;

with Trellis_Workspaces;

package Trellis_Scripts is

   --  Trellis's layouts and key bindings as Haskell modules, run by
   --  Leander in one handle (ADR 0065; ADR 0059, sections 3, 4 and 6). It
   --  reads no settings and draws nothing: the server hands it the
   --  scripts' text and the state, and applies what it answers. So it can be
   --  tested on the host; its tests left the core with #2294.
   --
   --  Each script is a module, which names itself, and is given to
   --  Leander as that module's source: the scripts import each other by
   --  name, and Leander's library, where the module Trellis is what they
   --  are written against. Trellis calls their foreign exports through
   --  the binding of Trellis.Host, which says their types:
   --
   --  * each layout is an export of type Layout, under its name;
   --
   --  * the key bindings are the export onKey, of type OnKey.
   --
   --  Trellis passes the state in, and a call gives its answer back as
   --  data: places, or actions by their codes (ADR 0065, section 4). A
   --  name is at most Trellis_Workspaces.Name_Length characters.

   type Report_Handler is access procedure (Message : String);

   procedure Set_Report (Handler : Report_Handler);
   --  Where errors go, a line at a time (section 6): what Leander says
   --  is wrong with a script, and what trellis says about a load or a
   --  call that failed. Until this is called, they go to standard
   --  output.

   Default_Budget : constant := 200_000;
   --  About ten times the most steps an installed script takes in a
   --  call: 19,910, grid on 64 windows, measured on the host (#1505).
   --  A key takes 1,536 at most.

   procedure Set_Budget (Steps : Positive);
   --  The steps of Leander's machine that a call may take: the setting
   --  scripts/budget.

   Default_Heap : constant := 131_072;
   --  The setting scripts/heap: the cells of the handle's machine.
   --  About twice the smallest that loads and runs the installed
   --  scripts, about 57,000 cells, rounded up to a power of two
   --  (#1505).

   -------------
   -- Loading --
   -------------

   --  The scripts are loaded into a new handle, and the one in use stays
   --  until the new one has loaded (section 6):
   --
   --     Start_Load (D, Heap);
   --     Load_Script ("scripts/library/layouts", Text);
   --     ...
   --     Finish_Load (D, Area, Loaded);

   procedure Start_Load
     (D            : Trellis_Workspaces.Display;
      Heap_Size    : Positive := Default_Heap;
      Library_Path : String := "");
   --  Make the new handle, of Heap_Size cells. Leander finds its library,
   --  the Prelude, Trellis and Trellis.Host among it, in
   --  Library_Path/modules, or if Library_Path is empty, where
   --  Leander.Resources says: on Rose, //library/language-leander, which
   --  the library role Language.Leander_Library gives (ADR 0062).

   procedure Load_Script
     (Name : String;
      Text : String);
   --  Give Leander Text as the source of the module it names, which the
   --  load will compile. Name is what an error says the source is. Text
   --  without a module header, or with the module name of a script given
   --  before it, fails the load. Nothing is compiled until Finish_Load.

   procedure Finish_Load
     (D      : Trellis_Workspaces.Display;
      Area   : Trellis_Workspaces.Rectangle;
      Loaded : out Boolean);
   --  Compile the scripts, find their layouts and onKey, try each layout
   --  for 1, 2 and 3 windows on Area, leave out and report each that
   --  fails, and use the new handle in place of the one in use. If a
   --  script doesn't compile, or an export that trellis calls has the
   --  wrong type, report it, and go on with the handle in use, or with
   --  the built-ins if there is none.

   procedure Fail_Load (Message : String);
   --  Report Message, and fail the load that has started, as a script
   --  that fails to compile does: for a script that couldn't be read.

   function Is_Loaded return Boolean;
   --  True if a handle is in use.

   procedure Set_Layout_Names (Names : String);
   --  The setting layouts: names, separated by spaces or lines, in
   --  Next_Layout's order. Empty is "tall full".

   function Layouts return Trellis_Workspaces.Name_Array;
   --  The names of Set_Layout_Names that are layouts, built in or
   --  exported by the handle in use, in their order. If none of them
   --  is, the built-in layouts.

   -----------
   -- Calls --
   -----------

   procedure Lay_Out
     (D         : Trellis_Workspaces.Display;
      Workspace : Trellis_Workspaces.Workspace_Number;
      Area      : Trellis_Workspaces.Rectangle;
      Result    : out Trellis_Workspaces.Places);
   --  Where Workspace's layout puts its windows in Area: the export of
   --  that name, given the workspace's parameters, its focused window,
   --  Area and the number of windows, or else the built-in one
   --  (Trellis_Workspaces.Lay_Out). A layout that fails, by an error,
   --  the budget, or places that fail the checks, is reported, and Full
   --  is used in its place.

   Max_Actions : constant := 16;

   type Action_Array is
     array (1 .. Max_Actions) of Trellis_Workspaces.Action;

   type Key_Result is
      record
         Actions : Action_Array;
         Count   : Natural range 0 .. Max_Actions := 0;
         Pass    : Boolean := False;
      end record;
   --  What a key does: Actions (1 .. Count), in the order onKey gave
   --  them, and whether the key goes on to the focused window.

   procedure On_Key
     (D      : Trellis_Workspaces.Display;
      Code   : Rose.Words.Word_32;
      State  : Rose.Words.Word_32;
      Result : out Key_Result);
   --  The actions of the key Code with the modifiers State (Rose.Keys).
   --  A key without both Control and Alt passes. A fixed chord
   --  (Trellis_Workspaces.Fixed_Action, ADR 0068, section 5) gives its
   --  action, and nothing else is asked. Otherwise the export onKey is
   --  called with the shown workspace's parameters, its number, its
   --  layout's name, its window count and its focused window, then Code
   --  and State, if the handle in use has it, and the built-in bindings
   --  (Trellis_Workspaces.Key_Action) are used if it hasn't. A chord
   --  that onKey gives nothing for passes, as does one it gives Pass
   --  for. OnKey that fails, or gives an action trellis can't take,
   --  is reported, does nothing, and doesn't pass.

end Trellis_Scripts;
