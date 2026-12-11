with Ada.Exceptions;
with Ada.Text_IO;

with Raven;
with Raven_Library_Files;

with Rose.Keys;

with Trellis_Layout;

package body Trellis_Scripts is

   use Rose.Words;
   use Trellis_Workspaces;

   Max_Layouts : constant := 16;

   type Layout_Entry is
      record
         Key  : Name;
         Proc : Raven.Handle;
      end record;

   type Layout_Array is array (1 .. Max_Layouts) of Layout_Entry;

   type Machine is
      record
         VM           : Raven.Raven_VM;
         Live         : Boolean := False;
         Failed       : Boolean := False;
         Layouts      : Layout_Array;
         Layout_Count : Natural range 0 .. Max_Layouts := 0;
         On_Key       : Raven.Handle;
         Has_On_Key   : Boolean := False;
      end record;
   --  A Raven machine and what trellis holds of it: the layouts its
   --  scripts defined, and its on-key. Failed is a load that went wrong.

   Current : Machine;
   --  The machine in use, if it is Live.

   Pending : Machine;
   --  The machine being loaded, between Start_Load and Finish_Load.

   type Call_Mode is (Idle, Loading, Laying_Out, Taking_Key);

   Mode : Call_Mode := Idle;
   --  What the machine is running, which says which of trellis's
   --  procedures a script may call: define-layout while it loads, and
   --  the actions inside on-key.

   State : Display;
   --  The display that the state procedures read during a call.

   Collected : Key_Result;
   --  The actions on-key has asked for so far.

   Budget : Positive := Default_Budget;

   Handler : Report_Handler;

   Max_Names : constant := 16;

   Layout_Names : Name_Array (1 .. Max_Names);
   Name_Count   : Natural range 0 .. Max_Names := 0;
   --  The setting layouts, or none for the default.

   Quiet : Boolean := False;
   --  While trellis looks for on-key, which a machine without a keys
   --  script lacks: what Raven says about it isn't an error.

   --  What a script writes goes to standard output, and what Raven
   --  says is wrong goes to the report, a line at a time.

   Line_Length : constant := 200;

   type Script_IO is new Raven.IO_Interface with
      record
         Output      : String (1 .. Line_Length);
         Output_Last : Natural := 0;
         Error       : String (1 .. Line_Length);
         Error_Last  : Natural := 0;
      end record;

   overriding procedure Put
     (This : in out Script_IO;
      Ch   : Wide_Wide_Character);

   overriding procedure Put_Error
     (This : in out Script_IO;
      Ch   : Wide_Wide_Character);

   overriding procedure Get
     (This      : in out Script_IO;
      Ch        : out Wide_Wide_Character;
      Available : out Boolean);

   IO : aliased Script_IO;

   procedure Act (Item : Action);
   --  Collect Item, if the machine is running on-key.

   procedure Bind (VM : Raven.Raven_VM);
   --  Give VM trellis's procedures.

   procedure Call_Layout
     (M      : in out Machine;
      Index  : Positive;
      D      : Display;
      Area   : Rectangle;
      Count  : Window_Count;
      Result : out Places;
      Ok     : out Boolean);
   --  Call M's layout Index for Count windows on Area, and check its
   --  places. If it fails, report why, and Ok is False.

   procedure Discard (M : in out Machine);
   --  Give back M's handles and close its machine.

   function Find_Layout
     (M   : Machine;
      Key : Name)
      return Natural;
   --  The index of M's layout Key, or 0.

   function Integer_In
     (VM    : Raven.Raven_VM;
      Index : Raven.Slot_Index)
      return Integer;
   --  The integer in slot Index, or a Scheme error.

   function Name_In
     (VM    : Raven.Raven_VM;
      Index : Raven.Slot_Index)
      return Name;
   --  The name, a symbol or a string, in slot Index, or a Scheme error.

   procedure Proc_Adjust (VM : Raven.Raven_VM);
   procedure Proc_Close (VM : Raven.Raven_VM);
   procedure Proc_Define_Layout (VM : Raven.Raven_VM);
   procedure Proc_Focus_Master (VM : Raven.Raven_VM);
   procedure Proc_Focus_Next (VM : Raven.Raven_VM);
   procedure Proc_Focus_Previous (VM : Raven.Raven_VM);
   procedure Proc_Focused_Window (VM : Raven.Raven_VM);
   procedure Proc_Layout (VM : Raven.Raven_VM);
   procedure Proc_Layout_Name (VM : Raven.Raven_VM);
   procedure Proc_New_Terminal (VM : Raven.Raven_VM);
   procedure Proc_Next_Layout (VM : Raven.Raven_VM);
   procedure Proc_Parameter (VM : Raven.Raven_VM);
   procedure Proc_Pass (VM : Raven.Raven_VM);
   procedure Proc_Reload (VM : Raven.Raven_VM);
   procedure Proc_Set_Layout (VM : Raven.Raven_VM);
   procedure Proc_Set_Parameter (VM : Raven.Raven_VM);
   procedure Proc_Shift_To (VM : Raven.Raven_VM);
   procedure Proc_Swap_Master (VM : Raven.Raven_VM);
   procedure Proc_Swap_Next (VM : Raven.Raven_VM);
   procedure Proc_Swap_Previous (VM : Raven.Raven_VM);
   procedure Proc_View (VM : Raven.Raven_VM);
   procedure Proc_Window_Count (VM : Raven.Raven_VM);
   procedure Proc_Window_Count_Of (VM : Raven.Raven_VM);
   procedure Proc_Workspace (VM : Raven.Raven_VM);
   --  Trellis's procedures, by their Scheme names.

   procedure Read_Places
     (VM     : Raven.Raven_VM;
      Count  : Window_Count;
      Result : out Places;
      Ok     : out Boolean);
   --  The places in slot 1: a list of (index x y width height), each
   --  of naturals, with no more than Count of them. Ok is False if it
   --  isn't one.

   procedure Report (Message : String);

   procedure Simple_Action
     (VM   : Raven.Raven_VM;
      Kind : Action_Kind);
   --  An action that takes no arguments.

   ---------
   -- Act --
   ---------

   procedure Act (Item : Action) is
   begin
      if Mode /= Taking_Key then
         raise Constraint_Error with "actions are for on-key";
      elsif Collected.Count = Max_Actions then
         raise Constraint_Error with "too many actions";
      end if;

      Collected.Count := Collected.Count + 1;
      Collected.Actions (Collected.Count) := Item;
   end Act;

   ----------
   -- Bind --
   ----------

   procedure Bind (VM : Raven.Raven_VM) is

      type Binding is
         record
            Proc  : Raven.Foreign_Function_Handler;
            Count : Natural;
         end record;

      procedure Bind_One (Scheme_Name : String; Item : Binding);

      --------------
      -- Bind_One --
      --------------

      procedure Bind_One (Scheme_Name : String; Item : Binding) is
      begin
         VM.Bind_Foreign_Function (Scheme_Name, Item.Proc, Item.Count);
      end Bind_One;

   begin
      Bind_One ("workspace", (Proc_Workspace'Access, 0));
      Bind_One ("window-count", (Proc_Window_Count'Access, 0));
      Bind_One ("window-count-of", (Proc_Window_Count_Of'Access, 1));
      Bind_One ("focused-window", (Proc_Focused_Window'Access, 0));
      Bind_One ("layout-name", (Proc_Layout_Name'Access, 0));
      Bind_One ("parameter", (Proc_Parameter'Access, 2));

      Bind_One ("define-layout", (Proc_Define_Layout'Access, 2));
      Bind_One ("layout", (Proc_Layout'Access, 1));

      Bind_One ("focus-next", (Proc_Focus_Next'Access, 0));
      Bind_One ("focus-previous", (Proc_Focus_Previous'Access, 0));
      Bind_One ("focus-master", (Proc_Focus_Master'Access, 0));
      Bind_One ("swap-next", (Proc_Swap_Next'Access, 0));
      Bind_One ("swap-previous", (Proc_Swap_Previous'Access, 0));
      Bind_One ("swap-master", (Proc_Swap_Master'Access, 0));
      Bind_One ("view", (Proc_View'Access, 1));
      Bind_One ("shift-to", (Proc_Shift_To'Access, 1));
      Bind_One ("next-layout", (Proc_Next_Layout'Access, 0));
      Bind_One ("set-layout", (Proc_Set_Layout'Access, 1));
      Bind_One ("set-parameter", (Proc_Set_Parameter'Access, 2));
      Bind_One ("adjust", (Proc_Adjust'Access, 2));
      Bind_One ("close", (Proc_Close'Access, 0));
      Bind_One ("new-terminal", (Proc_New_Terminal'Access, 0));
      Bind_One ("reload", (Proc_Reload'Access, 0));
      Bind_One ("pass", (Proc_Pass'Access, 0));
   end Bind;

   -----------------
   -- Call_Layout --
   -----------------

   procedure Call_Layout
     (M      : in out Machine;
      Index  : Positive;
      D      : Display;
      Area   : Rectangle;
      Count  : Window_Count;
      Result : out Places;
      Ok     : out Boolean)
   is
      VM : Raven.Raven_VM renames M.VM;

      function Called return String;
      --  Which layout, and for how many windows.

      ------------
      -- Called --
      ------------

      function Called return String is
      begin
         return "layout " & Image (M.Layouts (Index).Key) & " for"
           & Natural'Image (Count) & " windows";
      end Called;

   begin
      Result := (others => <>);
      State := D;
      Mode := Laying_Out;
      VM.Set_Step_Limit (Budget);
      VM.Set_Slot (1, M.Layouts (Index).Proc);
      VM.Set_Slot (2, Area.X);
      VM.Set_Slot (3, Area.Y);
      VM.Set_Slot (4, Area.Width);
      VM.Set_Slot (5, Area.Height);
      VM.Set_Slot (6, Count);
      VM.Slot_Apply (1, 5);
      Mode := Idle;

      Read_Places (VM, Count, Result, Ok);
      if not Ok then
         Report (Called & ": not a list of (index x y width height)");
      elsif not Is_Valid (Result, Area, Count) then
         Ok := False;
         Report (Called & ": the places fail the checks");
      end if;

   exception
      when E : others =>
         Mode := Idle;
         Ok := False;
         Report (Called & ": " & Ada.Exceptions.Exception_Name (E)
                 & " " & Ada.Exceptions.Exception_Message (E));
   end Call_Layout;

   -------------
   -- Discard --
   -------------

   procedure Discard (M : in out Machine) is
   begin
      if M.Live then
         for I in 1 .. M.Layout_Count loop
            M.VM.Release (M.Layouts (I).Proc);
         end loop;
         if M.Has_On_Key then
            M.VM.Release (M.On_Key);
         end if;
         Raven.Close_VM (M.VM);
      end if;

      M.Live := False;
      M.Failed := False;
      M.Layout_Count := 0;
      M.Has_On_Key := False;
   end Discard;

   ---------------
   -- Fail_Load --
   ---------------

   procedure Fail_Load (Message : String) is
   begin
      Pending.Failed := True;
      Report (Message);
   end Fail_Load;

   -----------------
   -- Find_Layout --
   -----------------

   function Find_Layout
     (M   : Machine;
      Key : Name)
      return Natural
   is
   begin
      if M.Live then
         for I in 1 .. M.Layout_Count loop
            if M.Layouts (I).Key = Key then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Find_Layout;

   -----------------
   -- Finish_Load --
   -----------------

   procedure Finish_Load
     (D      : Display;
      Area   : Rectangle;
      Loaded : out Boolean)
   is
      use type Raven.Value_Kind;
   begin
      Loaded := False;

      if not Pending.Live or else Pending.Failed then
         Discard (Pending);
         Report
           ((if Current.Live
             then "scripts not loaded: the ones loaded before stay"
             else "scripts not loaded: the built-in layouts and keys "
             & "are used"));
         return;
      end if;

      --  on-key, if the scripts defined it.

      begin
         Quiet := True;
         Pending.VM.Set_Step_Limit (Budget);
         Pending.VM.Evaluate ("on-key");
         Quiet := False;
         if Pending.VM.Kind (1) = Raven.Procedure_Kind then
            Pending.On_Key := Pending.VM.Get_Slot (1);
            Pending.Has_On_Key := True;
         end if;
      exception
         when others =>
            Quiet := False;
      end;

      --  Each layout is tried before it is used, and left out if it
      --  fails (section 6).

      declare
         I : Positive := 1;
      begin
         while I <= Pending.Layout_Count loop
            declare
               Result : Places;
               Ok     : Boolean := True;
            begin
               for Count in Window_Count range 1 .. 3 loop
                  Call_Layout (Pending, I, D, Area, Count, Result, Ok);
                  exit when not Ok;
               end loop;

               if Ok then
                  I := I + 1;
               else
                  Report ("layout " & Image (Pending.Layouts (I).Key)
                          & " left out");
                  Pending.VM.Release (Pending.Layouts (I).Proc);
                  Pending.Layouts (I .. Pending.Layout_Count - 1) :=
                    Pending.Layouts (I + 1 .. Pending.Layout_Count);
                  Pending.Layout_Count := Pending.Layout_Count - 1;
               end if;
            end;
         end loop;
      end;

      Discard (Current);
      Current := Pending;
      Pending := (others => <>);
      Loaded := True;
   end Finish_Load;

   ---------
   -- Get --
   ---------

   overriding procedure Get
     (This      : in out Script_IO;
      Ch        : out Wide_Wide_Character;
      Available : out Boolean)
   is
      pragma Unreferenced (This);
   begin
      Ch := ' ';
      Available := False;
   end Get;

   ----------------
   -- Integer_In --
   ----------------

   function Integer_In
     (VM    : Raven.Raven_VM;
      Index : Raven.Slot_Index)
      return Integer
   is
      use type Raven.Value_Kind;
   begin
      if VM.Kind (Index) /= Raven.Integer_Kind then
         raise Constraint_Error with
           "expected an integer, not " & VM.Show_Slot (Index);
      end if;
      return VM.Get_Slot (Index);
   end Integer_In;

   ---------------
   -- Is_Loaded --
   ---------------

   function Is_Loaded return Boolean is
   begin
      return Current.Live;
   end Is_Loaded;

   -------------
   -- Lay_Out --
   -------------

   procedure Lay_Out
     (D         : Display;
      Workspace : Workspace_Number;
      Area      : Rectangle;
      Result    : out Places)
   is
      Index : constant Natural :=
                Find_Layout (Current, Layout_Of (D, Workspace));
      Ok    : Boolean;
   begin
      if Index = 0 then
         Result := Trellis_Workspaces.Lay_Out (D, Workspace, Area);
         return;
      end if;

      Call_Layout (Current, Index, D, Area, Count (D, Workspace),
                   Result, Ok);
      if not Ok then
         Result := Layout_Full (Area, Count (D, Workspace),
                                Focus (D, Workspace));
      end if;
   end Lay_Out;

   -------------
   -- Layouts --
   -------------

   function Layouts return Name_Array is
      Result : Name_Array (1 .. Max_Names);
      Last   : Natural := 0;

      procedure Take (Key : Name);

      ----------
      -- Take --
      ----------

      procedure Take (Key : Name) is
      begin
         if Key = Tall or else Key = Full
           or else Find_Layout (Current, Key) /= 0
         then
            Last := Last + 1;
            Result (Last) := Key;
         end if;
      end Take;

   begin
      if Name_Count = 0 then
         Take (Tall);
         Take (Full);
      else
         for I in 1 .. Name_Count loop
            Take (Layout_Names (I));
         end loop;
      end if;

      if Last = 0 then
         return Built_In_Layouts;
      end if;
      return Result (1 .. Last);
   end Layouts;

   -----------------
   -- Load_Script --
   -----------------

   procedure Load_Script
     (Name : String;
      Text : String)
   is
      Before : Natural;
   begin
      if not Pending.Live or else Pending.Failed then
         return;
      end if;

      Before := Pending.VM.Forms_Abandoned;
      Mode := Loading;
      Pending.VM.Set_Step_Limit (Budget);
      Pending.VM.Evaluate_Text (Name, Text);
      Mode := Idle;

      if Pending.VM.Forms_Abandoned /= Before then
         Pending.Failed := True;
         Report (Name & ": a form could not be run");
      end if;

   exception
      when E : others =>
         Mode := Idle;
         Pending.Failed := True;
         Report (Name & ": " & Ada.Exceptions.Exception_Name (E)
                 & " " & Ada.Exceptions.Exception_Message (E));
   end Load_Script;

   -------------
   -- Name_In --
   -------------

   function Name_In
     (VM    : Raven.Raven_VM;
      Index : Raven.Slot_Index)
      return Name
   is
      use type Raven.Value_Kind;

      function Checked (Text : String) return Name;

      -------------
      -- Checked --
      -------------

      function Checked (Text : String) return Name is
      begin
         if Text'Length = 0 or else Text'Length > Name_Length then
            raise Constraint_Error with
              "a name is 1 to" & Natural'Image (Name_Length)
              & " characters, not """ & Text & """";
         end if;
         return To_Name (Text);
      end Checked;

   begin
      if VM.Kind (Index) = Raven.Symbol_Kind then
         return Checked (VM.Symbol_Name (Index));
      elsif VM.Kind (Index) = Raven.String_Kind then
         declare
            Text : constant String := VM.Get_Slot (Index);
         begin
            return Checked (Text);
         end;
      else
         raise Constraint_Error with
           "expected a name, not " & VM.Show_Slot (Index);
      end if;
   end Name_In;

   ------------
   -- On_Key --
   ------------

   procedure On_Key
     (D      : Display;
      Code   : Word_32;
      State  : Word_32;
      Result : out Key_Result)
   is
      Chord : constant Word_32 := Rose.Keys.Control + Rose.Keys.Alt;
      VM    : Raven.Raven_VM renames Current.VM;
   begin
      Result := (others => <>);

      if (State and Chord) /= Chord then
         Result.Pass := True;
         return;
      end if;

      if not Current.Live or else not Current.Has_On_Key then
         declare
            Item : constant Action := Key_Action (Code, State);
         begin
            if Item.Kind = No_Action or else Item.Kind = Pass then
               Result.Pass := True;
            else
               Result.Count := 1;
               Result.Actions (1) := Item;
            end if;
         end;
         return;
      end if;

      Collected := (others => <>);
      Trellis_Scripts.State := D;
      Mode := Taking_Key;
      VM.Set_Step_Limit (Budget);
      VM.Set_Slot (1, Current.On_Key);
      VM.Set_Slot (2, Integer (Code));
      VM.Set_Slot (3, Integer (State));
      VM.Slot_Apply (1, 2);
      Mode := Idle;

      Result := Collected;
      if Result.Count = 0 then
         Result.Pass := True;
      end if;

   exception
      when E : others =>
         Mode := Idle;
         Result := (others => <>);
         Report ("on-key: " & Ada.Exceptions.Exception_Name (E)
                 & " " & Ada.Exceptions.Exception_Message (E));
   end On_Key;

   -----------------
   -- Proc_Adjust --
   -----------------

   procedure Proc_Adjust (VM : Raven.Raven_VM) is
   begin
      Act ((Kind   => Adjust,
            Key    => Name_In (VM, 1),
            Value  => Integer_In (VM, 2),
            others => <>));
      VM.Set_Slot_Nil (1);
   end Proc_Adjust;

   ----------------
   -- Proc_Close --
   ----------------

   procedure Proc_Close (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Close);
   end Proc_Close;

   ------------------------
   -- Proc_Define_Layout --
   ------------------------

   procedure Proc_Define_Layout (VM : Raven.Raven_VM) is
      use type Raven.Value_Kind;
      Key : constant Name := Name_In (VM, 1);
      At_Index : Natural;
   begin
      if Mode /= Loading then
         raise Constraint_Error with
           "define-layout: only while the scripts load";
      elsif VM.Kind (2) /= Raven.Procedure_Kind then
         raise Constraint_Error with
           "define-layout: expected a procedure, not " & VM.Show_Slot (2);
      end if;

      At_Index := Find_Layout (Pending, Key);
      if At_Index /= 0 then
         VM.Release (Pending.Layouts (At_Index).Proc);
      elsif Pending.Layout_Count = Max_Layouts then
         raise Constraint_Error with "define-layout: too many layouts";
      else
         Pending.Layout_Count := Pending.Layout_Count + 1;
         At_Index := Pending.Layout_Count;
         Pending.Layouts (At_Index).Key := Key;
      end if;

      Pending.Layouts (At_Index).Proc := VM.Get_Slot (2);
      VM.Set_Slot_Nil (1);
   end Proc_Define_Layout;

   -----------------------
   -- Proc_Focus_Master --
   -----------------------

   procedure Proc_Focus_Master (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Focus_Master);
   end Proc_Focus_Master;

   ---------------------
   -- Proc_Focus_Next --
   ---------------------

   procedure Proc_Focus_Next (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Focus_Next);
   end Proc_Focus_Next;

   -------------------------
   -- Proc_Focus_Previous --
   -------------------------

   procedure Proc_Focus_Previous (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Focus_Previous);
   end Proc_Focus_Previous;

   -------------------------
   -- Proc_Focused_Window --
   -------------------------

   procedure Proc_Focused_Window (VM : Raven.Raven_VM) is
   begin
      VM.Set_Slot (1, Focus (State, Shown (State)));
   end Proc_Focused_Window;

   -----------------
   -- Proc_Layout --
   -----------------

   procedure Proc_Layout (VM : Raven.Raven_VM) is
      Key : constant Name := Name_In (VM, 1);
      M   : constant Machine := (if Mode = Loading then Pending else Current);
      Index : constant Natural := Find_Layout (M, Key);
   begin
      if Index = 0 then
         raise Constraint_Error with "layout: no layout " & Image (Key);
      end if;
      VM.Set_Slot (1, M.Layouts (Index).Proc);
   end Proc_Layout;

   ----------------------
   -- Proc_Layout_Name --
   ----------------------

   procedure Proc_Layout_Name (VM : Raven.Raven_VM) is
   begin
      VM.Set_Slot_Symbol (1, Image (Layout_Of (State, Shown (State))));
   end Proc_Layout_Name;

   -----------------------
   -- Proc_New_Terminal --
   -----------------------

   procedure Proc_New_Terminal (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, New_Terminal);
   end Proc_New_Terminal;

   ----------------------
   -- Proc_Next_Layout --
   ----------------------

   procedure Proc_Next_Layout (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Next_Layout);
   end Proc_Next_Layout;

   --------------------
   -- Proc_Parameter --
   --------------------

   procedure Proc_Parameter (VM : Raven.Raven_VM) is
      Key     : constant Name := Name_In (VM, 1);
      Default : constant Integer := Integer_In (VM, 2);
   begin
      VM.Set_Slot (1, Parameter (State, Shown (State), Key, Default));
   end Proc_Parameter;

   ---------------
   -- Proc_Pass --
   ---------------

   procedure Proc_Pass (VM : Raven.Raven_VM) is
   begin
      if Mode /= Taking_Key then
         raise Constraint_Error with "actions are for on-key";
      end if;
      Collected.Pass := True;
      VM.Set_Slot_Nil (1);
   end Proc_Pass;

   -----------------
   -- Proc_Reload --
   -----------------

   procedure Proc_Reload (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Reload);
   end Proc_Reload;

   ---------------------
   -- Proc_Set_Layout --
   ---------------------

   procedure Proc_Set_Layout (VM : Raven.Raven_VM) is
   begin
      Act ((Kind   => Set_Layout,
            Layout => Name_In (VM, 1),
            others => <>));
      VM.Set_Slot_Nil (1);
   end Proc_Set_Layout;

   ------------------------
   -- Proc_Set_Parameter --
   ------------------------

   procedure Proc_Set_Parameter (VM : Raven.Raven_VM) is
   begin
      Act ((Kind   => Set_Parameter,
            Key    => Name_In (VM, 1),
            Value  => Integer_In (VM, 2),
            others => <>));
      VM.Set_Slot_Nil (1);
   end Proc_Set_Parameter;

   -------------------
   -- Proc_Shift_To --
   -------------------

   procedure Proc_Shift_To (VM : Raven.Raven_VM) is
      W : constant Integer := Integer_In (VM, 1);
   begin
      if W not in Workspace_Number then
         raise Constraint_Error with
           "shift-to: no workspace" & Integer'Image (W);
      end if;
      Act ((Kind => Shift_To, Workspace => W, others => <>));
      VM.Set_Slot_Nil (1);
   end Proc_Shift_To;

   ----------------------
   -- Proc_Swap_Master --
   ----------------------

   procedure Proc_Swap_Master (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Swap_Master);
   end Proc_Swap_Master;

   --------------------
   -- Proc_Swap_Next --
   --------------------

   procedure Proc_Swap_Next (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Swap_Next);
   end Proc_Swap_Next;

   ------------------------
   -- Proc_Swap_Previous --
   ------------------------

   procedure Proc_Swap_Previous (VM : Raven.Raven_VM) is
   begin
      Simple_Action (VM, Swap_Previous);
   end Proc_Swap_Previous;

   ---------------
   -- Proc_View --
   ---------------

   procedure Proc_View (VM : Raven.Raven_VM) is
      W : constant Integer := Integer_In (VM, 1);
   begin
      if W not in Workspace_Number then
         raise Constraint_Error with
           "view: no workspace" & Integer'Image (W);
      end if;
      Act ((Kind => View, Workspace => W, others => <>));
      VM.Set_Slot_Nil (1);
   end Proc_View;

   -----------------------
   -- Proc_Window_Count --
   -----------------------

   procedure Proc_Window_Count (VM : Raven.Raven_VM) is
   begin
      VM.Set_Slot (1, Count (State, Shown (State)));
   end Proc_Window_Count;

   --------------------------
   -- Proc_Window_Count_Of --
   --------------------------

   procedure Proc_Window_Count_Of (VM : Raven.Raven_VM) is
      W : constant Integer := Integer_In (VM, 1);
   begin
      if W not in Workspace_Number then
         raise Constraint_Error with
           "window-count-of: no workspace" & Integer'Image (W);
      end if;
      VM.Set_Slot (1, Count (State, W));
   end Proc_Window_Count_Of;

   --------------------
   -- Proc_Workspace --
   --------------------

   procedure Proc_Workspace (VM : Raven.Raven_VM) is
   begin
      VM.Set_Slot (1, Shown (State));
   end Proc_Workspace;

   ---------
   -- Put --
   ---------

   overriding procedure Put
     (This : in out Script_IO;
      Ch   : Wide_Wide_Character)
   is
   begin
      if Ch = Wide_Wide_Character'Val (10) then
         Ada.Text_IO.Put_Line (This.Output (1 .. This.Output_Last));
         This.Output_Last := 0;
      elsif This.Output_Last < Line_Length then
         This.Output_Last := This.Output_Last + 1;
         This.Output (This.Output_Last) :=
           (if Wide_Wide_Character'Pos (Ch) < 128
            then Character'Val (Wide_Wide_Character'Pos (Ch))
            else '?');
      end if;
   end Put;

   ---------------
   -- Put_Error --
   ---------------

   overriding procedure Put_Error
     (This : in out Script_IO;
      Ch   : Wide_Wide_Character)
   is
   begin
      if Ch = Wide_Wide_Character'Val (10) then
         if not Quiet then
            Report (This.Error (1 .. This.Error_Last));
         end if;
         This.Error_Last := 0;
      elsif This.Error_Last < Line_Length then
         This.Error_Last := This.Error_Last + 1;
         This.Error (This.Error_Last) :=
           (if Wide_Wide_Character'Pos (Ch) < 128
            then Character'Val (Wide_Wide_Character'Pos (Ch))
            else '?');
      end if;
   end Put_Error;

   -----------------
   -- Read_Places --
   -----------------

   procedure Read_Places
     (VM     : Raven.Raven_VM;
      Count  : Window_Count;
      Result : out Places;
      Ok     : out Boolean)
   is
      use type Raven.Value_Kind;

      --  Slot 1 is the rest of the list, slot 2 the rest of a place,
      --  and slot 3 one of its numbers.

      Values : array (1 .. 5) of Natural;
   begin
      Result := (others => <>);
      Ok := False;

      while VM.Kind (1) = Raven.Pair_Kind loop
         if Result.Count = Count
           or else Result.Count = Trellis_Layout.Max_Windows
         then
            return;
         end if;

         VM.Slot_Car (1, 2);
         for V of Values loop
            if VM.Kind (2) /= Raven.Pair_Kind then
               return;
            end if;
            VM.Slot_Car (2, 3);
            if VM.Kind (3) /= Raven.Integer_Kind then
               return;
            end if;
            declare
               N : constant Integer := VM.Get_Slot (3);
            begin
               if N < 0 then
                  return;
               end if;
               V := N;
            end;
            VM.Slot_Cdr (2, 2);
         end loop;

         if VM.Kind (2) /= Raven.Nil_Kind
           or else Values (1) not in Window_Index
         then
            return;
         end if;

         Add_Place (Result, Values (1),
                    (X      => Values (2),
                     Y      => Values (3),
                     Width  => Values (4),
                     Height => Values (5)));
         VM.Slot_Cdr (1, 1);
      end loop;

      Ok := VM.Kind (1) = Raven.Nil_Kind;
   end Read_Places;

   ------------
   -- Report --
   ------------

   procedure Report (Message : String) is
   begin
      if Handler = null then
         Ada.Text_IO.Put_Line ("trellis: " & Message);
      else
         Handler (Message);
      end if;
   end Report;

   ----------------
   -- Set_Budget --
   ----------------

   procedure Set_Budget (Steps : Positive) is
   begin
      Budget := Steps;
   end Set_Budget;

   ----------------------
   -- Set_Layout_Names --
   ----------------------

   procedure Set_Layout_Names (Names : String) is
      Start : Natural := 0;
   begin
      Name_Count := 0;
      --  A space or a line ends a name.

      for I in Names'Range loop
         if Names (I) > ' ' and then Start = 0 then
            Start := I;
         end if;
         if Start /= 0
           and then (I = Names'Last or else Names (I + 1) <= ' ')
         then
            if I - Start + 1 <= Name_Length and then Name_Count < Max_Names
            then
               Name_Count := Name_Count + 1;
               Layout_Names (Name_Count) := To_Name (Names (Start .. I));
            else
               Report ("layouts: left out " & Names (Start .. I));
            end if;
            Start := 0;
         end if;
      end loop;
   end Set_Layout_Names;

   ----------------
   -- Set_Report --
   ----------------

   procedure Set_Report (Handler : Report_Handler) is
   begin
      Trellis_Scripts.Handler := Handler;
   end Set_Report;

   -------------------
   -- Simple_Action --
   -------------------

   procedure Simple_Action
     (VM   : Raven.Raven_VM;
      Kind : Action_Kind)
   is
   begin
      Act ((Kind => Kind, others => <>));
      VM.Set_Slot_Nil (1);
   end Simple_Action;

   ----------------
   -- Start_Load --
   ----------------

   procedure Start_Load
     (D         : Display;
      Heap_Size : Positive := Default_Heap)
   is
   begin
      Discard (Pending);
      State := D;
      Pending.VM :=
        Raven.New_VM
          (IO             => IO'Access,
           Library_Path   => Raven_Library_Files.Library_Path,
           Heap_Size      => Heap_Size,
           Library_Source => Raven_Library_Files.Source'Access);
      Pending.Live := True;
      Bind (Pending.VM);

   exception
      when E : others =>
         Pending.Failed := True;
         Report ("scripts: no machine: "
                 & Ada.Exceptions.Exception_Name (E) & " "
                 & Ada.Exceptions.Exception_Message (E));
   end Start_Load;

end Trellis_Scripts;
