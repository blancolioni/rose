with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with Leander;
with Leander.Calls;
with Leander.Resources;

with Rose.Keys;

with Trellis_Host_Binding;
with Trellis_Layout;

package body Trellis_Scripts is

   package Binding renames Trellis_Host_Binding;

   use Ada.Strings.Unbounded;
   use Rose.Words;
   use Trellis_Workspaces;

   LF : constant Character := Character'Val (10);

   Max_Layouts : constant := 16;
   Max_Modules : constant := 32;

   Root_Module : constant String := "Trellis.Scripts";
   --  The module that imports every script, which trellis writes and
   --  loads: a handle finds the exports of its module and the modules it
   --  imports.

   On_Key_Name : constant String := "onKey";

   type Layout_Entry is
      record
         Key    : Name;
         Export : Binding.Layout;
      end record;

   type Layout_Array is array (1 .. Max_Layouts) of Layout_Entry;

   type Module_Array is array (1 .. Max_Modules) of Unbounded_String;

   type Machine is
      record
         Handle       : Leander.Handle;
         Live         : Boolean := False;
         Failed       : Boolean := False;
         Modules      : Module_Array;
         Module_Count : Natural range 0 .. Max_Modules := 0;
         Layouts      : Layout_Array;
         Layout_Count : Natural range 0 .. Max_Layouts := 0;
         On_Key       : Binding.OnKey;
         Has_On_Key   : Boolean := False;
      end record;
   --  A Leander handle and what trellis holds of it: the modules the
   --  scripts named, the layouts they export, and their onKey. Failed is
   --  a load that went wrong.

   Current : Machine;
   --  The handle in use, if it is Live.

   Pending : Machine;
   --  The handle being loaded, between Start_Load and Finish_Load.

   Budget : Positive := Default_Budget;

   Handler : Report_Handler;

   Max_Names : constant := 16;

   Layout_Names : Name_Array (1 .. Max_Names);
   Name_Count   : Natural range 0 .. Max_Names := 0;
   --  The setting layouts, or none for the default.

   procedure Call_Layout
     (M         : Machine;
      Index     : Positive;
      D         : Display;
      Workspace : Workspace_Number;
      Area      : Rectangle;
      Count     : Window_Count;
      Result    : out Places;
      Ok        : out Boolean);
   --  Call the layout M.Layouts (Index) for Count windows on Area, with
   --  Workspace's parameters and focused window, and check its places.
   --  Ok is False, and the failure reported, if it fails.

   function Checked_Name (Text : String) return Name;
   --  Text as a name, or Constraint_Error if it can't be one.

   procedure Discard (M : in out Machine);

   function Failure (E : Ada.Exceptions.Exception_Occurrence) return String
   is (Ada.Exceptions.Exception_Name (E) & " "
       & Ada.Exceptions.Exception_Message (E));

   function Find_Layout
     (M   : Machine;
      Key : Name)
      return Natural;
   --  The index of M's layout Key, or 0 if it has none.

   function Is_Absent (E : Ada.Exceptions.Exception_Occurrence)
                       return Boolean
   is (Ada.Strings.Fixed.Index
         (Ada.Exceptions.Exception_Message (E), "no foreign export") = 1);
   --  Whether Find failed for want of the export, not for its type.

   function Parameters_Of
     (D         : Display;
      Workspace : Workspace_Number)
      return Binding.Parameters;
   --  Workspace's parameters, as a script is given them.

   procedure Report (Message : String);

   procedure Report_Diagnostics (Items : Leander.Diagnostic_Array);
   --  What Leander says about the scripts: each is a line, which names
   --  the script by the Name it was loaded with.

   procedure Use_Budget (M : Machine);

   -----------------
   -- Call_Layout --
   -----------------

   procedure Call_Layout
     (M         : Machine;
      Index     : Positive;
      D         : Display;
      Workspace : Workspace_Number;
      Area      : Rectangle;
      Count     : Window_Count;
      Result    : out Places;
      Ok        : out Boolean)
   is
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
      Ok := False;
      Use_Budget (M);

      declare
         Placed : constant Binding.Place_Array :=
                    Binding.Call
                      (M.Handle, M.Layouts (Index).Export,
                       Parameters_Of (D, Workspace),
                       Focus (D, Workspace),
                       Area.X, Area.Y, Area.Width, Area.Height, Count);
      begin
         if Placed'Length > Count
           or else Placed'Length > Trellis_Layout.Max_Windows
         then
            Report (Called & ": more places than windows");
            return;
         end if;

         for P of Placed loop
            if P.F1 not in Window_Index
              or else P.F2 < 0 or else P.F3 < 0
              or else P.F4 < 0 or else P.F5 < 0
            then
               Report (Called & ": a place out of range");
               return;
            end if;
            Add_Place (Result, P.F1,
                       (X      => P.F2,
                        Y      => P.F3,
                        Width  => P.F4,
                        Height => P.F5));
         end loop;
      end;

      if not Is_Valid (Result, Area, Count) then
         Report (Called & ": the places fail the checks");
         return;
      end if;
      Ok := True;

   exception
      when E : others =>
         Ok := False;
         Report (Called & ": " & Failure (E));
   end Call_Layout;

   ------------------
   -- Checked_Name --
   ------------------

   function Checked_Name (Text : String) return Name is
   begin
      if Text'Length = 0 or else Text'Length > Name_Length then
         raise Constraint_Error with
           "a name is 1 to" & Natural'Image (Name_Length)
           & " characters, not """ & Text & """";
      end if;
      return To_Name (Text);
   end Checked_Name;

   -------------
   -- Discard --
   -------------

   procedure Discard (M : in out Machine) is
   begin
      if M.Live then
         M.Handle.Close;
      end if;
      M := (others => <>);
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
      procedure Not_Loaded;
      --  Report that the load failed, and drop the new handle.

      ----------------
      -- Not_Loaded --
      ----------------

      procedure Not_Loaded is
      begin
         Discard (Pending);
         Report
           ((if Current.Live
             then "scripts not loaded: the ones loaded before stay"
             else "scripts not loaded: the built-in layouts and keys "
             & "are used"));
      end Not_Loaded;

   begin
      Loaded := False;

      if not Pending.Live or else Pending.Failed then
         Not_Loaded;
         return;
      end if;

      --  The module that imports every script, so that the handle finds
      --  all their exports.

      declare
         Text : Unbounded_String :=
                  To_Unbounded_String ("module " & Root_Module & " where"
                                       & LF);
      begin
         for I in 1 .. Pending.Module_Count loop
            Append (Text, "import " & Pending.Modules (I) & LF);
         end loop;
         if Pending.Handle.Supply (To_String (Text), Origin => "trellis")
           /= Root_Module
         then
            raise Program_Error with "trellis's own module has no name";
         end if;
      end;

      Use_Budget (Pending);

      declare
         Diagnostics : constant Leander.Diagnostic_Array :=
                         Pending.Handle.Load_Supplied (Root_Module);
      begin
         Report_Diagnostics (Diagnostics);
         if Leander.Has_Errors (Diagnostics) then
            Not_Loaded;
            return;
         end if;
      end;

      --  The layouts it exports, under names trellis can keep.

      declare
         Names : constant Binding.Name_Array :=
                   Binding.Layout_Names (Pending.Handle);
      begin
         for Item of Names loop
            declare
               Text : constant String := To_String (Item);
            begin
               if Text'Length = 0 or else Text'Length > Name_Length then
                  Report ("layout " & Text & " left out: a name is 1 to"
                          & Natural'Image (Name_Length) & " characters");
               elsif Pending.Layout_Count = Max_Layouts then
                  Report ("layout " & Text & " left out: more than"
                          & Natural'Image (Max_Layouts) & " layouts");
               else
                  Pending.Layout_Count := Pending.Layout_Count + 1;
                  Pending.Layouts (Pending.Layout_Count) :=
                    (Key    => To_Name (Text),
                     Export => Binding.Find_Layout (Pending.Handle, Text));
               end if;
            end;
         end loop;
      end;

      --  A layout named in the setting layouts, or onKey, that is
      --  exported with the wrong type fails the load (section 6).

      for I in 1 .. Name_Count loop
         if Find_Layout (Pending, Layout_Names (I)) = 0 then
            begin
               declare
                  Found : constant Binding.Layout :=
                            Binding.Find_Layout
                              (Pending.Handle, Image (Layout_Names (I)));
                  pragma Unreferenced (Found);
               begin
                  null;
               end;
            exception
               when E : Leander.Calls.Export_Error =>
                  if not Is_Absent (E) then
                     Report ("layout " & Image (Layout_Names (I)) & ": "
                             & Ada.Exceptions.Exception_Message (E));
                     Not_Loaded;
                     return;
                  end if;
            end;
         end if;
      end loop;

      begin
         Pending.On_Key := Binding.Find_OnKey (Pending.Handle, On_Key_Name);
         Pending.Has_On_Key := True;
      exception
         when E : Leander.Calls.Export_Error =>
            if not Is_Absent (E) then
               Report (On_Key_Name & ": "
                       & Ada.Exceptions.Exception_Message (E));
               Not_Loaded;
               return;
            end if;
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
                  Call_Layout (Pending, I, D, Shown (D), Area, Count,
                               Result, Ok);
                  exit when not Ok;
               end loop;

               if Ok then
                  I := I + 1;
               else
                  Report ("layout " & Image (Pending.Layouts (I).Key)
                          & " left out");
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

   exception
      when E : others =>
         Report ("scripts: " & Failure (E));
         Not_Loaded;
   end Finish_Load;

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

      Call_Layout (Current, Index, D, Workspace, Area,
                   Count (D, Workspace), Result, Ok);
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
   begin
      if not Pending.Live or else Pending.Failed then
         return;
      end if;

      declare
         Module : constant String :=
                    Pending.Handle.Supply (Text, Origin => Name);
      begin
         if Module = "" then
            Fail_Load (Name & ": not a module: it has no module header");
            return;
         elsif Module = Root_Module then
            Fail_Load (Name & ": the module " & Module & " is trellis's");
            return;
         end if;

         for I in 1 .. Pending.Module_Count loop
            if Pending.Modules (I) = Module then
               Fail_Load (Name & ": another script is the module "
                          & Module);
               return;
            end if;
         end loop;

         if Pending.Module_Count = Max_Modules then
            Fail_Load (Name & ": more than" & Natural'Image (Max_Modules)
                       & " scripts");
            return;
         end if;

         Pending.Module_Count := Pending.Module_Count + 1;
         Pending.Modules (Pending.Module_Count) :=
           To_Unbounded_String (Module);
      end;

   exception
      when E : others =>
         Fail_Load (Name & ": " & Failure (E));
   end Load_Script;

   ------------
   -- On_Key --
   ------------

   procedure On_Key
     (D      : Display;
      Code   : Word_32;
      State  : Word_32;
      Result : out Key_Result)
   is
      Chord : constant Word_32 :=
                Word_32 (Rose.Keys.Control) + Word_32 (Rose.Keys.Alt);
      W     : constant Workspace_Number := Shown (D);
   begin
      Result := (others => <>);

      if (State and Chord) /= Chord then
         Result.Pass := True;
         return;
      end if;

      --  The fixed chords are never the script's, so that a keys that
      --  leaves them out, or fails, can't take away the way off the
      --  display (ADR 0068, section 5).

      declare
         Fixed : constant Action := Fixed_Action (Code, State);
      begin
         if Fixed.Kind /= No_Action then
            Result.Count := 1;
            Result.Actions (1) := Fixed;
            return;
         end if;
      end;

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

      Use_Budget (Current);

      declare
         Given : constant Binding.Action_Array :=
                   Binding.Call
                     (Current.Handle, Current.On_Key,
                      Parameters_Of (D, W), W, Image (Layout_Of (D, W)),
                      Count (D, W), Focus (D, W),
                      Integer (Code), Integer (State));
      begin
         for A of Given loop
            if A.F1 = Action_Kind'Pos (Pass) then
               Result.Pass := True;
            elsif A.F1 not in Action_Kind'Pos (Focus_Next)
                              .. Action_Kind'Pos (Text_Mode)
            then
               raise Constraint_Error with
                 "no action has the code" & Integer'Image (A.F1);
            elsif Result.Count = Max_Actions then
               raise Constraint_Error with "more than"
                 & Natural'Image (Max_Actions) & " actions";
            else
               declare
                  Kind : constant Action_Kind := Action_Kind'Val (A.F1);
                  Item : Action := (Kind => Kind, others => <>);
               begin
                  case Kind is
                     when View | Shift_To =>
                        if A.F3 not in Workspace_Number then
                           raise Constraint_Error with
                             Action_Kind'Image (Kind) & ": no workspace"
                             & Integer'Image (A.F3);
                        end if;
                        Item.Workspace := A.F3;
                     when Set_Layout =>
                        Item.Layout := Checked_Name (To_String (A.F2));
                     when Set_Parameter | Adjust =>
                        Item.Key := Checked_Name (To_String (A.F2));
                        Item.Value := A.F3;
                     when others =>
                        null;
                  end case;
                  Result.Count := Result.Count + 1;
                  Result.Actions (Result.Count) := Item;
               end;
            end if;
         end loop;
      end;

      if Result.Count = 0 then
         Result.Pass := True;
      end if;

   exception
      when E : others =>
         Result := (others => <>);
         Report (On_Key_Name & ": " & Failure (E));
   end On_Key;

   -------------------
   -- Parameters_Of --
   -------------------

   function Parameters_Of
     (D         : Display;
      Workspace : Workspace_Number)
      return Binding.Parameters
   is
      Result : Binding.Parameters (1 .. Parameter_Count (D, Workspace));
   begin
      for I in Result'Range loop
         Result (I) :=
           (F1 => To_Unbounded_String
                    (Image (Parameter_Key (D, Workspace, I))),
            F2 => Parameter_Value (D, Workspace, I));
      end loop;
      return Result;
   end Parameters_Of;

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

   ------------------------
   -- Report_Diagnostics --
   ------------------------

   procedure Report_Diagnostics (Items : Leander.Diagnostic_Array) is
   begin
      for Item of Items loop
         declare
            Where : constant String :=
                      To_String (Item.Position.File)
                      & (if Item.Position.Line = 0 then ""
                         else ":" & Ada.Strings.Fixed.Trim
                           (Natural'Image (Item.Position.Line),
                            Ada.Strings.Left)
                         & ":" & Ada.Strings.Fixed.Trim
                           (Natural'Image (Item.Position.Column),
                            Ada.Strings.Left));
         begin
            Report ((if Where = "" then "" else Where & ": ")
                    & (if Item.Is_Warning then "warning: " else "")
                    & To_String (Item.Message));
         end;
      end loop;
   end Report_Diagnostics;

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

   ----------------
   -- Start_Load --
   ----------------

   procedure Start_Load
     (D            : Display;
      Heap_Size    : Positive := Default_Heap;
      Library_Path : String := "")
   is
      pragma Unreferenced (D);
   begin
      Discard (Pending);

      if Library_Path /= "" then
         Leander.Resources.Set_Resource_Path
           ((if Library_Path (Library_Path'Last) = '/'
             then Library_Path
             else Library_Path & "/"));
      end if;

      --  Trellis reports what Leander finds (Report_Diagnostics). What
      --  an earlier load supplied isn't one of these scripts, and the
      --  handle in use keeps the modules it has.

      Pending.Handle := Leander.Create (Heap_Size);
      Pending.Live := True;
      Pending.Handle.Set_Echo (False);
      Pending.Handle.Withdraw_All;

   exception
      when E : others =>
         Pending.Failed := True;
         Report ("scripts: no handle: " & Failure (E));
   end Start_Load;

   ----------------
   -- Use_Budget --
   ----------------

   procedure Use_Budget (M : Machine) is
   begin
      M.Handle.Set_Step_Limit (Leander.Step_Count (Budget));
   end Use_Budget;

end Trellis_Scripts;
