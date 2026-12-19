with Rose.Keys;

package body Trellis_Workspaces is

   use Rose.Words;

   type Location is
      record
         Number   : Workspace_Number := 1;
         At_Place : Position := 0;
      end record;

   function Find
     (D      : Display;
      Window : Window_Index)
      return Location;
   --  Where Window is. At_Place is 0 if it is on no workspace.

   procedure Insert
     (S        : in out Space;
      Window   : Window_Index;
      At_Place : Window_Index);
   --  Put Window at At_Place in S's list, moving the windows from there
   --  on down one, and focus it.

   procedure Delete
     (S        : in out Space;
      At_Place : Window_Index);
   --  Take the window at At_Place out of S's list. If it had the focus,
   --  the window after it takes it, or else the one before.

   procedure Set
     (S     : in out Space;
      Key   : Name;
      Value : Integer);
   --  Give S's parameter Key the value Value, if there is room for it.

   function Overlap (Left, Right : Rectangle) return Boolean
   is (Left.X < Right.X + Right.Width
       and then Right.X < Left.X + Left.Width
       and then Left.Y < Right.Y + Right.Height
       and then Right.Y < Left.Y + Left.Height);

   function Clamp (Value, Low, High : Integer) return Integer
   is (Integer'Max (Low, Integer'Min (High, Value)));

   procedure Read_Number
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Low    : Integer;
      High   : Integer;
      Value  : out Integer);
   --  Read an Integer, as a Natural or Integer component's default 'Write
   --  writes it, and raise Constraint_Error if it isn't in Low .. High.

   procedure Read_Name
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Name);
   --  Read a Name as its default 'Write writes it.

   procedure Read_Spaces
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display;
      Fixed  : Boolean);
   --  Read_Display if not Fixed, else Read_Display_6.

   procedure Bad_State
     with No_Return;
   --  Raise Constraint_Error for a state that can't be read.

   ---------
   -- Add --
   ---------

   procedure Add
     (D      : in out Display;
      Window : Window_Index)
   is
      S : Space renames D.Spaces (D.Shown_One);
   begin
      Insert (S, Window, (if S.Focus = 0 then 1 else S.Focus));
   end Add;

   ---------------
   -- Add_Place --
   ---------------

   procedure Add_Place
     (Result : in out Places;
      Window : Position;
      Area   : Rectangle)
   is
   begin
      Result.Count := Result.Count + 1;
      Result.Items (Result.Count) := (Window, Area);
   end Add_Place;

   -----------
   -- Apply --
   -----------

   procedure Apply
     (D       : in out Display;
      Item    : Action;
      Layouts : Name_Array)
   is
      S : Space renames D.Spaces (D.Shown_One);

      procedure Swap (Other : Window_Index);
      --  Swap the focused window with the one at Other, and focus it
      --  there.

      ----------
      -- Swap --
      ----------

      procedure Swap (Other : Window_Index) is
         Window : constant Window_Count := S.Windows (S.Focus);
      begin
         S.Windows (S.Focus) := S.Windows (Other);
         S.Windows (Other) := Window;
         S.Focus := Other;
      end Swap;

   begin
      case Item.Kind is
         when No_Action | Server_Action =>
            null;

         when Focus_Next =>
            if S.Count > 0 then
               S.Focus := S.Focus mod S.Count + 1;
            end if;

         when Focus_Previous =>
            if S.Count > 0 then
               S.Focus := (if S.Focus <= 1 then S.Count else S.Focus - 1);
            end if;

         when Focus_Master =>
            if S.Count > 0 then
               S.Focus := 1;
            end if;

         when Swap_Next =>
            if S.Count > 1 then
               Swap (S.Focus mod S.Count + 1);
            end if;

         when Swap_Previous =>
            if S.Count > 1 then
               Swap (if S.Focus = 1 then S.Count else S.Focus - 1);
            end if;

         when Swap_Master =>

            --  As xmonad's swapMaster: the focused window and the master
            --  change places, and the focus goes with the window.

            if S.Focus > 1 then
               Swap (1);
            end if;

         when View =>
            D.Shown_One := Item.Workspace;

         when Shift_To =>
            if Item.Workspace /= D.Shown_One and then S.Focus > 0 then
               declare
                  Window : constant Window_Index := S.Windows (S.Focus);
                  Target : Space renames D.Spaces (Item.Workspace);
               begin
                  Delete (S, S.Focus);
                  Insert (Target, Window,
                          (if Target.Focus = 0 then 1 else Target.Focus));
               end;
            end if;

         when Next_Layout =>
            if Layouts'Length > 0 then
               declare
                  Next : Name := Layouts (Layouts'First);
               begin
                  for I in Layouts'Range loop
                     if Layouts (I) = S.Layout and then I < Layouts'Last then
                        Next := Layouts (I + 1);
                     end if;
                  end loop;
                  S.Layout := Next;
               end;
            end if;

         when Set_Layout =>
            for Layout of Layouts loop
               if Layout = Item.Layout then
                  S.Layout := Item.Layout;
               end if;
            end loop;

         when Set_Parameter =>
            Set (S, Item.Key, Item.Value);

         when Adjust =>
            declare
               Old : constant Integer :=
                       Parameter (D, D.Shown_One, Item.Key, Item.Default);
               New_Value : constant Long_Long_Integer :=
                             Long_Long_Integer (Old)
                             + Long_Long_Integer (Item.Value);
            begin
               Set (S, Item.Key,
                    (if New_Value < Long_Long_Integer (Item.Low)
                     then Item.Low
                     elsif New_Value > Long_Long_Integer (Item.High)
                     then Item.High
                     else Integer (New_Value)));
            end;
      end case;
   end Apply;

   --------------
   -- Contains --
   --------------

   function Contains
     (D      : Display;
      Window : Window_Index)
      return Boolean
   is (Find (D, Window).At_Place /= 0);

   ---------------
   -- Bad_State --
   ---------------

   procedure Bad_State is
   begin
      raise Constraint_Error with "trellis: bad workspaces in the state";
   end Bad_State;

   -----------
   -- Count --
   -----------

   function Count
     (D         : Display;
      Workspace : Workspace_Number)
      return Window_Count
   is (D.Spaces (Workspace).Count);

   ------------
   -- Delete --
   ------------

   procedure Delete
     (S        : in out Space;
      At_Place : Window_Index)
   is
   begin
      for P in At_Place .. S.Count - 1 loop
         S.Windows (P) := S.Windows (P + 1);
      end loop;
      S.Windows (S.Count) := 0;
      S.Count := S.Count - 1;

      if S.Focus > At_Place then
         S.Focus := S.Focus - 1;
      elsif S.Focus = At_Place and then At_Place > S.Count then
         S.Focus := S.Count;
      end if;
   end Delete;

   ----------
   -- Find --
   ----------

   function Find
     (D      : Display;
      Window : Window_Index)
      return Location
   is
   begin
      for N in D.Spaces'Range loop
         for P in 1 .. D.Spaces (N).Count loop
            if D.Spaces (N).Windows (P) = Window then
               return (N, P);
            end if;
         end loop;
      end loop;
      return (others => <>);
   end Find;

   ------------------
   -- Fixed_Action --
   ------------------

   function Fixed_Action
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32)
      return Action
   is
      Chord   : constant Rose.Words.Word_32 :=
                  Word_32 (Rose.Keys.Control) + Word_32 (Rose.Keys.Alt);
      Shifted : constant Boolean := (State and Word_32 (Rose.Keys.Shift)) /= 0;

      function Is_Letter (Letter : Character) return Boolean
      is (Code = Character'Pos (Letter)
          or else Code = Character'Pos (Letter) - 32
          or else Code = Character'Pos (Letter) mod 32);
      --  True if Code is Letter, in either case, or as Control makes it.

   begin
      if (State and Chord) /= Chord then
         return (Kind => No_Action, others => <>);
      elsif Is_Letter ('q') then
         return (Kind   => (if Shifted then Sign_Out else Reload),
                 others => <>);
      elsif Is_Letter ('d') then
         return (Kind => Text_Mode, others => <>);
      else
         return (Kind => No_Action, others => <>);
      end if;
   end Fixed_Action;

   -----------
   -- Focus --
   -----------

   function Focus
     (D         : Display;
      Workspace : Workspace_Number)
      return Position
   is (D.Spaces (Workspace).Focus);

   -------------
   -- Focused --
   -------------

   function Focused (D : Display) return Window_Count is
      S : Space renames D.Spaces (D.Shown_One);
   begin
      return (if S.Focus = 0 then 0 else S.Windows (S.Focus));
   end Focused;

   ----------
   -- Full --
   ----------

   function Full return Name is (To_Name ("full"));

   -----------
   -- Image --
   -----------

   function Image (Item : Name) return String
   is (Item.Text (1 .. Item.Length));

   ------------
   -- Insert --
   ------------

   procedure Insert
     (S        : in out Space;
      Window   : Window_Index;
      At_Place : Window_Index)
   is
   begin
      for P in reverse At_Place .. S.Count loop
         S.Windows (P + 1) := S.Windows (P);
      end loop;
      S.Windows (At_Place) := Window;
      S.Count := S.Count + 1;
      S.Focus := At_Place;
   end Insert;

   --------------
   -- Is_Valid --
   --------------

   function Is_Valid
     (Result : Places;
      Area   : Rectangle;
      Count  : Window_Count)
      return Boolean
   is
      Seen : array (Window_Index) of Boolean := (others => False);
   begin
      if Count > 0 and then Result.Count = 0 then
         return False;
      end if;

      for I in 1 .. Result.Count loop
         declare
            Window : constant Position := Result.Items (I).Window;
            R      : Rectangle renames Result.Items (I).Area;
         begin
            if Window not in 1 .. Count or else Seen (Window) then
               return False;
            end if;
            Seen (Window) := True;

            if R.Width < Trellis_Layout.Min_Size
              or else R.Height < Trellis_Layout.Min_Size
              or else R.X < Area.X
              or else R.Y < Area.Y
              or else R.X + R.Width > Area.X + Area.Width
              or else R.Y + R.Height > Area.Y + Area.Height
            then
               return False;
            end if;

            for J in 1 .. I - 1 loop
               if Overlap (R, Result.Items (J).Area) then
                  return False;
               end if;
            end loop;
         end;
      end loop;
      return True;
   end Is_Valid;

   ------------------
   -- Keep_Layouts --
   ------------------

   procedure Keep_Layouts
     (D       : in out Display;
      Layouts : Name_Array)
   is
   begin
      if Layouts'Length = 0 then
         return;
      end if;

      for S of D.Spaces loop
         if (for all Layout of Layouts => Layout /= S.Layout) then
            S.Layout := Layouts (Layouts'First);
         end if;
      end loop;
   end Keep_Layouts;

   ----------------
   -- Key_Action --
   ----------------

   function Key_Action
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32)
      return Action
   is
      Chord   : constant Rose.Words.Word_32 :=
                  Word_32 (Rose.Keys.Control) + Word_32 (Rose.Keys.Alt);
      Shifted : constant Boolean := (State and Word_32 (Rose.Keys.Shift)) /= 0;

      Ratio_Step : constant := 5;

      Shifted_Digits : constant String := "!@#$%^&*(";
      --  What Shift makes of 1 to 9 in the US layout, the only one that
      --  ps2 has. Another layout will need trellis to know which key was
      --  typed, not only what it made.

      function Is_Letter (Letter : Character) return Boolean
      is (Code = Character'Pos (Letter)
          or else Code = Character'Pos (Letter) - 32
          or else Code = Character'Pos (Letter) mod 32);
      --  True if Code is Letter, in either case, or as Control makes it.

      function Is_Key (Key : Character) return Boolean
      is (Code = Character'Pos (Key));

      function Simple (Kind : Action_Kind) return Action
      is ((Kind => Kind, others => <>));

      function On_Workspace
        (Kind   : Action_Kind;
         Number : Workspace_Number)
         return Action
      is ((Kind => Kind, Workspace => Number, others => <>));

      function Adjust_Ratio (Step : Integer) return Action
      is ((Kind    => Adjust,
           Key     => Ratio,
           Value   => Step,
           Default => Default_Ratio,
           Low     => Least_Ratio,
           High    => Most_Ratio,
           others  => <>));

   begin
      if (State and Chord) /= Chord then
         return Simple (No_Action);
      end if;

      declare
         Fixed : constant Action := Fixed_Action (Code, State);
      begin
         if Fixed.Kind /= No_Action then
            return Fixed;
         end if;
      end;

      if Code = Word_32 (Rose.Keys.Down) then
         return Simple (if Shifted then Swap_Next else Focus_Next);
      elsif Code = Word_32 (Rose.Keys.Up) then
         return Simple (if Shifted then Swap_Previous else Focus_Previous);
      elsif Code = 10 or else Code = 13 then
         return Simple (if Shifted then Swap_Master else New_Terminal);
      elsif Is_Key (' ') then
         return Simple (Next_Layout);
      elsif Is_Key ('[') or else Is_Key ('{') then
         return Adjust_Ratio (-Ratio_Step);
      elsif Is_Key (']') or else Is_Key ('}') then
         return Adjust_Ratio (Ratio_Step);
      elsif Is_Letter ('w') then
         return Simple (Close);
      end if;

      for Number in Workspace_Number loop
         if Is_Key (Character'Val (Character'Pos ('0') + Number)) then
            return On_Workspace
              ((if Shifted then Shift_To else View), Number);
         elsif Is_Key (Shifted_Digits (Number)) then
            return On_Workspace (Shift_To, Number);
         end if;
      end loop;

      --  Any other key with Control and Alt goes to the focused window.

      return Simple (No_Action);
   end Key_Action;

   -------------
   -- Lay_Out --
   -------------

   function Lay_Out
     (D         : Display;
      Workspace : Workspace_Number;
      Area      : Rectangle)
      return Places
   is
      S      : Space renames D.Spaces (Workspace);
      Result : Places;
   begin
      if S.Layout = Tall then
         Result :=
           Layout_Tall
             (Area, S.Count,
              Parameter (D, Workspace, Ratio, Default_Ratio));
      elsif S.Layout = Full then
         Result := Layout_Full (Area, S.Count, S.Focus);
      end if;

      if not Is_Valid (Result, Area, S.Count) then
         Result := Layout_Full (Area, S.Count, S.Focus);
      end if;

      return Result;
   end Lay_Out;

   -----------------
   -- Layout_Full --
   -----------------

   function Layout_Full
     (Area  : Rectangle;
      Count : Window_Count;
      Focus : Position)
      return Places
   is
      Result : Places;
   begin
      if Count > 0 then
         Add_Place (Result, (if Focus in 1 .. Count then Focus else 1),
                    Area);
      end if;
      return Result;
   end Layout_Full;

   ---------------
   -- Layout_Of --
   ---------------

   function Layout_Of
     (D         : Display;
      Workspace : Workspace_Number)
      return Name
   is (D.Spaces (Workspace).Layout);

   -----------------
   -- Layout_Tall --
   -----------------

   function Layout_Tall
     (Area      : Rectangle;
      Count     : Window_Count;
      Ratio_Use : Integer)
      return Places
   is
      Gutter   : constant := Trellis_Layout.Gutter;
      Min_Size : constant := Trellis_Layout.Min_Size;
      Result   : Places;
   begin
      if Count = 0
        or else Area.Width < Min_Size
        or else Area.Height < Min_Size
      then
         return Result;
      elsif Count = 1 then
         Add_Place (Result, 1, Area);
         return Result;
      end if;

      declare
         Stacked  : constant Positive := Count - 1;
         Room     : constant Integer := Area.Width - Gutter;
         Share    : constant Integer := Clamp (Ratio_Use, Least_Ratio,
                                               Most_Ratio);
         Height   : constant Integer :=
                      (Area.Height - (Stacked - 1) * Gutter) / Stacked;
         Master_W : Integer;
         Y        : Natural := Area.Y;
      begin
         if Room < 2 * Min_Size or else Height < Min_Size then
            return Result;
         end if;

         Master_W := Clamp (Room * Share / 100, Min_Size, Room - Min_Size);
         Add_Place (Result, 1,
                    (Area.X, Area.Y, Master_W, Area.Height));

         for P in 2 .. Count loop
            Add_Place
              (Result, P,
               (X      => Area.X + Master_W + Gutter,
                Y      => Y,
                Width  => Room - Master_W,
                Height =>
                  (if P = Count then Area.Y + Area.Height - Y else Height)));
            Y := Y + Height + Gutter;
         end loop;
      end;

      return Result;
   end Layout_Tall;

   ---------------
   -- Parameter --
   ---------------

   function Parameter
     (D         : Display;
      Workspace : Workspace_Number;
      Key       : Name;
      Default   : Integer)
      return Integer
   is
      S : Space renames D.Spaces (Workspace);
   begin
      for I in 1 .. S.Used loop
         if S.Parameters (I).Key = Key then
            return S.Parameters (I).Value;
         end if;
      end loop;
      return Default;
   end Parameter;

   ---------------------
   -- Parameter_Count --
   ---------------------

   function Parameter_Count
     (D         : Display;
      Workspace : Workspace_Number)
      return Natural
   is
   begin
      return D.Spaces (Workspace).Used;
   end Parameter_Count;

   -------------------
   -- Parameter_Key --
   -------------------

   function Parameter_Key
     (D         : Display;
      Workspace : Workspace_Number;
      Index     : Positive)
      return Name
   is
   begin
      return D.Spaces (Workspace).Parameters (Index).Key;
   end Parameter_Key;

   ---------------------
   -- Parameter_Value --
   ---------------------

   function Parameter_Value
     (D         : Display;
      Workspace : Workspace_Number;
      Index     : Positive)
      return Integer
   is
   begin
      return D.Spaces (Workspace).Parameters (Index).Value;
   end Parameter_Value;

   -----------------
   -- Position_Of --
   -----------------

   function Position_Of
     (D      : Display;
      Window : Window_Index)
      return Position
   is (Find (D, Window).At_Place);

   -----------
   -- Ratio --
   -----------

   function Ratio return Name is (To_Name ("ratio"));

   ------------------
   -- Read_Display --
   ------------------

   procedure Read_Display
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display)
   is
   begin
      Read_Spaces (Stream, D, Fixed => False);
   end Read_Display;

   --------------------
   -- Read_Display_6 --
   --------------------

   procedure Read_Display_6
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display)
   is
   begin
      Read_Spaces (Stream, D, Fixed => True);
   end Read_Display_6;

   ---------------
   -- Read_Name --
   ---------------

   procedure Read_Name
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Name)
   is
      Length : Integer;
   begin
      String'Read (Stream, Item.Text);
      Read_Number (Stream, 0, Name_Length, Length);
      Item.Length := Length;
   end Read_Name;

   -----------------
   -- Read_Number --
   -----------------

   procedure Read_Number
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Low    : Integer;
      High   : Integer;
      Value  : out Integer)
   is
   begin
      Integer'Read (Stream, Value);
      if Value not in Low .. High then
         Bad_State;
      end if;
   end Read_Number;

   -----------------
   -- Read_Spaces --
   -----------------

   procedure Read_Spaces
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : out Display;
      Fixed  : Boolean)
   is
      Slots : constant := Trellis_Layout.Old_Max_Windows;
      Seen  : array (Window_Index) of Boolean := (others => False);
      Value : Integer;
   begin
      D := (others => <>);

      for N in Workspace_Number loop
         declare
            S     : Space renames D.Spaces (N);
            Count : Integer;
         begin
            if Fixed then

               --  Format 6: every slot of the list, the unused ones 0,
               --  then the count.

               declare
                  List : array (1 .. Slots) of Integer;
               begin
                  for P in List'Range loop
                     Read_Number (Stream, 0, Slots, List (P));
                  end loop;
                  Read_Number (Stream, 0, Slots, Count);
                  for P in 1 .. Count loop
                     S.Windows (P) := List (P);
                  end loop;
               end;
            else
               Read_Number (Stream, 0, Trellis_Layout.Max_Windows, Count);
               for P in 1 .. Count loop
                  Read_Number (Stream, 1, Trellis_Layout.Max_Windows, Value);
                  S.Windows (P) := Value;
               end loop;
            end if;

            for P in 1 .. Count loop
               if S.Windows (P) = 0 or else Seen (S.Windows (P)) then
                  Bad_State;
               end if;
               Seen (S.Windows (P)) := True;
            end loop;
            S.Count := Count;

            Read_Number (Stream, 0, Count, Value);
            S.Focus := Value;
            Read_Name (Stream, S.Layout);

            if Fixed then

               --  Format 6: every parameter slot, then the number used.

               for I in S.Parameters'Range loop
                  Read_Name (Stream, S.Parameters (I).Key);
                  Integer'Read (Stream, S.Parameters (I).Value);
               end loop;
               Read_Number (Stream, 0, Max_Parameters, Value);
               S.Used := Value;
            else
               Read_Number (Stream, 0, Max_Parameters, Value);
               S.Used := Value;
               for I in 1 .. S.Used loop
                  Read_Name (Stream, S.Parameters (I).Key);
                  Integer'Read (Stream, S.Parameters (I).Value);
               end loop;
            end if;
         end;
      end loop;

      Read_Number (Stream, 1, Workspace_Count, Value);
      D.Shown_One := Value;
   end Read_Spaces;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (D      : in out Display;
      Window : Window_Index)
   is
      Where : constant Location := Find (D, Window);
   begin
      if Where.At_Place /= 0 then
         Delete (D.Spaces (Where.Number), Where.At_Place);
      end if;
   end Remove;

   ---------
   -- Set --
   ---------

   procedure Set
     (S     : in out Space;
      Key   : Name;
      Value : Integer)
   is
   begin
      for I in 1 .. S.Used loop
         if S.Parameters (I).Key = Key then
            S.Parameters (I).Value := Value;
            return;
         end if;
      end loop;

      if S.Used < Max_Parameters then
         S.Used := S.Used + 1;
         S.Parameters (S.Used) := (Key, Value);
      end if;
   end Set;

   ---------------
   -- Set_Focus --
   ---------------

   procedure Set_Focus
     (D      : in out Display;
      Window : Window_Index)
   is
      Where : constant Location := Find (D, Window);
   begin
      if Where.At_Place /= 0 and then Where.Number = D.Shown_One then
         D.Spaces (Where.Number).Focus := Where.At_Place;
      end if;
   end Set_Focus;

   -----------
   -- Shown --
   -----------

   function Shown (D : Display) return Workspace_Number
   is (D.Shown_One);

   ----------
   -- Tall --
   ----------

   function Tall return Name is (To_Name ("tall"));

   -------------
   -- To_Name --
   -------------

   function To_Name (Text : String) return Name is
      Result : Name;
   begin
      Result.Text (1 .. Text'Length) := Text;
      Result.Length := Text'Length;
      return Result;
   end To_Name;

   ----------
   -- View --
   ----------

   procedure View
     (D         : in out Display;
      Workspace : Workspace_Number)
   is
   begin
      D.Shown_One := Workspace;
   end View;

   -------------------
   -- Write_Display --
   -------------------

   procedure Write_Display
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      D      : Display)
   is
   begin
      for S of D.Spaces loop
         Integer'Write (Stream, S.Count);
         for P in 1 .. S.Count loop
            Integer'Write (Stream, S.Windows (P));
         end loop;
         Integer'Write (Stream, S.Focus);
         Name'Write (Stream, S.Layout);
         Integer'Write (Stream, S.Used);
         for I in 1 .. S.Used loop
            Name'Write (Stream, S.Parameters (I).Key);
            Integer'Write (Stream, S.Parameters (I).Value);
         end loop;
      end loop;
      Integer'Write (Stream, D.Shown_One);
   end Write_Display;

   ---------------
   -- Window_At --
   ---------------

   function Window_At
     (D         : Display;
      Workspace : Workspace_Number;
      At_Place  : Position)
      return Window_Index
   is (D.Spaces (Workspace).Windows (At_Place));

   ------------------
   -- Workspace_Of --
   ------------------

   function Workspace_Of
     (D      : Display;
      Window : Window_Index)
      return Workspace_Number
   is (Find (D, Window).Number);

end Trellis_Workspaces;
