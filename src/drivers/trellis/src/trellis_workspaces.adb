with Rose.Keys;

package body Trellis_Workspaces is

   use type Rose.Words.Word_32;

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

   ----------------
   -- Key_Action --
   ----------------

   function Key_Action
     (Code  : Rose.Words.Word_32;
      State : Rose.Words.Word_32)
      return Action
   is
      Chord   : constant Rose.Words.Word_32 :=
                  Rose.Keys.Control + Rose.Keys.Alt;
      Shifted : constant Boolean := (State and Rose.Keys.Shift) /= 0;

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

      if Code = Rose.Keys.Down then
         return Simple (if Shifted then Swap_Next else Focus_Next);
      elsif Code = Rose.Keys.Up then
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
      elsif Is_Letter ('q') then
         return Simple (Reload);
      end if;

      for Number in Workspace_Number loop
         if Is_Key (Character'Val (Character'Pos ('0') + Number)) then
            return On_Workspace
              ((if Shifted then Shift_To else View), Number);
         elsif Is_Key (Shifted_Digits (Number)) then
            return On_Workspace (Shift_To, Number);
         end if;
      end loop;

      --  Any other key with Control and Alt, Ctrl+Alt+D among them, goes
      --  to the focused window.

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
