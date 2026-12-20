package body Trellis_Toolbar is

   use Rose.Words;

   Gutter : constant := Trellis_Layout.Gutter;

   procedure Find
     (T      : Toolbar;
      Window : Window_Index;
      At_End : out Toolbar_End;
      Place  : out Window_Count);
   --  Where Window is in T, or Place 0 if it isn't.

   ---------
   -- Add --
   ---------

   procedure Add
     (T      : in out Toolbar;
      Window : Window_Index;
      Width  : Positive;
      At_End : Toolbar_End)
   is
      S : Side renames T.Sides (At_End);
   begin
      S.Count := S.Count + 1;
      S.Items (S.Count) := (Window, Width);
   end Add;

   --------------
   -- Contains --
   --------------

   function Contains
     (T      : Toolbar;
      Window : Window_Index)
      return Boolean
   is
      At_End : Toolbar_End;
      Place  : Window_Count;
   begin
      Find (T, Window, At_End, Place);
      return Place /= 0;
   end Contains;

   -----------
   -- Count --
   -----------

   function Count
     (T      : Toolbar;
      At_End : Toolbar_End)
      return Window_Count
   is (T.Sides (At_End).Count);

   ----------
   -- Find --
   ----------

   procedure Find
     (T      : Toolbar;
      Window : Window_Index;
      At_End : out Toolbar_End;
      Place  : out Window_Count)
   is
   begin
      for E in Toolbar_End loop
         for I in 1 .. T.Sides (E).Count loop
            if T.Sides (E).Items (I).Window = Window then
               At_End := E;
               Place := I;
               return;
            end if;
         end loop;
      end loop;
      At_End := Left;
      Place := 0;
   end Find;

   --------------
   -- Has_Room --
   --------------

   function Has_Room
     (T          : Toolbar;
      Width      : Rose.Words.Word;
      Root_Width : Natural)
      return Boolean
   is
      Taken : Word_64 := 0;
      Parts : Natural := 0;
   begin
      --  A width wider than the root never fits. Refusing it first keeps
      --  the sum below from wrapping: Width can be as large as a Word,
      --  and a Word is 64 bits on x86_64.

      if Width = 0 or else Word_64 (Width) > Word_64 (Root_Width) then
         return False;
      end if;

      for E in Toolbar_End loop
         for I in 1 .. T.Sides (E).Count loop
            Taken := Taken + Word_64 (T.Sides (E).Items (I).Width);
            Parts := Parts + 1;
         end loop;
      end loop;

      --  With the new one, Parts + 1 surfaces have Parts gutters between
      --  them, whichever end each is at.

      return Taken + Word_64 (Width) + Word_64 (Parts) * Gutter
        <= Word_64 (Root_Width);
   end Has_Room;

   ---------------
   -- Height_Of --
   ---------------

   function Height_Of
     (Setting     : Integer;
      Root_Height : Natural)
      return Natural
   is
   begin
      if Is_Valid_Height (Setting, Root_Height) then
         return Setting;
      else
         return Natural'Min (Default_Height, Root_Height / 4);
      end if;
   end Height_Of;

   --------------
   -- Is_Empty --
   --------------

   function Is_Empty (T : Toolbar) return Boolean
   is (T.Sides (Left).Count = 0 and then T.Sides (Right).Count = 0);

   -----------
   -- Place --
   -----------

   function Place
     (T      : Toolbar;
      Window : Window_Index;
      Area   : Rectangle)
      return Rectangle
   is
      Left_Edge : Natural := 0;
      --  Where the right end's windows must stop: after the last of the
      --  left end's that fits, and its gutter.
      X         : Natural := 0;
      Fits      : Boolean := True;
   begin
      for I in 1 .. T.Sides (Left).Count loop
         declare
            Item_Width : constant Natural := T.Sides (Left).Items (I).Width;
         begin
            Fits := Fits and then X + Item_Width <= Area.Width;
            if Fits then
               if T.Sides (Left).Items (I).Window = Window then
                  return (Area.X + X, Area.Y, Item_Width, Area.Height);
               end if;
               X := X + Item_Width + Gutter;
               Left_Edge := X;
            elsif T.Sides (Left).Items (I).Window = Window then
               return (others => 0);
            end if;
         end;
      end loop;

      --  From the right edge leftwards: Limit is where the next ends.

      declare
         Limit : Natural := Area.Width;
      begin
         Fits := True;
         for I in 1 .. T.Sides (Right).Count loop
            declare
               Item_Width : constant Natural :=
                              T.Sides (Right).Items (I).Width;
            begin
               Fits := Fits and then Limit >= Left_Edge + Item_Width;
               if Fits then
                  if T.Sides (Right).Items (I).Window = Window then
                     return (Area.X + Limit - Item_Width, Area.Y,
                             Item_Width, Area.Height);
                  end if;
                  Limit := Limit - Item_Width;
                  Fits := Limit >= Gutter;
                  if Fits then
                     Limit := Limit - Gutter;
                  end if;
               elsif T.Sides (Right).Items (I).Window = Window then
                  return (others => 0);
               end if;
            end;
         end loop;
      end;

      return (others => 0);
   end Place;

   ------------------
   -- Read_Toolbar --
   ------------------

   procedure Read_Toolbar
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      T      : out Toolbar)
   is
      Value : Integer;
   begin
      T := (others => <>);
      for E in Toolbar_End loop
         Integer'Read (Stream, Value);
         if Value not in 0 .. Trellis_Layout.Max_Windows
           or else Value + Count (T, Left) > Trellis_Layout.Max_Windows
         then
            raise Constraint_Error with "toolbar: bad count";
         end if;
         for I in 1 .. Value loop
            declare
               Window, Width : Integer;
            begin
               Integer'Read (Stream, Window);
               Integer'Read (Stream, Width);
               if Window not in Window_Index
                 or else Contains (T, Window)
               then
                  raise Constraint_Error with "toolbar: bad window";
               elsif Width < 1 then
                  raise Constraint_Error with "toolbar: bad width";
               end if;
               Add (T, Window, Width, E);
            end;
         end loop;
      end loop;
   end Read_Toolbar;

   ------------
   -- Remove --
   ------------

   procedure Remove
     (T      : in out Toolbar;
      Window : Window_Index)
   is
      At_End : Toolbar_End;
      Place  : Window_Count;
   begin
      Find (T, Window, At_End, Place);
      if Place /= 0 then
         declare
            S : Side renames T.Sides (At_End);
         begin
            S.Items (Place .. S.Count - 1) := S.Items (Place + 1 .. S.Count);
            S.Items (S.Count) := (others => <>);
            S.Count := S.Count - 1;
         end;
      end if;
   end Remove;

   -----------
   -- Strip --
   -----------

   function Strip
     (Root_Width  : Natural;
      Root_Height : Natural;
      Height      : Natural;
      Along       : Edge)
      return Rectangle
   is
      Strip_Height : constant Natural := Natural'Min (Height, Root_Height);
   begin
      case Along is
         when Top =>
            return (0, 0, Root_Width, Strip_Height);
         when Bottom =>
            return (0, Root_Height - Strip_Height, Root_Width, Strip_Height);
      end case;
   end Strip;

   ---------------
   -- Tile_Area --
   ---------------

   function Tile_Area
     (T           : Toolbar;
      Root_Width  : Natural;
      Root_Height : Natural;
      Height      : Natural;
      Along       : Edge)
      return Rectangle
   is
      Taken : constant Natural :=
                Natural'Min (Height + Gutter, Root_Height);
   begin
      if Is_Empty (T) then
         return (0, 0, Root_Width, Root_Height);
      end if;

      case Along is
         when Top =>
            return (0, Taken, Root_Width, Root_Height - Taken);
         when Bottom =>
            return (0, 0, Root_Width, Root_Height - Taken);
      end case;
   end Tile_Area;

   --------------
   -- Width_Of --
   --------------

   function Width_Of
     (T      : Toolbar;
      Window : Window_Index)
      return Positive
   is
      At_End : Toolbar_End;
      Place  : Window_Count;
   begin
      Find (T, Window, At_End, Place);
      return T.Sides (At_End).Items (Place).Width;
   end Width_Of;

   ---------------
   -- Window_At --
   ---------------

   function Window_At
     (T      : Toolbar;
      At_End : Toolbar_End;
      Place  : Window_Index)
      return Window_Index
   is (T.Sides (At_End).Items (Place).Window);

   -------------------
   -- Write_Toolbar --
   -------------------

   procedure Write_Toolbar
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      T      : Toolbar)
   is
   begin
      for E in Toolbar_End loop
         Integer'Write (Stream, T.Sides (E).Count);
         for I in 1 .. T.Sides (E).Count loop
            Integer'Write (Stream, T.Sides (E).Items (I).Window);
            Integer'Write (Stream, T.Sides (E).Items (I).Width);
         end loop;
      end loop;
   end Write_Toolbar;

end Trellis_Toolbar;
