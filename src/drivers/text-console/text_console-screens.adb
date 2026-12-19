with Text_Console.Cells;

package body Text_Console.Screens is

   Current : Screen_Kind := Session_Screen;

   --  Each screen's drawing does nothing unless the screen is shown.

   procedure Session_Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes);
   procedure Session_Scroll (Lines : Positive);
   procedure Session_Clear;
   procedure Session_Show_Cursor (Column, Row : Natural);
   procedure Session_Flush;

   procedure Lock_Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes);
   procedure Lock_Scroll (Lines : Positive);
   procedure Lock_Clear;
   procedure Lock_Show_Cursor (Column, Row : Natural);
   procedure Lock_Flush;

   package Session is
     new Text_Console.Cells
       (Max_Columns => Max_Columns,
        Max_Rows    => Max_Rows,
        Draw        => Session_Draw,
        Scroll      => Session_Scroll,
        Clear       => Session_Clear,
        Show_Cursor => Session_Show_Cursor,
        Flush       => Session_Flush);

   package Lock is
     new Text_Console.Cells
       (Max_Columns => Max_Columns,
        Max_Rows    => Max_Lock_Rows,
        Draw        => Lock_Draw,
        Scroll      => Lock_Scroll,
        Clear       => Lock_Clear,
        Show_Cursor => Lock_Show_Cursor,
        Flush       => Lock_Flush);

   function Lock_Rows (Rows : Positive) return Positive
   is (Positive'Min (Rows, Max_Lock_Rows));

   -------------
   -- Columns --
   -------------

   function Columns return Positive is (Session.Columns);

   function Columns (Screen : Screen_Kind) return Positive
   is (case Screen is
          when Session_Screen => Session.Columns,
          when Lock_Screen    => Lock.Columns);

   ----------
   -- Load --
   ----------

   procedure Load
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point)
   is
   begin
      Session.Load (Column, Row, Code);
   end Load;

   ----------------
   -- Lock_Clear --
   ----------------

   procedure Lock_Clear is
   begin
      if Current = Lock_Screen then
         Clear;
      end if;
   end Lock_Clear;

   ---------------
   -- Lock_Draw --
   ---------------

   procedure Lock_Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes)
   is
   begin
      if Current = Lock_Screen then
         Draw (Column, Row, Code, Attribute);
      end if;
   end Lock_Draw;

   ----------------
   -- Lock_Flush --
   ----------------

   procedure Lock_Flush is
   begin
      if Current = Lock_Screen then
         Flush;
      end if;
   end Lock_Flush;

   -----------------
   -- Lock_Scroll --
   -----------------

   procedure Lock_Scroll (Lines : Positive) is
   begin
      --  The console's Scroll moves all its rows. The rows below the
      --  lock's screen are blank while it is shown, so that scrolls the
      --  lock's screen.

      if Current = Lock_Screen then
         Scroll (Lines);
      end if;
   end Lock_Scroll;

   ----------------------
   -- Lock_Show_Cursor --
   ----------------------

   procedure Lock_Show_Cursor (Column, Row : Natural) is
   begin
      if Current = Lock_Screen then
         Show_Cursor (Column, Row);
      end if;
   end Lock_Show_Cursor;

   -----------------
   -- Move_Cursor --
   -----------------

   procedure Move_Cursor (Column, Row : Natural) is
   begin
      Session.Move_Cursor (Column, Row);
   end Move_Cursor;

   -------------
   -- Operate --
   -------------

   procedure Operate
     (Screen    : Screen_Kind;
      Operation : Screen_Operation)
   is
   begin
      case Screen is
         when Session_Screen =>
            Session.Operate (Operation);
         when Lock_Screen =>
            Lock.Operate (Operation);
      end case;
   end Operate;

   ---------
   -- Put --
   ---------

   procedure Put
     (Screen : Screen_Kind;
      Text   : String)
   is
   begin
      case Screen is
         when Session_Screen =>
            Session.Put (Text);
         when Lock_Screen =>
            Lock.Put (Text);
      end case;
   end Put;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Screen_Kind'Read (Stream, Current);
      Session.Read_State (Stream);
      Lock.Read_State (Stream);
   end Read_State;

   ------------
   -- Redraw --
   ------------

   procedure Redraw is
   begin
      case Current is
         when Session_Screen =>
            Session.Redraw;
         when Lock_Screen =>
            Lock.Redraw;
      end case;
   end Redraw;

   ------------
   -- Resize --
   ------------

   procedure Resize
     (Columns : Positive;
      Rows    : Positive)
   is
   begin
      Session.Resize (Columns, Rows);
      Lock.Resize (Columns, Lock_Rows (Rows));
   end Resize;

   ----------
   -- Rows --
   ----------

   function Rows return Positive is (Session.Rows);

   function Rows (Screen : Screen_Kind) return Positive
   is (case Screen is
          when Session_Screen => Session.Rows,
          when Lock_Screen    => Lock.Rows);

   -------------------
   -- Session_Clear --
   -------------------

   procedure Session_Clear is
   begin
      if Current = Session_Screen then
         Clear;
      end if;
   end Session_Clear;

   ------------------
   -- Session_Draw --
   ------------------

   procedure Session_Draw
     (Column, Row : Natural;
      Code        : Rose.UTF_8.Code_Point;
      Attribute   : Attributes)
   is
   begin
      if Current = Session_Screen then
         Draw (Column, Row, Code, Attribute);
      end if;
   end Session_Draw;

   -------------------
   -- Session_Flush --
   -------------------

   procedure Session_Flush is
   begin
      if Current = Session_Screen then
         Flush;
      end if;
   end Session_Flush;

   --------------------
   -- Session_Scroll --
   --------------------

   procedure Session_Scroll (Lines : Positive) is
   begin
      if Current = Session_Screen then
         Scroll (Lines);
      end if;
   end Session_Scroll;

   -------------------------
   -- Session_Show_Cursor --
   -------------------------

   procedure Session_Show_Cursor (Column, Row : Natural) is
   begin
      if Current = Session_Screen then
         Show_Cursor (Column, Row);
      end if;
   end Session_Show_Cursor;

   --------------
   -- Set_Size --
   --------------

   procedure Set_Size
     (Columns : Positive;
      Rows    : Positive)
   is
   begin
      Session.Set_Size (Columns, Rows);
      Lock.Set_Size (Columns, Lock_Rows (Rows));
   end Set_Size;

   ----------
   -- Show --
   ----------

   procedure Show (Screen : Screen_Kind) is
   begin
      Current := Screen;
      if Screen = Lock_Screen then

         --  Clear_Screen blanks the lock's cells, clears the console's
         --  screen, and puts the cursor at the top left.

         Lock.Clear_Screen;
      else
         Clear;
         Session.Redraw;
      end if;
   end Show;

   -----------
   -- Shown --
   -----------

   function Shown return Screen_Kind is (Current);

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Screen_Kind'Write (Stream, Current);
      Session.Write_State (Stream);
      Lock.Write_State (Stream);
   end Write_State;

end Text_Console.Screens;
