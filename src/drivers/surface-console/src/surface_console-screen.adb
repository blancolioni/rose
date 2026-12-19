with System;

with Rose.Drawing.Text;
with Rose.Shared_Regions;

with Rose.Interfaces.Storage.Region_Access;
with Rose.Interfaces.Streams.Reader.Client;
with Rose.Interfaces.Screens.Surface.Client;

with Text_Console.Screens;
with Text_Console.Serial;
with Text_Console.UTF_8;

package body Surface_Console.Screen is

   use Rose.Drawing;
   use Rose.Words;

   Foreground : constant Pixel := RGB (16#AA#, 16#AA#, 16#AA#);
   Bold_Ink   : constant Pixel := RGB (16#FF#, 16#FF#, 16#FF#);
   Background : constant Pixel := 0;
   --  The VGA console's light grey on black, and white for bold.

   use type System.Address;
   use type Rose.Capabilities.Capability;

   Surface : Rose.Interfaces.Screens.Surface.Client.Surface_Client;
   Events  : Rose.Interfaces.Streams.Reader.Client.Reader_Client;
   Target  : Bitmap;
   Surface_Width  : Word := 0;
   Surface_Height : Word := 0;

   On_Surface     : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The surface the console is on: the screen's, or one of the display
   --  server's (#655).

   Mapped         : System.Address := System.Null_Address;
   --  Where its buffer is mapped, or null once Unmap has let it go.

   Events_Signal  : Rose.Capabilities.Capability :=
                      Rose.Capabilities.Null_Capability;
   --  The signal cap that Notify gave, which each surface is given.

   procedure Attach (Fresh : Boolean);
   --  Map the buffer of the surface the console is on, and size the cells
   --  to it: blank them if Fresh, and keep the ones that fit if not. Then
   --  draw them all.

   function Cell_Columns return Positive
   is (Natural'Max (1, Natural'Min (256, Text.Columns (Target))));

   function Cell_Rows return Positive;

   Max_Rows : constant := 128;

   type Column_Range is
      record
         First : Natural := Natural'Last;
         Last  : Natural := 0;
      end record;
   --  The columns of a row that have changed; none if First > Last.

   Undamaged : constant Column_Range := (Natural'Last, 0);

   type Row_Changes is array (0 .. Max_Rows - 1) of Column_Range;

   Changed : Row_Changes := (others => Undamaged);
   --  The cells that have changed since the last Flush, as a range of
   --  columns in each row.  Moving the cursor from one place to another
   --  damages the two cells, and not the rows between them or the rest of
   --  their rows (#787).

   Cursor_Shown  : Boolean := False;
   Cursor_Column : Natural := 0;
   Cursor_Row    : Natural := 0;
   --  Where the cursor is drawn, if it is.

   procedure Damaged (Column, Row : Natural);
   --  The cell at Column, Row has changed.

   procedure Damaged_All;
   --  Every row has changed.

   procedure Hide_Cursor;
   --  Take the cursor away, if it is drawn.

   --  The cell model's drawing.

   procedure Draw
     (Column, Row : Natural;
      Code        : Text_Console.UTF_8.Code_Point;
      Attribute   : Text_Console.Attributes);
   procedure Scroll (Lines : Positive);
   procedure Clear;
   procedure Show_Cursor (Column, Row : Natural);
   procedure Flush;

   package Cells is
     new Text_Console.Screens
       (Max_Columns   => 256,
        Max_Rows      => Max_Rows,
        Max_Lock_Rows => 16,
        Draw        => Draw,
        Scroll      => Scroll,
        Clear       => Clear,
        Show_Cursor => Show_Cursor,
        Flush       => Flush);

   ------------
   -- Attach --
   ------------

   procedure Attach (Fresh : Boolean) is
   begin
      Surface.Get_Size (Surface_Width, Surface_Height);

      declare
         Buffer : Rose.Interfaces.Storage.Region_Access
                    .Region_Access_Object'Class :=
                      Surface.Get_Buffer;
      begin
         Mapped := Rose.Shared_Regions.Map (Buffer);
         Target :=
           To_Bitmap
             (Mapped, Natural (Surface_Width), Natural (Surface_Height));
      end;

      if Fresh then
         Cells.Set_Size (Columns => Cell_Columns, Rows => Cell_Rows);
      else
         Cells.Resize (Columns => Cell_Columns, Rows => Cell_Rows);
      end if;

      Changed := (others => Undamaged);
      Clear;
      Cells.Redraw;
   end Attach;

   ---------------
   -- Cell_Rows --
   ---------------

   function Cell_Rows return Positive
   is (Natural'Max (1, Natural'Min (Max_Rows, Text.Rows (Target))));

   -----------
   -- Clear --
   -----------

   procedure Clear is
   begin
      Cursor_Shown := False;
      if Mapped = System.Null_Address then
         return;
      end if;
      Fill (Target, (0, 0, Target.Width, Target.Height), Background);
      Damaged_All;
   end Clear;

   -------------
   -- Damaged --
   -------------

   procedure Damaged (Column, Row : Natural) is
   begin
      Changed (Row).First := Natural'Min (Changed (Row).First, Column);
      Changed (Row).Last := Natural'Max (Changed (Row).Last, Column);
   end Damaged;

   -----------------
   -- Damaged_All --
   -----------------

   procedure Damaged_All is
   begin
      Changed (0 .. Cells.Rows - 1) := (others => (0, Cells.Columns - 1));
   end Damaged_All;

   -------------
   -- Columns --
   -------------

   function Columns return Positive is (Cells.Columns);

   ----------
   -- Draw --
   ----------

   procedure Draw
     (Column, Row : Natural;
      Code        : Text_Console.UTF_8.Code_Point;
      Attribute   : Text_Console.Attributes)
   is
      Ink   : constant Pixel :=
                (if Attribute.Bold then Bold_Ink else Foreground);
      Paper : constant Pixel := Background;
   begin
      if Cursor_Shown
        and then Column = Cursor_Column
        and then Row = Cursor_Row
      then
         Cursor_Shown := False;
      end if;

      if Mapped = System.Null_Address then
         return;
      end if;

      if Attribute.Reverse_Video then
         Text.Draw_Code_Point
           (Target, Column, Row, Natural (Code), Paper, Ink);
      else
         Text.Draw_Code_Point
           (Target, Column, Row, Natural (Code), Ink, Paper);
      end if;
      Damaged (Column, Row);
   end Draw;

   -----------
   -- Flush --
   -----------

   procedure Flush is
      Row : Natural := 0;
   begin
      if Mapped = System.Null_Address then
         return;
      end if;

      --  One Damage for each run of rows whose changed columns are the
      --  same, so that a cleared or scrolled screen is one Damage.  A
      --  range that reaches the last column takes in the pixels past it.

      while Row < Cells.Rows loop
         if Changed (Row).First <= Changed (Row).Last then
            declare
               First   : constant Natural := Row;
               Span    : constant Column_Range := Changed (Row);
               X       : constant Word :=
                           Word (Span.First * Text.Cell_Width);
            begin
               while Row < Cells.Rows and then Changed (Row) = Span loop
                  Changed (Row) := Undamaged;
                  Row := Row + 1;
               end loop;

               Surface.Damage
                 (X      => X,
                  Y      => Word (First * Text.Cell_Height),
                  Width  =>
                    (if Span.Last = Cells.Columns - 1
                     then Surface_Width - X
                     else Word ((Span.Last - Span.First + 1)
                                * Text.Cell_Width)),
                  Height => Word ((Row - First) * Text.Cell_Height));
            end;
         else
            Row := Row + 1;
         end if;
      end loop;
   end Flush;

   -----------------
   -- Hide_Cursor --
   -----------------

   procedure Hide_Cursor is
   begin
      if Cursor_Shown and then Mapped /= System.Null_Address then
         Text.Toggle_Cursor (Target, Cursor_Column, Cursor_Row);
         Damaged (Cursor_Column, Cursor_Row);
         Cursor_Shown := False;
      end if;
   end Hide_Cursor;

   ---------------------
   -- Current_Surface --
   ---------------------

   function Current_Surface return Rose.Capabilities.Capability
   is (On_Surface);

   ------------
   -- Height --
   ------------

   function Height return Word is (Surface_Height);

   -------------
   -- Move_To --
   -------------

   procedure Move_To (Surface : Rose.Capabilities.Capability) is
   begin
      Unmap;
      On_Surface := Surface;
      Cursor_Shown := False;

      --  On no surface, during a session on the display server (#1715):
      --  the cells are kept, and drawn again on the next surface.

      if Surface = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Rose.Interfaces.Screens.Surface.Client.Open
        (Screen.Surface, Surface);

      declare
         Stream : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Screen.Surface.Events;
      begin
         Rose.Interfaces.Streams.Reader.Client.Open
           (Events, Stream.Reader_Cap);
      end;

      if Events_Signal /= Rose.Capabilities.Null_Capability then
         Screen.Surface.Notify (Events_Signal);
      end if;

      Cursor_Shown := False;
      Attach (Fresh => False);
   end Move_To;

   ------------
   -- Notify --
   ------------

   procedure Notify (Signal : Rose.Capabilities.Capability) is
   begin
      Events_Signal := Signal;
      if On_Surface /= Rose.Capabilities.Null_Capability then
         Surface.Notify (Signal);
      end if;
   end Notify;

   ----------
   -- Open --
   ----------

   procedure Open is
   begin
      Open_On (Surface_Cap);
   end Open;

   -------------
   -- Open_On --
   -------------

   procedure Open_On (On : Rose.Capabilities.Capability) is
   begin
      On_Surface := On;
      Rose.Interfaces.Screens.Surface.Client.Open (Surface, On);

      declare
         Stream : Rose.Interfaces.Streams.Reader.Reader_Object'Class :=
                    Surface.Events;
      begin
         Rose.Interfaces.Streams.Reader.Client.Open
           (Events, Stream.Reader_Cap);
      end;

      Attach (Fresh => True);
   end Open_On;

   -------------
   -- Operate --
   -------------

   procedure Operate
     (Screen    : Text_Console.Screen_Kind;
      Operation : Text_Console.Screen_Operation)
   is
   begin
      Cells.Operate (Screen, Operation);
   end Operate;

   procedure Operate (Operation : Text_Console.Screen_Operation) is
   begin
      Operate (Cells.Shown, Operation);
   end Operate;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Put (Cells.Shown, Text);
   end Put;

   procedure Put
     (Screen : Text_Console.Screen_Kind;
      Text   : String)
   is
   begin
      Cells.Put (Screen, Text);
      Text_Console.Serial.Put (Text);
   end Put;

   -----------------
   -- Read_Events --
   -----------------

   procedure Read_Events
     (Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
   begin
      if On_Surface = Rose.Capabilities.Null_Capability then
         Last := Buffer'First - 1;
      else
         Rose.Interfaces.Streams.Reader.Client.Read (Events, Buffer, Last);
      end if;
   end Read_Events;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Cells.Read_State (Stream);
   end Read_State;

   ---------------------
   -- Release_Surface --
   ---------------------

   procedure Release_Surface is
   begin
      Unmap;
      Surface.Release;
   end Release_Surface;

   -------------
   -- Resized --
   -------------

   procedure Resized is
   begin
      if On_Surface = Rose.Capabilities.Null_Capability then
         return;
      end if;
      Unmap;
      Cursor_Shown := False;
      Attach (Fresh => False);
      --  For scripts/test-screen, which tells by the console's size which
      --  layout trellis gave it (#1505).
      Text_Console.Serial.Trace
        ("size:" & Positive'Image (Cell_Columns)
         & Positive'Image (Cell_Rows));
   end Resized;

   ----------
   -- Rows --
   ----------

   function Rows return Positive is (Cells.Rows);

   function Rows (Screen : Text_Console.Screen_Kind) return Positive
   is (Cells.Rows (Screen));

   ------------
   -- Scroll --
   ------------

   procedure Scroll (Lines : Positive) is
   begin
      Hide_Cursor;
      if Mapped = System.Null_Address then
         return;
      end if;
      Text.Scroll_Up
        (Target, 0, 0, Cells.Columns, Cells.Rows, Lines, Background);
      Damaged_All;
   end Scroll;

   ----------
   -- Show --
   ----------

   procedure Show (Screen : Text_Console.Screen_Kind) is
   begin
      Cells.Show (Screen);
   end Show;

   -----------------
   -- Show_Cursor --
   -----------------

   procedure Show_Cursor (Column, Row : Natural) is
   begin
      Hide_Cursor;
      if Mapped = System.Null_Address then
         return;
      end if;
      Text.Toggle_Cursor (Target, Column, Row);
      Cursor_Shown := True;
      Cursor_Column := Column;
      Cursor_Row := Row;
      Damaged (Column, Row);
   end Show_Cursor;

   -----------
   -- Shown --
   -----------

   function Shown return Text_Console.Screen_Kind is (Cells.Shown);

   -----------
   -- Unmap --
   -----------

   procedure Unmap is
   begin
      if Mapped /= System.Null_Address then
         Rose.Shared_Regions.Unmap (Mapped);
         Mapped := System.Null_Address;
      end if;
   end Unmap;

   -----------
   -- Width --
   -----------

   function Width return Word is (Surface_Width);

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Cells.Write_State (Stream);
   end Write_State;

end Surface_Console.Screen;
