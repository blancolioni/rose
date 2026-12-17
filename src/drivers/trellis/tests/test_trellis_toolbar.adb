with Ada.Command_Line;
with Ada.Streams;
with Ada.Text_IO;

with Rose.Words;                 use Rose.Words;

with Trellis_Layout;             use Trellis_Layout;
with Trellis_Toolbar;            use Trellis_Toolbar;

procedure Test_Trellis_Toolbar is

   --  The tests of trellis's toolbar (ADR 0058, #1462), run on the host:
   --  the strip, the tiles' area beside it, the packing from each end,
   --  and its handover state. Each check is reported, and the exit status
   --  is 1 if any failed.

   Failures : Natural := 0;
   Checks   : Natural := 0;

   procedure Check (Name : String; Ok : Boolean);

   -----------
   -- Check --
   -----------

   procedure Check (Name : String; Ok : Boolean) is
   begin
      Checks := Checks + 1;
      if not Ok then
         Failures := Failures + 1;
      end if;
      Ada.Text_IO.Put_Line ((if Ok then "ok:   " else "FAIL: ") & Name);
   end Check;

   --  A stream in memory, for the handover state.

   type Memory_Stream is new Ada.Streams.Root_Stream_Type with
      record
         Data       : Ada.Streams.Stream_Element_Array (1 .. 4096);
         Last, Next : Ada.Streams.Stream_Element_Offset := 0;
      end record;

   overriding procedure Read
     (Stream : in out Memory_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset);

   overriding procedure Write
     (Stream : in out Memory_Stream;
      Item   : Ada.Streams.Stream_Element_Array);

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Stream : in out Memory_Stream;
      Item   : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      use Ada.Streams;
      Count : constant Stream_Element_Offset :=
                Stream_Element_Offset'Min
                  (Item'Length, Stream.Last - Stream.Next);
   begin
      Item (Item'First .. Item'First + Count - 1) :=
        Stream.Data (Stream.Next + 1 .. Stream.Next + Count);
      Stream.Next := Stream.Next + Count;
      Last := Item'First + Count - 1;
   end Read;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Stream : in out Memory_Stream;
      Item   : Ada.Streams.Stream_Element_Array)
   is
      use Ada.Streams;
   begin
      Stream.Data (Stream.Last + 1 .. Stream.Last + Item'Length) := Item;
      Stream.Last := Stream.Last + Item'Length;
   end Write;

   Root_Width  : constant := 320;
   Root_Height : constant := 200;

   Strip_Top    : constant Trellis_Layout.Rectangle :=
                    Strip (Root_Width, Root_Height, 32, Top);
   Strip_Bottom : constant Trellis_Layout.Rectangle :=
                    Strip (Root_Width, Root_Height, 32, Bottom);

   T     : Toolbar;
   Empty : Toolbar;

begin

   --  The height setting.

   Check ("a height of 32 on 200 rows is kept", Height_Of (32, 200) = 32);
   Check ("16 is the least", Height_Of (16, 200) = 16);
   Check ("15 is too small, and takes the default",
          not Is_Valid_Height (15, 200) and then Height_Of (15, 200) = 32);
   Check ("a quarter of the root is the most", Height_Of (50, 200) = 50);
   Check ("more than a quarter takes the default",
          not Is_Valid_Height (51, 200) and then Height_Of (51, 200) = 32);
   Check ("the default is no more than a quarter of a low root",
          Height_Of (32, 100) = 25);
   Check ("a negative height takes the default", Height_Of (-1, 200) = 32);

   --  The strip.

   Check ("the strip along the top", Strip_Top = (0, 0, 320, 32));
   Check ("the strip along the bottom", Strip_Bottom = (0, 168, 320, 32));

   --  The tiles' area.

   Check ("an empty toolbar leaves the tiles the root",
          Is_Empty (T)
          and then Tile_Area (T, Root_Width, Root_Height, 32, Top)
            = (0, 0, 320, 200));

   Add (T, 1, 48, Right);
   Check ("a surface takes the strip and a gutter from the top",
          Tile_Area (T, Root_Width, Root_Height, 32, Top)
            = (0, 36, 320, 164));
   Check ("and from the bottom",
          Tile_Area (T, Root_Width, Root_Height, 32, Bottom)
            = (0, 0, 320, 164));

   --  Packing from each end.

   Check ("the first at the right is at the right edge",
          Place (T, 1, Strip_Top) = (272, 0, 48, 32));
   Check ("along the bottom too",
          Place (T, 1, Strip_Bottom) = (272, 168, 48, 32));

   Add (T, 2, 100, Left);
   Add (T, 3, 30, Right);
   Add (T, 4, 20, Left);
   Check ("the first at the left is at the left edge",
          Place (T, 2, Strip_Top) = (0, 0, 100, 32));
   Check ("the second at the left follows it, after a gutter",
          Place (T, 4, Strip_Top) = (104, 0, 20, 32));
   Check ("the second at the right is left of the first, after a gutter",
          Place (T, 3, Strip_Top) = (238, 0, 30, 32));
   Check ("widths are counted", Width_Of (T, 2) = 100);
   Check ("windows are in order at each end",
          Count (T, Left) = 2 and then Window_At (T, Left, 1) = 2
          and then Window_At (T, Left, 2) = 4
          and then Count (T, Right) = 2 and then Window_At (T, Right, 2) = 3);

   --  Room: 100 + 20 + 48 + 30 and 3 gutters take 210 of 320, so with
   --  one more gutter, 106 is left.

   Check ("a width that fits exactly has room", Has_Room (T, 106, 320));
   Check ("one more pixel hasn't", not Has_Room (T, 107, 320));
   Check ("a width of 0 hasn't", not Has_Room (T, 0, 320));
   Check ("the largest word doesn't overflow",
          not Has_Room (T, Word'Last, 320));
   Check ("an empty toolbar has the root's width",
          Has_Room (Empty, 320, 320)
          and then not Has_Room (Empty, 321, 320));

   --  The fullest toolbar, as Has_Room allows it, is placed whole, with
   --  the last at the right one gutter from the last at the left.

   Add (T, 5, 106, Left);
   Check ("the fullest is placed",
          Place (T, 5, Strip_Top) = (128, 0, 106, 32)
          and then Place (T, 3, Strip_Top) = (238, 0, 30, 32));

   --  A narrower root: the windows that no longer fit aren't placed, from
   --  the inside of each end, and the right end gives way to the left.

   Check ("on a narrower root, the last at the left isn't placed",
          Trellis_Layout.Is_Empty (Place (T, 5, (0, 0, 230, 32)))
          and then Place (T, 4, (0, 0, 230, 32)) = (104, 0, 20, 32));
   Check ("the right end gives way to the left",
          Place (T, 5, (0, 0, 250, 32)) = (128, 0, 106, 32)
          and then Trellis_Layout.Is_Empty (Place (T, 1, (0, 0, 250, 32)))
          and then Trellis_Layout.Is_Empty (Place (T, 3, (0, 0, 250, 32))));

   --  Closing up.

   Remove (T, 2);
   Check ("the others at the left close up",
          not Contains (T, 2)
          and then Place (T, 4, Strip_Top) = (0, 0, 20, 32)
          and then Place (T, 5, Strip_Top) = (24, 0, 106, 32));
   Remove (T, 2);
   Check ("removing again does nothing", Count (T, Left) = 2);

   --  The handover state.

   declare
      Stream : aliased Memory_Stream;
      Copy   : Toolbar;
   begin
      Write_Toolbar (Stream'Access, T);
      Read_Toolbar (Stream'Access, Copy);
      Check ("the handover state reads back",
             Copy = T and then Ada.Streams."=" (Stream.Next, Stream.Last));
   end;

   declare
      Stream : aliased Memory_Stream;
      Copy   : Toolbar;
      Bad    : Boolean := False;
   begin
      Integer'Write (Stream'Access, 1);
      Integer'Write (Stream'Access, 7);
      Integer'Write (Stream'Access, 10);
      Integer'Write (Stream'Access, 1);
      Integer'Write (Stream'Access, 7);
      Integer'Write (Stream'Access, 10);
      begin
         Read_Toolbar (Stream'Access, Copy);
      exception
         when Constraint_Error =>
            Bad := True;
      end;
      Check ("a window at both ends is refused", Bad);
   end;

   declare
      Stream : aliased Memory_Stream;
      Copy   : Toolbar;
      Bad    : Boolean := False;
   begin
      Integer'Write (Stream'Access, 1);
      Integer'Write (Stream'Access, 7);
      Integer'Write (Stream'Access, 0);
      Integer'Write (Stream'Access, 0);
      begin
         Read_Toolbar (Stream'Access, Copy);
      exception
         when Constraint_Error =>
            Bad := True;
      end;
      Check ("a width of 0 is refused", Bad);
   end;

   while not Is_Empty (T) loop
      Remove (T, (if Count (T, Left) > 0 then Window_At (T, Left, 1)
                  else Window_At (T, Right, 1)));
   end loop;
   Check ("removing them all leaves the tiles the root",
          Tile_Area (T, Root_Width, Root_Height, 32, Top) = (0, 0, 320, 200));

   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Trellis_Toolbar;
