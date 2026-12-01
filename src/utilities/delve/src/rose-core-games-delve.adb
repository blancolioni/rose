--  Delve, a small roguelike (#1040): an @ explores a level of rooms and
--  passages made from a seed, seeing what is in sight and remembering what
--  it has seen (#1272). The screen is drawn through the console's Terminal
--  (#734), as kilo draws it, and keys are read as code points (Rose.Keys).
--  There is no save file: a checkpoint keeps the game, and quitting ends
--  it.

with Ada.Streams;
with Ada.Strings.Unbounded;

with Delve.Dice;
with Delve.Levels.Generation;
with Delve.Vision;

with Rose.Clock;
with Rose.Keys;
with Rose.Words;

procedure Rose.Core.Games.Delve
  (Console       : in out
     Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
   Clock_Service : in out Rose.Interfaces.Time.Clock.Clock_Object'Class;
   Seed          : Natural := 0)
is
   --  This procedure's name hides the package Delve, so the game's
   --  packages are named from Standard.

   package Dice_Rolls renames Standard.Delve.Dice;
   package Levels renames Standard.Delve.Levels;
   package Vision renames Standard.Delve.Vision;

   use Ada.Strings.Unbounded;
   use Levels;
   use type Rose.Words.Word;
   use type Rose.Words.Word_64;

   subtype Key_Code is Rose.Keys.Key_Code;

   Ctrl_L : constant Key_Code := 12;

   Map_Top     : constant := 1;
   --  The screen row of the map's first row. The message line is above
   --  it, and the status line below it.

   Status_Row  : constant := Map_Top + Height;

   Min_Columns : constant := Width;
   Min_Rows    : constant := 24;

   Largest_Seed : constant := 999_999_999;
   --  The largest seed that the command line takes.

   subtype Step is Integer range -1 .. 1;

   Dice      : Dice_Rolls.Generator;
   Map       : Level;
   Player    : Position;
   Turn      : Natural := 0;
   Game_Seed : Natural := Seed;

   Visible   : Vision.Sight_Map := (others => (others => False));
   --  The squares that the player can see now.

   Known     : Vision.Sight_Map := (others => (others => False));
   Memory    : Tile_Map := (others => (others => Rock));
   --  The squares that the player has seen, and each one as it was when
   --  it was last seen.

   Message   : Unbounded_String;
   --  The message line, shown until the next key.

   function Ask (Question : String) return Boolean;
   --  Show Question on the message line, and wait for a key: True if it
   --  is y.

   procedure Check_Size (Fits : out Boolean);
   --  Fits is True if the screen is big enough for the game. If it isn't,
   --  say so, and wait for a key.

   procedure Draw;
   --  Draw the message line, the map as the player sees and remembers it,
   --  and the status line, and put the cursor on the player.

   function Glyph (Item : Tile) return Character;
   --  The character a square of Item is drawn with. A hidden door looks
   --  like wall.

   function Image (Value : Natural) return String;
   --  Value in decimal, without a leading space.

   procedure Look;
   --  Find what the player can see, and remember it.

   procedure Move
     (DX : Step;
      DY : Step);
   --  Move the player a square, if nothing is in the way, or open the door
   --  there. Moving or opening a door takes a turn; bumping into a wall
   --  doesn't.

   procedure Process_Key
     (Key  : Key_Code;
      Done : out Boolean);
   --  Do what Key does. Done is True if the game ends.

   procedure Put (Text : String);
   --  Write Text at the cursor.

   ---------
   -- Ask --
   ---------

   function Ask (Question : String) return Boolean is
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word;
   begin
      Message := To_Unbounded_String (Question);
      Draw;
      Console.Read_Key (Key, Modifiers);
      Message := Null_Unbounded_String;
      return (Modifiers and Rose.Keys.Alt) = 0
        and then (Key = Character'Pos ('y') or else Key = Character'Pos ('Y'));
   end Ask;

   ----------------
   -- Check_Size --
   ----------------

   procedure Check_Size (Fits : out Boolean) is
      Columns   : Rose.Words.Word;
      Rows      : Rose.Words.Word;
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word;
   begin
      Console.Get_Size (Columns, Rows);
      Fits := Columns >= Min_Columns and then Rows >= Min_Rows;

      if not Fits then
         Put ("Delve needs a screen of at least"
              & Natural'Image (Min_Columns) & " by"
              & Natural'Image (Min_Rows) & "; this one is"
              & Rose.Words.Word'Image (Columns) & " by"
              & Rose.Words.Word'Image (Rows) & ". Press a key.");
         Console.Read_Key (Key, Modifiers);
      end if;
   end Check_Size;

   ----------
   -- Draw --
   ----------

   procedure Draw is
      Bold : Boolean := False;
   begin
      Console.Set_Attributes (Bold => False, Reverse_Video => False);
      Console.Move_Cursor (0, 0);
      Put (To_String (Message));
      Console.Clear_To_End_Of_Line;

      for Y in Y_Coordinate loop
         declare
            Glyphs : String (1 .. Width);
            Last   : Natural := 0;
            Start  : Positive := 1;
         begin
            for X in X_Coordinate loop
               if X = Player.X and then Y = Player.Y then
                  Glyphs (X + 1) := '@';
               elsif Visible (X, Y) then
                  Glyphs (X + 1) := Glyph (Map.Tiles (X, Y));
               elsif Known (X, Y) then
                  Glyphs (X + 1) := Glyph (Memory (X, Y));
               else
                  Glyphs (X + 1) := ' ';
               end if;

               if Glyphs (X + 1) /= ' ' then
                  Last := X + 1;
               end if;
            end loop;

            --  Each run of squares that are drawn alike is written at
            --  once. A space looks the same either way, so it doesn't
            --  start a run.

            Console.Move_Cursor (0, Rose.Words.Word (Map_Top + Y));

            for Column in 1 .. Last loop
               if Glyphs (Column) /= ' '
                 and then Visible (Column - 1, Y) /= Bold
               then
                  Put (Glyphs (Start .. Column - 1));
                  Start := Column;
                  Bold := not Bold;
                  Console.Set_Attributes
                    (Bold => Bold, Reverse_Video => False);
               end if;
            end loop;

            Put (Glyphs (Start .. Last));
            Console.Clear_To_End_Of_Line;
         end;
      end loop;

      Console.Set_Attributes (Bold => False, Reverse_Video => False);
      Console.Move_Cursor (0, Status_Row);
      Put ("Seed " & Image (Game_Seed) & "   Turn " & Image (Turn));
      Console.Clear_To_End_Of_Line;

      Console.Move_Cursor
        (Rose.Words.Word (Player.X), Rose.Words.Word (Map_Top + Player.Y));
   end Draw;

   -----------
   -- Glyph --
   -----------

   function Glyph (Item : Tile) return Character is
   begin
      case Item is
         when Rock =>
            return ' ';
         when Wall | Hidden_Door =>
            return '#';
         when Floor | Corridor =>
            return '.';
         when Door =>
            return '+';
         when Open_Door =>
            return '/';
         when Doorway =>
            return ''';
         when Stairs =>
            return '>';
      end case;
   end Glyph;

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ----------
   -- Look --
   ----------

   procedure Look is
   begin
      Vision.Look (Map, Player, Vision.Default_Radius, Visible);

      for X in X_Coordinate loop
         for Y in Y_Coordinate loop
            if Visible (X, Y) then
               Known (X, Y) := True;
               Memory (X, Y) := Map.Tiles (X, Y);
            end if;
         end loop;
      end loop;
   end Look;

   ----------
   -- Move --
   ----------

   procedure Move
     (DX : Step;
      DY : Step)
   is
      X        : constant Integer := Player.X + DX;
      Y        : constant Integer := Player.Y + DY;
      Diagonal : constant Boolean := DX /= 0 and then DY /= 0;
   begin
      if X not in X_Coordinate or else Y not in Y_Coordinate then
         return;
      end if;

      case Map.Tiles (X, Y) is
         when Rock | Wall | Hidden_Door =>
            null;

         when Door =>
            if Diagonal then
               Message :=
                 To_Unbounded_String ("You can't reach the door from here.");
            else
               Map.Tiles (X, Y) := Open_Door;
               Message := To_Unbounded_String ("The door opens.");
               Turn := Turn + 1;
            end if;

         when Floor | Corridor | Open_Door | Doorway | Stairs =>
            if Diagonal
              and then (Map.Tiles (X, Y) in Open_Door | Doorway
                        or else Map.Tiles (Player.X, Player.Y)
                                  in Open_Door | Doorway)
            then
               Message :=
                 To_Unbounded_String
                   ("You can't go through a doorway diagonally.");
            else
               Player := (X, Y);
               Turn := Turn + 1;

               if Map.Tiles (X, Y) = Stairs then
                  Message :=
                    To_Unbounded_String ("There are stairs down here.");
               end if;
            end if;
      end case;

      Look;
   end Move;

   -----------------
   -- Process_Key --
   -----------------

   procedure Process_Key
     (Key  : Key_Code;
      Done : out Boolean)
   is
      function Pressed (C : Character) return Boolean
      is (Key = Character'Pos (C));
   begin
      Done := False;

      if Key = Rose.Keys.Up or else Pressed ('k') then
         Move (0, -1);
      elsif Key = Rose.Keys.Down or else Pressed ('j') then
         Move (0, 1);
      elsif Key = Rose.Keys.Left or else Pressed ('h') then
         Move (-1, 0);
      elsif Key = Rose.Keys.Right or else Pressed ('l') then
         Move (1, 0);
      elsif Key = Rose.Keys.Home or else Pressed ('y') then
         Move (-1, -1);
      elsif Key = Rose.Keys.Page_Up or else Pressed ('u') then
         Move (1, -1);
      elsif Key = Rose.Keys.End_Key or else Pressed ('b') then
         Move (-1, 1);
      elsif Key = Rose.Keys.Page_Down or else Pressed ('n') then
         Move (1, 1);
      elsif Key = Ctrl_L then
         Console.Clear;
      elsif Pressed ('q') then
         Done := Ask ("Quit, and end this game for good? (y/n)");
      end if;
   end Process_Key;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
      Buffer : Ada.Streams.Stream_Element_Array (1 .. Text'Length)
        with Import, Address => Text'Address;
   begin
      if Text'Length > 0 then
         Console.Write (Buffer);
      end if;
   end Put;

   Fits      : Boolean;
   Key       : Rose.Words.Word;
   Modifiers : Rose.Words.Word;
   Done      : Boolean := False;

begin
   Console.Disable_Line_Editing;
   Console.Clear;
   Check_Size (Fits);

   if Fits then
      if Game_Seed = 0 then
         Rose.Clock.Open (Clock_Service.Clock_Cap);
         Game_Seed :=
           Natural (Rose.Clock.Realtime mod Largest_Seed) + 1;
      end if;

      Dice_Rolls.Reset (Dice, Game_Seed);
      Levels.Generation.Generate (Map, Dice);
      Player := Map.Start;
      Look;
      Message :=
        To_Unbounded_String
          ("Explore with the arrow keys, or h j k l y u b n. q quits.");

      loop
         Draw;
         Console.Read_Key (Key, Modifiers);
         Message := Null_Unbounded_String;

         --  A key typed with Alt does nothing.

         if (Modifiers and Rose.Keys.Alt) = 0
           and then Key <= Rose.Keys.Key_Code'Last
         then
            Process_Key (Key, Done);
         end if;
         exit when Done;
      end loop;
   end if;

   Console.Set_Attributes (Bold => False, Reverse_Video => False);
   Console.Clear;
   Console.Enable_Line_Editing;
end Rose.Core.Games.Delve;
