--  Delve, a small roguelike (#1040): an @ explores a level of rooms and
--  passages made from a seed, seeing what is in sight and remembering what
--  it has seen (#1272), and fights the rats there until it or they are
--  dead (#1273). The screen is drawn through the console's Terminal
--  (#734), as kilo draws it, and keys are read as code points (Rose.Keys).
--  There is no save file: a checkpoint keeps the game, and quitting or
--  dying ends it.

with Ada.Streams;
with Ada.Strings.Unbounded;

with Delve.Combat;
with Delve.Dice;
with Delve.Levels.Generation;
with Delve.Monsters;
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
   pragma Unreferenced (Clock_Service);
   --  The generated main has opened the role's clock for Rose.Clock and
   --  Ada.Calendar (#1455).

   --  This procedure's name hides the package Delve, so the game's
   --  packages are named from Standard.

   package Bestiary renames Standard.Delve.Monsters;
   package Combat renames Standard.Delve.Combat;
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

   More : constant String := " --More--";
   --  The end of a message line that has more after it.

   Action_Cost : constant := 100;
   --  The energy that an action takes. Each tick, the player and each
   --  monster gain energy at their speed, and act when they have this
   --  much.

   Player_Speed : constant := 100;

   Regeneration_Turns : constant := 20;
   --  The player gets back a hit point each time this many turns pass.

   type Ability is (Might, Agility, Toughness, Wits);

   Abilities : constant array (Ability) of Integer := (others => 0);
   --  The player's abilities. Character creation (#1277) will choose
   --  them; until then they are all 0.

   Max_Hit_Points : constant Positive := 10 + 3 * Abilities (Toughness);
   Defence        : constant Positive := 10 + Abilities (Agility);

   Bare_Hands : constant Dice_Rolls.Throw := (Count => 1, Sides => 3);
   --  The damage the player does without a weapon. Weapons come in
   --  #1274.

   subtype Step is Integer range -1 .. 1;

   Unreachable : constant Natural := Natural'Last;

   type Distance_Map is array (X_Coordinate, Y_Coordinate) of Natural;

   type Position_Array is array (1 .. Width * Height) of Position;

   Dice       : Dice_Rolls.Generator;
   Map        : Level;
   Player     : Position;
   Turn       : Natural := 0;
   Game_Seed  : Natural := Seed;
   Hit_Points : Integer := Max_Hit_Points;
   Energy     : Natural := Action_Cost;

   Monsters   : Bestiary.Monster_List;

   Killer     : Unbounded_String;
   --  What killed the player, such as "a rat".

   Distance   : Distance_Map;
   --  How many steps each square is from the player, or Unreachable.
   --  It's found again each time the player acts.

   Queue      : Position_Array;
   --  The squares that Find_Distances has still to go from.

   Visible   : Vision.Sight_Map := (others => (others => False));
   --  The squares that the player can see now.

   Known     : Vision.Sight_Map := (others => (others => False));
   Memory    : Tile_Map := (others => (others => Rock));
   --  The squares that the player has seen, and each one as it was when
   --  it was last seen. Monsters aren't remembered: they are drawn only
   --  while they are in sight.

   Message   : Unbounded_String;
   --  What has happened since the last key, shown on the message line.

   procedure Act (Monster : in out Bestiary.Monster);
   --  Monster takes an action. It attacks the player if it can reach
   --  them; otherwise, if it is awake, it steps towards them, and if not,
   --  it wanders. A monster wakes when the player can see it.

   function Ask (Question : String) return Boolean;
   --  Show Question on the message line, and wait for a key: True if it
   --  is y.

   procedure Check_Size (Fits : out Boolean);
   --  Fits is True if the screen is big enough for the game. If it isn't,
   --  say so, and wait for a key.

   procedure Draw (Line : String);
   --  Draw Line on the message line, the map as the player sees and
   --  remembers it, and the status line, and put the cursor on the
   --  player.

   procedure Find_Distances;
   --  Find how far each square is from the player, walking.

   function Glyph (Item : Tile) return Character;
   --  The character a square of Item is drawn with. A hidden door looks
   --  like wall.

   procedure Hit (Index : Positive);
   --  The player attacks the monster at Index in Monsters.

   function Image (Value : Natural) return String;
   --  Value in decimal, without a leading space.

   procedure Look;
   --  Find what the player can see, and remember it. The player sees
   --  as far as the default radius, plus their Wits.

   procedure Move
     (DX    : Step;
      DY    : Step;
      Acted : out Boolean);
   --  Move the player a square, if nothing is in the way, attack the
   --  monster there, or open the door there. Acted is True if that took a
   --  turn; bumping into a wall doesn't.

   procedure Pass_Time;
   --  Let the monsters act until the player has the energy to act again,
   --  or is dead.

   procedure Process_Key
     (Key   : Key_Code;
      Acted : out Boolean;
      Done  : out Boolean);
   --  Do what Key does. Acted is True if it took a turn, and Done is True
   --  if the game ends.

   procedure Put (Text : String);
   --  Write Text at the cursor.

   procedure Say (Text : String);
   --  Add Text to the message line.

   procedure Show_Death;
   --  Say what killed the player, after how many turns, and the seed, and
   --  wait for a key.

   procedure Show_Messages (Wait_At_End : Boolean);
   --  Draw the screen with the message line. If the messages don't fit
   --  on a line, show them a line at a time, each but the last ending
   --  with --More-- and waiting for a key. If Wait_At_End is True, the
   --  last line does that too.

   procedure Wait_For_Key;
   --  Wait for a key, and forget it.

   ---------
   -- Act --
   ---------

   procedure Act (Monster : in out Bestiary.Monster) is
      Stats : Bestiary.Monster_Stats renames Bestiary.Stats (Monster.Kind);
      Name  : constant String := Bestiary.Name (Monster.Kind);

      function Free (Place : Position) return Boolean
      is (Can_Step (Map, Monster.Place, Place)
          and then Place /= Player
          and then Bestiary.Monster_At (Monsters, Place) = 0);
      --  Whether Monster can step onto Place.

   begin
      if Visible (Monster.Place.X, Monster.Place.Y) then
         Monster.Awake := True;
      end if;

      if Can_Step (Map, Monster.Place, Player) then
         declare
            Result : constant Combat.Outcome :=
              Combat.Attack
                (Dice, Stats.To_Hit, Defence, Stats.Damage, 0);
         begin
            if Result.Hit then
               Hit_Points := Hit_Points - Result.Damage;
               Say ("The " & Name & " "
                    & Bestiary.Attack_Verb (Monster.Kind) & " you.");
               if Hit_Points <= 0 then
                  Killer := To_Unbounded_String ("a " & Name);
               end if;
            else
               Say ("The " & Name & " misses you.");
            end if;
         end;

      elsif Monster.Awake
        and then Distance (Monster.Place.X, Monster.Place.Y) /= Unreachable
      then
         declare
            Best : Position := Monster.Place;
         begin
            for DY in Step loop
               for DX in Step loop
                  declare
                     X : constant Integer := Monster.Place.X + DX;
                     Y : constant Integer := Monster.Place.Y + DY;
                  begin
                     if X in X_Coordinate and then Y in Y_Coordinate
                       and then Distance (X, Y) < Distance (Best.X, Best.Y)
                       and then Free ((X, Y))
                     then
                        Best := (X, Y);
                     end if;
                  end;
               end loop;
            end loop;
            Monster.Place := Best;
         end;

      else
         declare
            DX : constant Step := Dice_Rolls.Roll (Dice, -1, 1);
            DY : constant Step := Dice_Rolls.Roll (Dice, -1, 1);
            X  : constant Integer := Monster.Place.X + DX;
            Y  : constant Integer := Monster.Place.Y + DY;
         begin
            if X in X_Coordinate and then Y in Y_Coordinate
              and then Free ((X, Y))
            then
               Monster.Place := (X, Y);
            end if;
         end;
      end if;
   end Act;

   ---------
   -- Ask --
   ---------

   function Ask (Question : String) return Boolean is
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word;
   begin
      Message := To_Unbounded_String (Question);
      Show_Messages (Wait_At_End => False);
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
   begin
      Console.Get_Size (Columns, Rows);
      Fits := Columns >= Min_Columns and then Rows >= Min_Rows;

      if not Fits then
         Put ("Delve needs a screen of at least"
              & Natural'Image (Min_Columns) & " by"
              & Natural'Image (Min_Rows) & "; this one is"
              & Rose.Words.Word'Image (Columns) & " by"
              & Rose.Words.Word'Image (Rows) & ". Press a key.");
         Wait_For_Key;
      end if;
   end Check_Size;

   ----------
   -- Draw --
   ----------

   procedure Draw (Line : String) is
      Bold : Boolean := False;
   begin
      Console.Set_Attributes (Bold => False, Reverse_Video => False);
      Console.Move_Cursor (0, 0);
      Put (Line);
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
                  declare
                     Index : constant Natural :=
                       Bestiary.Monster_At (Monsters, (X, Y));
                  begin
                     if Index = 0 then
                        Glyphs (X + 1) := Glyph (Map.Tiles (X, Y));
                     else
                        Glyphs (X + 1) :=
                          Bestiary.Symbol (Monsters.Element (Index).Kind);
                     end if;
                  end;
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
      Put ("HP " & Image (Integer'Max (Hit_Points, 0))
           & "/" & Image (Max_Hit_Points)
           & "   Seed " & Image (Game_Seed) & "   Turn " & Image (Turn));
      Console.Clear_To_End_Of_Line;

      Console.Move_Cursor
        (Rose.Words.Word (Player.X), Rose.Words.Word (Map_Top + Player.Y));
   end Draw;

   --------------------
   -- Find_Distances --
   --------------------

   procedure Find_Distances is
      Head : Positive := 1;
      Tail : Positive := 1;
   begin
      Distance := (others => (others => Unreachable));
      Distance (Player.X, Player.Y) := 0;
      Queue (1) := Player;

      while Head <= Tail loop
         declare
            From : constant Position := Queue (Head);
         begin
            Head := Head + 1;

            for DY in Step loop
               for DX in Step loop
                  declare
                     X : constant Integer := From.X + DX;
                     Y : constant Integer := From.Y + DY;
                  begin
                     if X in X_Coordinate and then Y in Y_Coordinate
                       and then Distance (X, Y) = Unreachable
                       and then Can_Step (Map, From, (X, Y))
                     then
                        Distance (X, Y) := Distance (From.X, From.Y) + 1;
                        Tail := Tail + 1;
                        Queue (Tail) := (X, Y);
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end loop;
   end Find_Distances;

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

   ---------
   -- Hit --
   ---------

   procedure Hit (Index : Positive) is
      Monster : Bestiary.Monster := Monsters.Element (Index);
      Name    : constant String := Bestiary.Name (Monster.Kind);
      Result  : constant Combat.Outcome :=
        Combat.Attack
          (Dice, Abilities (Might), Bestiary.Stats (Monster.Kind).Defence,
           Bare_Hands, Abilities (Might));
   begin
      if not Result.Hit then
         Say ("You miss the " & Name & ".");
      elsif Result.Damage >= Monster.Hit_Points then
         Say ("You kill the " & Name & ".");
         Monsters.Delete (Index);
         return;
      else
         Monster.Hit_Points := Monster.Hit_Points - Result.Damage;
         Say ("You hit the " & Name & ".");
      end if;

      Monster.Awake := True;
      Monsters.Replace_Element (Index, Monster);
   end Hit;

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
      Vision.Look
        (Map, Player, Vision.Default_Radius + Abilities (Wits), Visible);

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
     (DX    : Step;
      DY    : Step;
      Acted : out Boolean)
   is
      X        : constant Integer := Player.X + DX;
      Y        : constant Integer := Player.Y + DY;
      Diagonal : constant Boolean := DX /= 0 and then DY /= 0;
   begin
      Acted := False;

      if X not in X_Coordinate or else Y not in Y_Coordinate then
         return;
      end if;

      declare
         Index : constant Natural := Bestiary.Monster_At (Monsters, (X, Y));
      begin
         if Index /= 0 then
            if Can_Step (Map, Player, (X, Y)) then
               Hit (Index);
               Acted := True;
            else
               Say ("You can't reach the "
                    & Bestiary.Name (Monsters.Element (Index).Kind)
                    & " from here.");
            end if;
            return;
         end if;
      end;

      case Map.Tiles (X, Y) is
         when Rock | Wall | Hidden_Door =>
            null;

         when Door =>
            if Diagonal then
               Say ("You can't reach the door from here.");
            else
               Map.Tiles (X, Y) := Open_Door;
               Say ("The door opens.");
               Acted := True;
            end if;

         when Floor | Corridor | Open_Door | Doorway | Stairs =>
            if Can_Step (Map, Player, (X, Y)) then
               Player := (X, Y);
               Acted := True;

               if Map.Tiles (X, Y) = Stairs then
                  Say ("There are stairs down here.");
               end if;
            else
               Say ("You can't go through a doorway diagonally.");
            end if;
      end case;

      Look;
   end Move;

   ---------------
   -- Pass_Time --
   ---------------

   procedure Pass_Time is
   begin
      Find_Distances;

      while Energy < Action_Cost and then Hit_Points > 0 loop
         Energy := Energy + Player_Speed;

         for Index in Monsters.First_Index .. Monsters.Last_Index loop
            declare
               Monster : Bestiary.Monster := Monsters.Element (Index);
            begin
               Monster.Energy :=
                 Monster.Energy + Bestiary.Stats (Monster.Kind).Speed;

               while Monster.Energy >= Action_Cost
                 and then Hit_Points > 0
               loop
                  Monster.Energy := Monster.Energy - Action_Cost;
                  Act (Monster);
               end loop;

               Monsters.Replace_Element (Index, Monster);
            end;
         end loop;
      end loop;
   end Pass_Time;

   -----------------
   -- Process_Key --
   -----------------

   procedure Process_Key
     (Key   : Key_Code;
      Acted : out Boolean;
      Done  : out Boolean)
   is
      function Pressed (C : Character) return Boolean
      is (Key = Character'Pos (C));
   begin
      Acted := False;
      Done := False;

      if Key = Rose.Keys.Up or else Pressed ('k') then
         Move (0, -1, Acted);
      elsif Key = Rose.Keys.Down or else Pressed ('j') then
         Move (0, 1, Acted);
      elsif Key = Rose.Keys.Left or else Pressed ('h') then
         Move (-1, 0, Acted);
      elsif Key = Rose.Keys.Right or else Pressed ('l') then
         Move (1, 0, Acted);
      elsif Key = Rose.Keys.Home or else Pressed ('y') then
         Move (-1, -1, Acted);
      elsif Key = Rose.Keys.Page_Up or else Pressed ('u') then
         Move (1, -1, Acted);
      elsif Key = Rose.Keys.End_Key or else Pressed ('b') then
         Move (-1, 1, Acted);
      elsif Key = Rose.Keys.Page_Down or else Pressed ('n') then
         Move (1, 1, Acted);
      elsif Pressed ('.') or else Pressed ('s') then
         Acted := True;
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

   ---------
   -- Say --
   ---------

   procedure Say (Text : String) is
   begin
      if Length (Message) > 0 then
         Append (Message, " ");
      end if;
      Append (Message, Text);
   end Say;

   ----------------
   -- Show_Death --
   ----------------

   procedure Show_Death is
   begin
      Console.Set_Attributes (Bold => False, Reverse_Video => False);
      Console.Clear;
      Console.Move_Cursor (0, 1);
      Put ("You have died.");
      Console.Move_Cursor (0, 3);
      Put ("Killed by " & To_String (Killer) & " after "
           & Image (Turn) & (if Turn = 1 then " turn." else " turns."));
      Console.Move_Cursor (0, 4);
      Put ("Seed " & Image (Game_Seed) & ".");
      Console.Move_Cursor (0, 6);
      Put ("The game is over. Press a key.");
      Wait_For_Key;
   end Show_Death;

   -------------------
   -- Show_Messages --
   -------------------

   procedure Show_Messages (Wait_At_End : Boolean) is
      Text  : constant String := To_String (Message);
      Room  : constant Positive := Width - More'Length;
      First : Positive := Text'First;
      Cut   : Positive;
   begin
      while Text'Last - First + 1 > Width
        or else (Wait_At_End and then Text'Last - First + 1 > Room)
      loop
         --  Text (First .. First + Room - 1) fits before --More--. Break
         --  it at the last space that leaves it fitting, or in the middle
         --  of a word if there is none.

         Cut := First + Room;
         while Cut > First and then Text (Cut) /= ' ' loop
            Cut := Cut - 1;
         end loop;

         if Cut = First then
            Draw (Text (First .. First + Room - 1) & More);
            First := First + Room;
         else
            Draw (Text (First .. Cut - 1) & More);
            First := Cut + 1;
         end if;

         Wait_For_Key;
      end loop;

      if Wait_At_End then
         Draw (Text (First .. Text'Last) & More);
         Wait_For_Key;
      else
         Draw (Text (First .. Text'Last));
      end if;
   end Show_Messages;

   ------------------
   -- Wait_For_Key --
   ------------------

   procedure Wait_For_Key is
      Key       : Rose.Words.Word;
      Modifiers : Rose.Words.Word;
   begin
      Console.Read_Key (Key, Modifiers);
   end Wait_For_Key;

   Fits      : Boolean;
   Key       : Rose.Words.Word;
   Modifiers : Rose.Words.Word;
   Acted     : Boolean;
   Done      : Boolean := False;

begin
   Console.Disable_Line_Editing;
   Console.Clear;
   Check_Size (Fits);

   if Fits then
      if Game_Seed = 0 then
         Game_Seed :=
           Natural (Rose.Clock.Realtime mod Largest_Seed) + 1;
      end if;

      Dice_Rolls.Reset (Dice, Game_Seed);
      Levels.Generation.Generate (Map, Dice);
      Bestiary.Place (Map, Dice, Monsters);
      Player := Map.Start;
      Look;
      Say ("Move with the arrow keys or h j k l y u b n. . waits, q quits.");

      loop
         Show_Messages (Wait_At_End => False);
         Console.Read_Key (Key, Modifiers);
         Message := Null_Unbounded_String;

         --  A key typed with Alt does nothing.

         Acted := False;
         if (Modifiers and Rose.Keys.Alt) = 0
           and then Key <= Rose.Keys.Key_Code'Last
         then
            Process_Key (Key, Acted, Done);
         end if;
         exit when Done;

         if Acted then
            Turn := Turn + 1;
            Energy := Energy - Action_Cost;

            if Turn mod Regeneration_Turns = 0
              and then Hit_Points < Max_Hit_Points
            then
               Hit_Points := Hit_Points + 1;
            end if;

            Pass_Time;

            if Hit_Points <= 0 then
               Say ("You die.");
               Show_Messages (Wait_At_End => True);
               Show_Death;
               exit;
            end if;
         end if;
      end loop;
   end if;

   Console.Set_Attributes (Bold => False, Reverse_Video => False);
   Console.Clear;
   Console.Enable_Line_Editing;
end Rose.Core.Games.Delve;
