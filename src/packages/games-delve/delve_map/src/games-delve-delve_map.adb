with Ada.Text_IO;

with Delve.Dice;
with Delve.Levels.Generation;
with Delve.Monsters;
with Delve.Vision;

procedure Games.Delve.Delve_Map
  (Seed  : Natural;
   Rooms : Boolean := False;
   Seen     : Boolean := False;
   Monsters : Boolean := False)
is
   --  The package Games.Delve, this procedure's parent, hides the package
   --  Delve, so the game's packages are named from Standard (#2239).

   package Bestiary renames Standard.Delve.Monsters;
   package Dice_Rolls renames Standard.Delve.Dice;
   package Levels renames Standard.Delve.Levels;
   package Vision renames Standard.Delve.Vision;

   use Levels;

   Dice  : Dice_Rolls.Generator;
   Map   : Level;
   Sight : Vision.Sight_Map;
   Rats  : Bestiary.Monster_List;

   function Glyph
     (X : X_Coordinate;
      Y : Y_Coordinate)
      return Character;
   --  The character for the square of Map at X, Y, or a space if Seen
   --  is True and it can't be seen from the start. If Monsters is True,
   --  a monster there is drawn instead of the square.

   function Image (Value : Natural) return String;
   --  Value in decimal, without a leading space.

   -----------
   -- Glyph --
   -----------

   function Glyph
     (X : X_Coordinate;
      Y : Y_Coordinate)
      return Character
   is
   begin
      if Seen and then not Sight (X, Y) then
         return ' ';
      end if;

      if X = Map.Start.X and then Y = Map.Start.Y then
         return '@';
      end if;

      if Monsters then
         declare
            Index : constant Natural :=
              Bestiary.Monster_At (Rats, (X, Y));
         begin
            if Index /= 0 then
               return Bestiary.Symbol (Rats.Element (Index).Kind);
            end if;
         end;
      end if;

      case Map.Tiles (X, Y) is
         when Rock =>
            return ' ';
         when Wall =>
            return '#';
         when Floor | Corridor =>
            return '.';
         when Door =>
            return '+';
         when Open_Door =>
            return '/';
         when Doorway =>
            return ''';
         when Hidden_Door =>
            return '=';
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

begin
   Dice_Rolls.Reset (Dice, Seed);
   Levels.Generation.Generate (Map, Dice);
   Bestiary.Place (Map, Dice, Rats);
   Vision.Look
     (Map, Map.Start, Vision.Default_Radius, Sight);

   for Y in Y_Coordinate loop
      declare
         Line : String (1 .. Width);
         Last : Natural := 0;
      begin
         for X in X_Coordinate loop
            Line (X + 1) := Glyph (X, Y);
            if Line (X + 1) /= ' ' then
               Last := X + 1;
            end if;
         end loop;
         Ada.Text_IO.Put_Line (Line (1 .. Last));
      end;
   end loop;

   if Rooms then
      for Index in 1 .. Map.Count loop
         declare
            This : constant Room := Map.Rooms (Index);
         begin
            Ada.Text_IO.Put_Line
              (Image (This.Left) & " " & Image (This.Top) & " "
               & Image (This.Columns) & " " & Image (This.Rows));
         end;
      end loop;
   end if;

   Ada.Text_IO.Flush;
end Games.Delve.Delve_Map;
