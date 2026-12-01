with Ada.Text_IO;

with Delve.Dice;
with Delve.Levels.Generation;
with Delve.Monsters;
with Delve.Vision;

procedure Rose.Core.Games.Delve_Map
  (Seed  : Natural;
   Rooms : Boolean := False;
   Seen     : Boolean := False;
   Monsters : Boolean := False)
is
   use Delve.Levels;

   Dice  : Delve.Dice.Generator;
   Map   : Level;
   Sight : Delve.Vision.Sight_Map;
   Rats  : Delve.Monsters.Monster_List;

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
              Delve.Monsters.Monster_At (Rats, (X, Y));
         begin
            if Index /= 0 then
               return Delve.Monsters.Symbol (Rats.Element (Index).Kind);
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
   Delve.Dice.Reset (Dice, Seed);
   Delve.Levels.Generation.Generate (Map, Dice);
   Delve.Monsters.Place (Map, Dice, Rats);
   Delve.Vision.Look
     (Map, Map.Start, Delve.Vision.Default_Radius, Sight);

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
end Rose.Core.Games.Delve_Map;
