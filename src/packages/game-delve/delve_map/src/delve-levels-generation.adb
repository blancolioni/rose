package body Delve.Levels.Generation is

   Min_Rooms       : constant := 6;
   Min_Columns     : constant := 4;
   Max_Columns     : constant := 12;
   Min_Rows        : constant := 3;
   Max_Rows        : constant := 7;
   Placement_Tries : constant := 100;
   Extra_Tries     : constant := 20;
   Level_Tries     : constant := 100;

   Unreached : constant := -1;

   type Direction is range 1 .. 4;
   --  East, west, south and north.

   DX : constant array (Direction) of Integer := (1, -1, 0, 0);
   DY : constant array (Direction) of Integer := (0, 0, 1, -1);

   Max_Path : constant := Width * Height;

   type Path_Length is range 0 .. Max_Path;
   subtype Path_Index is Path_Length range 1 .. Max_Path;

   type Path_Cells is array (Path_Index) of Position;

   type Path is record
      Cells  : Path_Cells;
      Length : Path_Length := 0;
   end record;
   --  A walk of Length squares, each next to the one before it.

   type Distance_Map is array (X_Coordinate, Y_Coordinate) of Integer;
   type Cell_Flags is array (X_Coordinate, Y_Coordinate) of Boolean;
   type Cell_Positions is array (X_Coordinate, Y_Coordinate) of Position;

   Max_Connections : constant := Max_Rooms + 1;

   type Connection is record
      From : Room_Index := 1;
      To   : Room_Index := 1;
   end record;

   type Connection_Count is range 0 .. Max_Connections;
   subtype Connection_Index is Connection_Count range 1 .. Max_Connections;

   type Connection_Array is array (Connection_Index) of Connection;

   procedure Add_Rooms
     (Item : in out Level;
      Dice : in out Delve.Dice.Generator);
   --  Place between Min_Rooms and Max_Rooms rooms, none within a square of
   --  another's wall, and lay their floors and walls. There are fewer if
   --  they don't fit in Placement_Tries tries.

   function Apart (First, Second : Position) return Natural;
   --  The number of steps from First to Second, not counting diagonals.

   procedure Append_Line
     (Route : in out Path;
      From  : Position;
      To    : Position);
   --  Add the squares from From to To, along a row or a column, to Route,
   --  leaving out From if Route already ends there.

   function Bent_Route
     (Start        : Position;
      Finish       : Position;
      Across_First : Boolean)
      return Path;
   --  The L-shaped walk from Start to Finish: along the row first and then
   --  the column if Across_First, and the other way round if not.

   procedure Carve
     (Item  : in out Level;
      Dice  : in out Delve.Dice.Generator;
      Route : Path);
   --  Make Route a passage: rock becomes corridor, and wall becomes a door.

   function Choose_Door
     (Dice : in out Delve.Dice.Generator)
      return Tile;
   --  A plain door, an open doorway or a hidden door, 70, 20 and 10 times
   --  in 100.

   procedure Connect
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      From    : Room_Index;
      To      : Room_Index;
      Success : out Boolean);
   --  Join two rooms with a passage: an L-shaped one between their centres
   --  if either way round keeps to the rules, and otherwise the shortest
   --  one that does. Success is False if there is none.

   procedure Connect_All
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean);
   --  Join the rooms along a minimum spanning tree of their centres, and
   --  one or two more pairs, for loops. Success is False if a pair can't
   --  be joined.

   function Crossing
     (Owner  : Room;
      Before : Position;
      Cell   : Position;
      After  : Position)
      return Boolean;
   --  Whether a walk through Before, Cell and After, with Cell in the wall
   --  of Owner, goes straight through the wall, between the floor and the
   --  outside.

   function Distances
     (Item : Level;
      From : Position)
      return Distance_Map;
   --  The number of steps from From to each square, through open squares,
   --  or Unreached.

   function Door_Allowed
     (Item  : Level;
      Owner : Room;
      Cell  : Position)
      return Boolean;
   --  Whether a passage can go through Cell, in the wall of Owner: there
   --  is a door there already, or it is wall with no door next to it along
   --  the wall.

   function In_Map (X, Y : Integer) return Boolean;
   --  Whether X and Y are inside the ring of rock at the edge of the map.

   function Listed
     (Pairs : Connection_Array;
      Count : Connection_Count;
      Pair  : Connection)
      return Boolean;
   --  Whether the first Count of Pairs join the rooms of Pair, either way
   --  round.

   procedure Place_Start_And_Stairs
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean);
   --  Put the start in a random room, and the stairs in the room whose
   --  centre is furthest from it by walking. Success is False if some open
   --  square can't be reached from the start.

   function Random_Floor
     (Item : Room;
      Dice : in out Delve.Dice.Generator)
      return Position;
   --  A random square of the floor of Item.

   function Search
     (Item : Level;
      From : Room_Index;
      To   : Room_Index)
      return Path;
   --  The shortest walk from the floor of From to the floor of To that
   --  keeps to the rules, or one of length 0 if there is none.

   function Too_Close (First, Second : Room) return Boolean;
   --  Whether there is less than a square of rock between the walls of
   --  First and Second.

   procedure Try
     (Item    : out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean);
   --  Make a level, with Success False if it doesn't meet the rules.

   function Valid
     (Item  : Level;
      From  : Room_Index;
      To    : Room_Index;
      Route : Path)
      return Boolean;
   --  Whether Route can be a passage from From to To: it starts on the
   --  floor of From and ends on the floor of To, goes through no other
   --  room, and goes through a wall only straight across, where a door is
   --  allowed.

   ---------------
   -- Add_Rooms --
   ---------------

   procedure Add_Rooms
     (Item : in out Level;
      Dice : in out Delve.Dice.Generator)
   is
      Target   : constant Room_Count :=
                   Room_Count (Delve.Dice.Roll (Dice, Min_Rooms, Max_Rooms));
      Tries    : Natural := 0;
      New_Room : Room;
      Clear    : Boolean;
   begin
      while Item.Count < Target and then Tries < Placement_Tries loop
         Tries := Tries + 1;
         New_Room.Columns := Delve.Dice.Roll (Dice, Min_Columns, Max_Columns);
         New_Room.Rows := Delve.Dice.Roll (Dice, Min_Rows, Max_Rows);
         New_Room.Left :=
           Delve.Dice.Roll (Dice, 2, Width - 2 - New_Room.Columns);
         New_Room.Top :=
           Delve.Dice.Roll (Dice, 2, Height - 2 - New_Room.Rows);

         Clear := True;
         for Index in 1 .. Item.Count loop
            if Too_Close (Item.Rooms (Index), New_Room) then
               Clear := False;
            end if;
         end loop;

         if Clear then
            Item.Count := Item.Count + 1;
            Item.Rooms (Item.Count) := New_Room;
         end if;
      end loop;

      for Index in 1 .. Item.Count loop
         declare
            This : constant Room := Item.Rooms (Index);
         begin
            for X in This.Left - 1 .. This.Left + This.Columns loop
               for Y in This.Top - 1 .. This.Top + This.Rows loop
                  Item.Tiles (X, Y) :=
                    (if In_Floor (This, (X, Y)) then Floor else Wall);
               end loop;
            end loop;
         end;
      end loop;
   end Add_Rooms;

   -----------
   -- Apart --
   -----------

   function Apart (First, Second : Position) return Natural is
   begin
      return abs (First.X - Second.X) + abs (First.Y - Second.Y);
   end Apart;

   -----------------
   -- Append_Line --
   -----------------

   procedure Append_Line
     (Route : in out Path;
      From  : Position;
      To    : Position)
   is
      Cell : Position := From;
   begin
      loop
         if Route.Length = 0 or else Route.Cells (Route.Length) /= Cell then
            Route.Length := Route.Length + 1;
            Route.Cells (Route.Length) := Cell;
         end if;
         exit when Cell = To;
         if Cell.X < To.X then
            Cell.X := Cell.X + 1;
         elsif Cell.X > To.X then
            Cell.X := Cell.X - 1;
         elsif Cell.Y < To.Y then
            Cell.Y := Cell.Y + 1;
         else
            Cell.Y := Cell.Y - 1;
         end if;
      end loop;
   end Append_Line;

   ----------------
   -- Bent_Route --
   ----------------

   function Bent_Route
     (Start        : Position;
      Finish       : Position;
      Across_First : Boolean)
      return Path
   is
      Corner : constant Position :=
                 (if Across_First
                  then (Finish.X, Start.Y)
                  else (Start.X, Finish.Y));
      Result : Path;
   begin
      Append_Line (Result, Start, Corner);
      Append_Line (Result, Corner, Finish);
      return Result;
   end Bent_Route;

   -----------
   -- Carve --
   -----------

   procedure Carve
     (Item  : in out Level;
      Dice  : in out Delve.Dice.Generator;
      Route : Path)
   is
   begin
      for Index in 1 .. Route.Length loop
         declare
            Cell : constant Position := Route.Cells (Index);
         begin
            case Item.Tiles (Cell.X, Cell.Y) is
               when Rock =>
                  Item.Tiles (Cell.X, Cell.Y) := Corridor;
               when Wall =>
                  Item.Tiles (Cell.X, Cell.Y) := Choose_Door (Dice);
               when others =>
                  null;
            end case;
         end;
      end loop;
   end Carve;

   -----------------
   -- Choose_Door --
   -----------------

   function Choose_Door
     (Dice : in out Delve.Dice.Generator)
      return Tile
   is
      Chance : constant Positive := Delve.Dice.Roll (Dice, 1, 100);
   begin
      if Chance <= 70 then
         return Door;
      elsif Chance <= 90 then
         return Doorway;
      else
         return Hidden_Door;
      end if;
   end Choose_Door;

   -------------
   -- Connect --
   -------------

   procedure Connect
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      From    : Room_Index;
      To      : Room_Index;
      Success : out Boolean)
   is
      Start  : constant Position := Centre (Item.Rooms (From));
      Finish : constant Position := Centre (Item.Rooms (To));
      Across : constant Boolean := Delve.Dice.Roll (Dice, 0, 1) = 0;
      Route  : Path := Bent_Route (Start, Finish, Across);
   begin
      if not Valid (Item, From, To, Route) then
         Route := Bent_Route (Start, Finish, not Across);
         if not Valid (Item, From, To, Route) then
            Route := Search (Item, From, To);
            if not Valid (Item, From, To, Route) then
               Route.Length := 0;
            end if;
         end if;
      end if;

      Success := Route.Length > 0;
      if Success then
         Carve (Item, Dice, Route);
      end if;
   end Connect;

   -----------------
   -- Connect_All --
   -----------------

   procedure Connect_All
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean)
   is
      Joined    : array (Room_Index) of Boolean := (others => False);
      Pairs     : Connection_Array;
      Count     : Connection_Count := 0;
      Best      : Natural;
      Best_Pair : Connection;
      Extra     : Natural;
      Tries     : Natural := 0;
      Pair      : Connection;
   begin
      Joined (1) := True;
      while Count < Connection_Count (Item.Count) - 1 loop
         Best := Natural'Last;
         for From in 1 .. Item.Count loop
            for To in 1 .. Item.Count loop
               declare
                  Distance : constant Natural :=
                               Apart (Centre (Item.Rooms (From)),
                                      Centre (Item.Rooms (To)));
               begin
                  if Joined (From) and then not Joined (To)
                    and then Distance < Best
                  then
                     Best := Distance;
                     Best_Pair := (From, To);
                  end if;
               end;
            end loop;
         end loop;
         Count := Count + 1;
         Pairs (Count) := Best_Pair;
         Joined (Best_Pair.To) := True;
      end loop;

      Extra := Delve.Dice.Roll (Dice, 1, 2);
      while Extra > 0 and then Tries < Extra_Tries loop
         Tries := Tries + 1;
         Pair.From :=
           Room_Index (Delve.Dice.Roll (Dice, 1, Integer (Item.Count)));
         Pair.To :=
           Room_Index (Delve.Dice.Roll (Dice, 1, Integer (Item.Count)));
         if Pair.From /= Pair.To and then not Listed (Pairs, Count, Pair) then
            Count := Count + 1;
            Pairs (Count) := Pair;
            Extra := Extra - 1;
         end if;
      end loop;

      for Index in 1 .. Count loop
         Connect (Item, Dice, Pairs (Index).From, Pairs (Index).To, Success);
         if not Success then
            return;
         end if;
      end loop;
      Success := True;
   end Connect_All;

   --------------
   -- Crossing --
   --------------

   function Crossing
     (Owner  : Room;
      Before : Position;
      Cell   : Position;
      After  : Position)
      return Boolean
   is
      Straight : constant Boolean :=
                   Before.X - Cell.X = Cell.X - After.X
                   and then Before.Y - Cell.Y = Cell.Y - After.Y;
   begin
      return Straight
        and then In_Floor (Owner, Before) /= In_Floor (Owner, After)
        and then not In_Wall (Owner, Before)
        and then not In_Wall (Owner, After);
   end Crossing;

   ---------------
   -- Distances --
   ---------------

   function Distances
     (Item : Level;
      From : Position)
      return Distance_Map
   is
      Result : Distance_Map := (others => (others => Unreached));
      Queue  : Path_Cells;
      Head   : Path_Length := 0;
      Tail   : Path_Length := 1;
      Cell   : Position;
   begin
      Result (From.X, From.Y) := 0;
      Queue (1) := From;
      while Head < Tail loop
         Head := Head + 1;
         Cell := Queue (Head);
         for Way in Direction loop
            declare
               X : constant Integer := Cell.X + DX (Way);
               Y : constant Integer := Cell.Y + DY (Way);
            begin
               if X in X_Coordinate and then Y in Y_Coordinate
                 and then Is_Open (Item.Tiles (X, Y))
                 and then Result (X, Y) = Unreached
               then
                  Result (X, Y) := Result (Cell.X, Cell.Y) + 1;
                  Tail := Tail + 1;
                  Queue (Tail) := (X, Y);
               end if;
            end;
         end loop;
      end loop;
      return Result;
   end Distances;

   ------------------
   -- Door_Allowed --
   ------------------

   function Door_Allowed
     (Item  : Level;
      Owner : Room;
      Cell  : Position)
      return Boolean
   is
      Upright : constant Boolean :=
                  Cell.X = Owner.Left - 1
                  or else Cell.X = Owner.Left + Owner.Columns;
      --  Whether Cell is in the left or right wall, which runs up and down.
      Before  : constant Position :=
                  (if Upright
                   then (Cell.X, Cell.Y - 1)
                   else (Cell.X - 1, Cell.Y));
      After   : constant Position :=
                  (if Upright
                   then (Cell.X, Cell.Y + 1)
                   else (Cell.X + 1, Cell.Y));
   begin
      case Item.Tiles (Cell.X, Cell.Y) is
         when Door | Doorway | Hidden_Door =>
            return True;
         when Wall =>
            return Item.Tiles (Before.X, Before.Y)
                     not in Door | Doorway | Hidden_Door
              and then Item.Tiles (After.X, After.Y)
                         not in Door | Doorway | Hidden_Door;
         when others =>
            return False;
      end case;
   end Door_Allowed;

   --------------
   -- Generate --
   --------------

   procedure Generate
     (Item : out Level;
      Dice : in out Delve.Dice.Generator)
   is
      Tries   : Natural := 0;
      Success : Boolean;
   begin
      loop
         Try (Item, Dice, Success);
         exit when Success;
         Tries := Tries + 1;
         if Tries = Level_Tries then
            raise Program_Error with "delve: no level that meets the rules";
         end if;
      end loop;
   end Generate;

   ------------
   -- In_Map --
   ------------

   function In_Map (X, Y : Integer) return Boolean is
   begin
      return X in 1 .. Width - 2 and then Y in 1 .. Height - 2;
   end In_Map;

   ------------
   -- Listed --
   ------------

   function Listed
     (Pairs : Connection_Array;
      Count : Connection_Count;
      Pair  : Connection)
      return Boolean
   is
   begin
      for Index in 1 .. Count loop
         if (Pairs (Index).From = Pair.From
             and then Pairs (Index).To = Pair.To)
           or else (Pairs (Index).From = Pair.To
                    and then Pairs (Index).To = Pair.From)
         then
            return True;
         end if;
      end loop;
      return False;
   end Listed;

   ----------------------------
   -- Place_Start_And_Stairs --
   ----------------------------

   procedure Place_Start_And_Stairs
     (Item    : in out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean)
   is
      Start_Room : constant Room_Index :=
                     Room_Index
                       (Delve.Dice.Roll (Dice, 1, Integer (Item.Count)));
      Walks      : Distance_Map;
      Far        : Room_Index := Start_Room;
      Farthest   : Integer := Unreached;
   begin
      Item.Start := Random_Floor (Item.Rooms (Start_Room), Dice);
      Walks := Distances (Item, Item.Start);

      for X in X_Coordinate loop
         for Y in Y_Coordinate loop
            if Is_Open (Item.Tiles (X, Y)) and then Walks (X, Y) = Unreached
            then
               Success := False;
               return;
            end if;
         end loop;
      end loop;

      for Index in 1 .. Item.Count loop
         declare
            Middle : constant Position := Centre (Item.Rooms (Index));
         begin
            if Index /= Start_Room
              and then Walks (Middle.X, Middle.Y) > Farthest
            then
               Farthest := Walks (Middle.X, Middle.Y);
               Far := Index;
            end if;
         end;
      end loop;

      Item.Stairs := Random_Floor (Item.Rooms (Far), Dice);
      Item.Tiles (Item.Stairs.X, Item.Stairs.Y) := Stairs;
      Success := True;
   end Place_Start_And_Stairs;

   ------------------
   -- Random_Floor --
   ------------------

   function Random_Floor
     (Item : Room;
      Dice : in out Delve.Dice.Generator)
      return Position
   is
      X : constant X_Coordinate :=
            Delve.Dice.Roll (Dice, Item.Left, Item.Left + Item.Columns - 1);
      Y : constant Y_Coordinate :=
            Delve.Dice.Roll (Dice, Item.Top, Item.Top + Item.Rows - 1);
   begin
      return (X, Y);
   end Random_Floor;

   ------------
   -- Search --
   ------------

   function Search
     (Item : Level;
      From : Room_Index;
      To   : Room_Index)
      return Path
   is
      Source   : constant Room := Item.Rooms (From);
      Target   : constant Room := Item.Rooms (To);
      Seen     : Cell_Flags := (others => (others => False));
      Parent   : Cell_Positions;
      Via      : Cell_Positions;
      Has_Via  : Cell_Flags := (others => (others => False));
      Queue    : Path_Cells;
      Head     : Path_Length := 0;
      Tail     : Path_Length := 0;
      Cell     : Position;
      Goal     : Position;
      Found    : Boolean := False;
      Reversed : Path;
      Result   : Path;
   begin
      --  A breadth-first search from every square of the floor of From.
      --  A step into a wall is taken together with the step after it,
      --  straight on, and Via keeps the square of wall it went through.

      for X in Source.Left .. Source.Left + Source.Columns - 1 loop
         for Y in Source.Top .. Source.Top + Source.Rows - 1 loop
            Seen (X, Y) := True;
            Tail := Tail + 1;
            Queue (Tail) := (X, Y);
         end loop;
      end loop;

      while Head < Tail and then not Found loop
         Head := Head + 1;
         Cell := Queue (Head);
         for Way in Direction loop
            exit when Found;
            declare
               X      : constant Integer := Cell.X + DX (Way);
               Y      : constant Integer := Cell.Y + DY (Way);
               Next_X : constant Integer := X + DX (Way);
               Next_Y : constant Integer := Y + DY (Way);
            begin
               if In_Map (X, Y) and then not Seen (X, Y) then
                  declare
                     Step  : constant Position := (X, Y);
                     Owner : constant Room_Count := Room_At (Item, Step);
                  begin
                     if Owner = 0 then
                        Seen (X, Y) := True;
                        Parent (X, Y) := Cell;
                        Tail := Tail + 1;
                        Queue (Tail) := Step;
                     elsif In_Map (Next_X, Next_Y)
                       and then not Seen (Next_X, Next_Y)
                       and then Door_Allowed (Item, Item.Rooms (Owner), Step)
                     then
                        declare
                           Next : constant Position := (Next_X, Next_Y);
                        begin
                           if Owner = From
                             and then In_Floor (Source, Cell)
                             and then Room_At (Item, Next) = 0
                           then
                              Seen (Next_X, Next_Y) := True;
                              Parent (Next_X, Next_Y) := Cell;
                              Via (Next_X, Next_Y) := Step;
                              Has_Via (Next_X, Next_Y) := True;
                              Tail := Tail + 1;
                              Queue (Tail) := Next;
                           elsif Owner = To
                             and then Room_At (Item, Cell) = 0
                             and then In_Floor (Target, Next)
                           then
                              Parent (Next_X, Next_Y) := Cell;
                              Via (Next_X, Next_Y) := Step;
                              Has_Via (Next_X, Next_Y) := True;
                              Goal := Next;
                              Found := True;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end loop;

      if not Found then
         return Result;
      end if;

      Cell := Goal;
      loop
         Reversed.Length := Reversed.Length + 1;
         Reversed.Cells (Reversed.Length) := Cell;
         exit when In_Floor (Source, Cell);
         if Has_Via (Cell.X, Cell.Y) then
            Reversed.Length := Reversed.Length + 1;
            Reversed.Cells (Reversed.Length) := Via (Cell.X, Cell.Y);
         end if;
         Cell := Parent (Cell.X, Cell.Y);
      end loop;

      Result.Length := Reversed.Length;
      for Index in 1 .. Reversed.Length loop
         Result.Cells (Index) :=
           Reversed.Cells (Reversed.Length - Index + 1);
      end loop;
      return Result;
   end Search;

   ---------------
   -- Too_Close --
   ---------------

   function Too_Close (First, Second : Room) return Boolean is
      First_Left    : constant Integer := First.Left - 1;
      First_Right   : constant Integer := First.Left + First.Columns;
      First_Top     : constant Integer := First.Top - 1;
      First_Bottom  : constant Integer := First.Top + First.Rows;
      Second_Left   : constant Integer := Second.Left - 1;
      Second_Right  : constant Integer := Second.Left + Second.Columns;
      Second_Top    : constant Integer := Second.Top - 1;
      Second_Bottom : constant Integer := Second.Top + Second.Rows;
   begin
      return not (First_Right + 1 < Second_Left
                  or else Second_Right + 1 < First_Left
                  or else First_Bottom + 1 < Second_Top
                  or else Second_Bottom + 1 < First_Top);
   end Too_Close;

   ---------
   -- Try --
   ---------

   procedure Try
     (Item    : out Level;
      Dice    : in out Delve.Dice.Generator;
      Success : out Boolean)
   is
   begin
      Item := (others => <>);
      Add_Rooms (Item, Dice);
      if Item.Count < Min_Rooms then
         Success := False;
         return;
      end if;

      Connect_All (Item, Dice, Success);
      if Success then
         Place_Start_And_Stairs (Item, Dice, Success);
      end if;
   end Try;

   -----------
   -- Valid --
   -----------

   function Valid
     (Item  : Level;
      From  : Room_Index;
      To    : Room_Index;
      Route : Path)
      return Boolean
   is
   begin
      if Route.Length < 3
        or else not In_Floor (Item.Rooms (From), Route.Cells (1))
        or else not In_Floor (Item.Rooms (To), Route.Cells (Route.Length))
      then
         return False;
      end if;

      for Index in 2 .. Route.Length - 1 loop
         declare
            Cell  : constant Position := Route.Cells (Index);
            Owner : constant Room_Count := Room_At (Item, Cell);
         begin
            if not In_Map (Cell.X, Cell.Y) then
               return False;
            elsif Owner = 0 then
               null;
            elsif Owner /= From and then Owner /= To then
               return False;
            elsif In_Wall (Item.Rooms (Owner), Cell)
              and then not
                (Crossing (Item.Rooms (Owner), Route.Cells (Index - 1),
                           Cell, Route.Cells (Index + 1))
                 and then Door_Allowed (Item, Item.Rooms (Owner), Cell))
            then
               return False;
            end if;
         end;
      end loop;
      return True;
   end Valid;

end Delve.Levels.Generation;
