package Delve.Levels is

   --  A level: a map of squares, with rooms joined by passages, a place to
   --  start, and stairs down (#1040, #1271).

   Width  : constant := 80;
   Height : constant := 21;

   subtype X_Coordinate is Natural range 0 .. Width - 1;
   subtype Y_Coordinate is Natural range 0 .. Height - 1;

   type Position is record
      X : X_Coordinate := 0;
      Y : Y_Coordinate := 0;
   end record;

   type Tile is
     (Rock,         --  solid rock
      Wall,         --  the wall around a room
      Floor,        --  a room's floor
      Corridor,     --  a passage
      Door,         --  a closed door in a room's wall
      Open_Door,    --  a door that has been opened
      Doorway,      --  an open doorway in a room's wall
      Hidden_Door,  --  a door that looks like wall until it is found
      Stairs);      --  the stairs down, on a room's floor

   function Is_Open (Item : Tile) return Boolean
   is (Item in Floor | Corridor | Door | Open_Door | Doorway
         | Hidden_Door | Stairs);
   --  Whether something can go through a square of Item, once any door
   --  there has been found and opened.

   function Is_Passable (Item : Tile) return Boolean
   is (Item in Floor | Corridor | Open_Door | Doorway | Stairs);
   --  Whether something can step onto a square of Item as it is now: not
   --  a closed door, or a door that hasn't been found.

   function Is_Doorway (Item : Tile) return Boolean
   is (Item in Open_Door | Doorway);
   --  Whether a square of Item is a way through a room's wall, which can
   --  be gone through only straight.

   type Room is record
      Left    : X_Coordinate := 0;
      Top     : Y_Coordinate := 0;
      Columns : Positive := 1;
      Rows    : Positive := 1;
   end record;
   --  The floor of a room is Columns squares across and Rows down, from
   --  Left and Top. Its wall is the ring of squares around the floor.

   function Centre (Item : Room) return Position;
   --  The middle square of the floor of Item.

   function In_Floor
     (Item  : Room;
      Place : Position)
      return Boolean;
   --  Whether Place is on the floor of Item.

   function In_Wall
     (Item  : Room;
      Place : Position)
      return Boolean;
   --  Whether Place is on the wall of Item.

   Max_Rooms : constant := 9;

   type Room_Count is range 0 .. Max_Rooms;
   subtype Room_Index is Room_Count range 1 .. Max_Rooms;

   type Room_Array is array (Room_Index) of Room;

   type Tile_Map is array (X_Coordinate, Y_Coordinate) of Tile;

   type Level is record
      Tiles  : Tile_Map := (others => (others => Rock));
      Rooms  : Room_Array;
      Count  : Room_Count := 0;
      Start  : Position;
      Stairs : Position;
   end record;
   --  The first Count of Rooms are the level's rooms. Start is on the
   --  floor of one of them, and Stairs on the floor of another.

   function Room_At
     (Item  : Level;
      Place : Position)
      return Room_Count;
   --  The room whose floor or wall Place is on, or 0 if there is none.

   function Can_Step
     (Item : Level;
      From : Position;
      To   : Position)
      return Boolean;
   --  Whether something on From can step onto To, or attack what is
   --  there: To is next to From, and passable, and if the step is
   --  diagonal, neither From nor To is a doorway or an open door.

end Delve.Levels;
