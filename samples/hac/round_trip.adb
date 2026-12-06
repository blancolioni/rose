--  Write a file in the directory that hac was given, and read it back
--  (#1332). Where the directory can't be written, Create raises
--  Use_Error, which ends the program: HAC has no exception handlers.

with HAT;

procedure Round_Trip is
  use HAT;
  F    : File_Type;
  Name : constant VString := +"round_trip.txt";
  Line : VString;
begin
  Create (F, Name);
  Put_Line (F, "written by HAC");
  Close (F);
  Open (F, Name);
  Get_Line (F, Line);
  Close (F);
  Put_Line ("read back: " & Line);
end Round_Trip;
