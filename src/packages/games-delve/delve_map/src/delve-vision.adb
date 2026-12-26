package body Delve.Vision is

   ----------
   -- Look --
   ----------

   procedure Look
     (Map    : Level;
      From   : Position;
      Radius : Natural;
      Seen   : out Sight_Map)
   is

      --  The eight octants around From, each a transformation of the one
      --  from straight up to up and left: a square DX across and DY down in
      --  that octant is at From + (DX * XX + DY * XY, DX * YX + DY * YY).

      type Octant is range 1 .. 8;
      type Multipliers is array (Octant) of Integer;

      XX : constant Multipliers := (1, 0, 0, -1, -1, 0, 0, 1);
      XY : constant Multipliers := (0, 1, -1, 0, 0, -1, 1, 0);
      YX : constant Multipliers := (0, 1, 1, 0, 0, -1, -1, 0);
      YY : constant Multipliers := (1, 0, 0, 1, -1, 0, 0, -1);

      procedure Cast
        (Part   : Octant;
         Row    : Positive;
         Start  : Float;
         Finish : Float);
      --  Mark the squares of Part that can be seen in the rows from Row on,
      --  between the slopes Start and Finish, Start the steeper.

      procedure Light_Room;
      --  Mark the whole of the room that From is in, if it is in one.

      ----------
      -- Cast --
      ----------

      procedure Cast
        (Part   : Octant;
         Row    : Positive;
         Start  : Float;
         Finish : Float)
      is
         Top       : Float := Start;
         New_Start : Float := 0.0;
         Blocked   : Boolean := False;
      begin
         if Top < Finish then
            return;
         end if;

         for Distance in Row .. Radius loop
            exit when Blocked;

            declare
               DY : constant Integer := -Distance;
            begin
               for DX in -Distance .. 0 loop
                  declare
                     X : constant Integer :=
                           From.X + DX * XX (Part) + DY * XY (Part);
                     Y : constant Integer :=
                           From.Y + DX * YX (Part) + DY * YY (Part);
                     Left_Slope  : constant Float :=
                                     (Float (DX) - 0.5) / (Float (DY) + 0.5);
                     Right_Slope : constant Float :=
                                     (Float (DX) + 0.5) / (Float (DY) - 0.5);
                  begin
                     if Top < Right_Slope then
                        null;
                     elsif Finish > Left_Slope then
                        exit;
                     elsif X in X_Coordinate and then Y in Y_Coordinate then
                        if In_Range (DX, DY, Radius) then
                           Seen (X, Y) := True;
                        end if;

                        if Blocked then
                           if Blocks_Sight (Map.Tiles (X, Y)) then
                              New_Start := Right_Slope;
                           else
                              Blocked := False;
                              Top := New_Start;
                           end if;
                        elsif Blocks_Sight (Map.Tiles (X, Y))
                          and then Distance < Radius
                        then
                           Blocked := True;
                           Cast (Part, Distance + 1, Top, Left_Slope);
                           New_Start := Right_Slope;
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Cast;

      ----------------
      -- Light_Room --
      ----------------

      procedure Light_Room is
         Index : constant Room_Count := Room_At (Map, From);
      begin
         if Index /= 0 then
            declare
               Lit : constant Room := Map.Rooms (Index);
            begin
               for X in Lit.Left - 1 .. Lit.Left + Lit.Columns loop
                  for Y in Lit.Top - 1 .. Lit.Top + Lit.Rows loop
                     Seen (X, Y) := True;
                  end loop;
               end loop;
            end;
         end if;
      end Light_Room;

   begin
      Seen := (others => (others => False));
      Seen (From.X, From.Y) := True;

      if Radius > 0 then
         for Part in Octant loop
            Cast (Part, 1, 1.0, 0.0);
         end loop;
      end if;

      Light_Room;
   end Look;

end Delve.Vision;
