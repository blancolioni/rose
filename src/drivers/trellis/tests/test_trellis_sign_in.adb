with Ada.Command_Line;
with Ada.Text_IO;

with Rose.Words;                 use Rose.Words;

with Trellis_Layout;             use Trellis_Layout;
with Trellis_Sign_In;            use Trellis_Sign_In;

procedure Test_Trellis_Sign_In is

   --  The tests of where trellis shows the sign-in surface (ADR 0067,
   --  section 2, #1700), run on the host: centred on the root, at the
   --  size that was asked for, cut to the root. Each check is reported,
   --  and the exit status is 1 if any failed.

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

   Root_Width  : constant := 320;
   Root_Height : constant := 200;

begin
   Check ("a smaller surface is centred",
          Place (100, 50, Root_Width, Root_Height) = (110, 75, 100, 50));
   Check ("an odd pixel goes to the right and below",
          Place (31, 1, Root_Width, Root_Height) = (144, 99, 31, 1));
   Check ("the root's size fills it",
          Place (320, 200, Root_Width, Root_Height) = (0, 0, 320, 200));
   Check ("the default size on a smaller root is cut to it",
          Place (480, 240, Root_Width, Root_Height) = (0, 0, 320, 200));
   Check ("a wider surface is cut to the root's width, and centred down",
          Place (321, 10, Root_Width, Root_Height) = (0, 95, 320, 10));
   Check ("a taller surface is cut to the root's height, and centred across",
          Place (10, 201, Root_Width, Root_Height) = (155, 0, 10, 200));
   Check ("the largest word doesn't overflow",
          Place (Word'Last, Word'Last, Root_Width, Root_Height)
            = (0, 0, 320, 200));
   Check ("the default size on a 1024 by 768 root",
          Place (480, 240, 1024, 768) = (272, 264, 480, 240));
   Check ("a width of 0 is empty",
          Is_Empty (Place (0, 50, Root_Width, Root_Height)));
   Check ("a height of 0 is empty",
          Is_Empty (Place (50, 0, Root_Width, Root_Height)));
   Check ("an empty root gives an empty place",
          Is_Empty (Place (480, 240, 0, 0)));

   Ada.Text_IO.Put_Line
     (Checks'Image & " checks," & Failures'Image & " failed");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (1);
   end if;
end Test_Trellis_Sign_In;
