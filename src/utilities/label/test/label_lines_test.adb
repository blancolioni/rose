with Ada.Command_Line;
with Ada.Text_IO;

with Label_Lines;

procedure Label_Lines_Test is

   --  Host tests of what label shows of a line (#1719).

   Failures : Natural := 0;

   procedure Check
     (Name     : String;
      Line     : String;
      Columns  : Natural;
      Expected : String);

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Line     : String;
      Columns  : Natural;
      Expected : String)
   is
      Got : constant String := Label_Lines.Shown (Line, Columns);
   begin
      if Got /= Expected then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line
           (Name & ": expected """ & Expected & """, got """ & Got & """");
      end if;
   end Check;

   CR  : constant Character := Character'Val (13);
   Tab : constant Character := Character'Val (9);
   Del : constant Character := Character'Val (127);

   E_Acute  : constant String :=
                Character'Val (16#C3#) & Character'Val (16#A9#);
   NBSP     : constant String :=
                Character'Val (16#C2#) & Character'Val (16#A0#);
   C1       : constant String :=
                Character'Val (16#C2#) & Character'Val (16#85#);
   Euro     : constant String :=
                Character'Val (16#E2#) & Character'Val (16#82#)
                & Character'Val (16#AC#);
   Smile    : constant String :=
                Character'Val (16#F0#) & Character'Val (16#9F#)
                & Character'Val (16#99#) & Character'Val (16#82#);
   Lone     : constant String := (1 => Character'Val (16#A9#));
   Cut_Two  : constant String := (1 => Character'Val (16#C3#));

begin
   Check ("plain", "12:34:56", 20, "12:34:56");
   Check ("empty", "", 20, "");
   Check ("no columns", "12:34:56", 0, "");
   Check ("cut", "12:34:56", 5, "12:34");
   Check ("exactly", "12:34", 5, "12:34");
   Check ("CRLF", "load 0.5" & CR, 20, "load 0.5");
   Check ("only CR", (1 => CR), 20, "");
   Check ("CR inside", "a" & CR & "b", 20, "a b");
   Check ("tab", "a" & Tab & "b", 20, "a b");
   Check ("delete", "a" & Del & "b", 20, "a b");
   Check ("spaces kept", "  a  ", 20, "  a  ");
   Check ("Latin-1", "caf" & E_Acute, 20, "caf" & Character'Val (16#E9#));
   Check ("no-break space", "a" & NBSP & "b", 20,
          "a" & Character'Val (16#A0#) & "b");
   Check ("C1 control", "a" & C1 & "b", 20, "a b");
   Check ("outside Latin-1", Euro & "5", 20, "?5");
   Check ("four bytes", "a" & Smile & "b", 20, "a?b");
   Check ("lone continuation", "a" & Lone & "b", 20, "a?b");
   Check ("cut sequence", "a" & Cut_Two, 20, "a?");
   Check ("cut sequence then ASCII", Cut_Two & "b", 20, "?b");
   Check ("cut after Latin-1", E_Acute & E_Acute & "x", 2,
          Character'Val (16#E9#) & Character'Val (16#E9#));
   Check ("long", (1 .. 300 => 'x'), 10, (1 .. 10 => 'x'));

   if Failures = 0 then
      Ada.Text_IO.Put_Line ("label lines: all passed");
   else
      Ada.Text_IO.Put_Line
        ("label lines:" & Natural'Image (Failures) & " failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Label_Lines_Test;
