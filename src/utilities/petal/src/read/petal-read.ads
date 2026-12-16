package Petal.Read is

   procedure Execute (Line : String);
   --  Run the command line Line (see Petal.Command_Launch.Run): a line of
   --  the startup file, or one that a front end sent petal's interpreter
   --  (Petal_Interpreter).

   function Interrupted return Boolean;
   --  True if Ctrl-C interrupted the line that Execute ran last (#1076).

end Petal.Read;
