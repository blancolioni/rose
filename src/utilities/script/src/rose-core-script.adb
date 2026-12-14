with Rose.Command_Line;
with Rose.Script_Runners;

procedure Rose.Core.Script
  (Interpreter : in out
     Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
   Input       : in out Rose.Interfaces.Streams.Reader.Reader_Object'Class;
   Output      : in out Rose.Interfaces.Streams.Writer.Writer_Object'Class;
   Keep_Going  : Boolean := False;
   Echo        : Boolean := False)
is
   use all type Rose.Script_Runners.Run_Outcome;

   function Image (Value : Natural) return String;
   --  Value, without the space in front.

   procedure Fail (Message : String) with No_Return;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Rose.Command_Line.Command_Failed with Message;
   end Fail;

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Value'Image;
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   --  The lines run through the script front end (#1575). OUTPUT is the
   --  interface of a writer, which the interpreter, in another process,
   --  writes to (#1632).

   Result : constant Rose.Script_Runners.Run_Result :=
     Rose.Script_Runners.Run
       (Input, Output, Interpreter,
        (Keep_Going => Keep_Going, Show_Prompts => Echo));

begin
   case Result.Outcome is
      when Completed =>
         if Result.Failures = 1 then
            Fail ("line " & Image (Result.First_Failure) & " failed");
         elsif Result.Failures > 1 then
            Fail (Image (Result.Failures) & " lines failed, the first"
                  & " at line " & Image (Result.First_Failure));
         end if;
      when Line_Failed =>
         Fail ("line " & Image (Result.Line) & " failed");
      when Line_Interrupted =>
         Fail ("line " & Image (Result.Line) & " was interrupted");
      when Line_Too_Long =>
         Fail ("line " & Image (Result.Line) & " is longer than"
               & Rose.Script_Runners.Max_Line_Length'Image & " bytes");
      when Unfinished_Form =>
         Fail ("the input ended inside a form");
   end case;
end Rose.Core.Script;
