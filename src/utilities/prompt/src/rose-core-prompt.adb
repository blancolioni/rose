with Rose.Line_Editors;

procedure Rose.Core.Prompt
  (Console     : in out Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
   Interpreter : in out
     Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class)
is
begin
   Rose.Line_Editors.Run (Console, Interpreter);
end Rose.Core.Prompt;
