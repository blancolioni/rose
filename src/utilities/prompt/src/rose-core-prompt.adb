with Rose.Line_Editors;

procedure Rose.Core.Prompt
  (Console               : in out
     Rose.Interfaces.Screens.Terminal.Terminal_Object'Class;
   Interpreter           : in out
     Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
   Interpreter_Interrupt : Rose.Capabilities.Capability)
is
begin
   Rose.Line_Editors.Run (Console, Interpreter, Interpreter_Interrupt);
end Rose.Core.Prompt;
