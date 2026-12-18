with Rose.Capabilities;

with Button_Page;

procedure Rose.Core.Button
  (Surface_Service     : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   Interpreter_Service : in out
     Rose.Interfaces.Commands.Interpreter.Interpreter_Object'Class;
   Html_Library        : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Label               : String;
   Line                : String;
   Output              : in out
     Rose.Interfaces.Streams.Writer.Writer_Object'Class)
is

   --  The run-time system reaches //library/ui-html itself, where Rose.UI
   --  finds its default stylesheet (ADR 0062). The command declares it
   --  so that petal gives it.

   pragma Unreferenced (Html_Library);

   use type Rose.Capabilities.Capability;
begin
   --  Petal gives a null surface when the console has no display server
   --  (#1330).

   if Surface_Service.Surface_Cap = Rose.Capabilities.Null_Capability then
      raise Program_Error with "the console has no display server";
   end if;

   Button_Page.Run
     (Surface     => Surface_Service,
      Interpreter => Interpreter_Service,
      Output      => Output,
      Label       => Label,
      Line        => Line);
end Rose.Core.Button;
