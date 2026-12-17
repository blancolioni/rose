with Rose.Capabilities;

with Notes_Page;

procedure Rose.Core.Demos.Notes
  (Surface_Service : in out
     Rose.Interfaces.Screens.Surface.Surface_Object'Class;
   Html_Library    : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class;
   Package_Library : in out
     Rose.Interfaces.Files.Directory.Directory_Object'Class)
is

   --  The run-time system reaches the two directories itself, as
   --  //library/ui-html, where Rose.UI finds its default stylesheet
   --  (ADR 0062), and //state, where notes finds its page (ADR 0060).
   --  The command declares them so that petal gives them.

   pragma Unreferenced (Html_Library, Package_Library);

   use type Rose.Capabilities.Capability;
begin
   --  Petal gives a null surface when the console has no display server
   --  (#1330).

   if Surface_Service.Surface_Cap = Rose.Capabilities.Null_Capability then
      raise Program_Error with "the console has no display server";
   end if;

   Notes_Page.Run (Surface_Service);
end Rose.Core.Demos.Notes;
