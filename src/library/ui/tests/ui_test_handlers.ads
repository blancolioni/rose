with Rose.UI.Controls;
with Rose.UI.Events;
with Rose.UI.Pages;

package UI_Test_Handlers is

   --  Handlers for test_ui's checks of input (#1675). A handler must be
   --  declared at library level, for its 'Access.

   procedure Record_Event
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Add "ACTION:KIND;" to the log, with " X,Y BUTTONS" before the ";"
   --  for a Canvas_Pointer event, and " KEY" for a Canvas_Key event.

   procedure Remove_Control
     (Item    : in out Rose.UI.Pages.Page'Class;
      Control : Rose.UI.Controls.Element;
      Event   : Rose.UI.Events.Event);
   --  Record the event, then take the control off the page.

   function Log return String;
   --  What has been recorded since the last Clear.

   procedure Clear;
   --  Forget what has been recorded.

end UI_Test_Handlers;
