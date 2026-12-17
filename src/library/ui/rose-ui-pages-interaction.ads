private package Rose.UI.Pages.Interaction is

   --  A page's input (ADR 0066, section 6, #1675): what Page.Handle does
   --  with each of the surface's events, before the handlers are called.

   procedure Handle
     (Item  : in out Page;
      Input : Rose.UI.Events.Input);
   --  Act on Input, as Rose.UI.Pages.Handle describes, and queue the
   --  events that it gives (Queue).

end Rose.UI.Pages.Interaction;
