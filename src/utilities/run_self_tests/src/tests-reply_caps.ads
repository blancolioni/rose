package Tests.Reply_Caps is

   function Reply_Caps_Test return Boolean;
   --  A reply brings the caller only the caps it asked for (#895). The
   --  test launches the process probe with Launch_Command_With_Interrupt,
   --  whose reply sends two caps, receiving only one of them, and then
   --  launches it again receiving none. The kernel gives a new cap the
   --  lowest free number, so a cap made after each call shows whether
   --  the call left more caps behind. The probes run against a sub-bank,
   --  which the test destroys.

end Tests.Reply_Caps;
