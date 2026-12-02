package Tests.Stage is

   function Stage_Test return Boolean;
   --  The stage command (ADR 0055, section 2; #341) runs echo with its
   --  standard output into a pipe: its first two calls return at once,
   --  the pipe has echo's line, and then the end of the stream, which
   --  stage made by releasing the pipe's writer when echo ended, and its
   --  third call returns echo's result. A stage that isn't given a
   --  command fails. Everything is in a bank of the test's own, which it
   --  destroys at the end.

end Tests.Stage;
