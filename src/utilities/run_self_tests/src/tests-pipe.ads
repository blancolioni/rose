package Tests.Pipe is

   function Pipe_Test return Boolean;
   --  The pipe command (ADR 0055; #341), without a second process, so
   --  nothing waits: bytes written come out in order, in pieces as small
   --  as the reader asks for; writes that fill the pipe exactly are taken
   --  without waiting; releasing the writer ends the stream
   --  once it is read, and for good; and releasing the reader makes a
   --  write fail. Everything is in a bank of the test's own, which it
   --  destroys at the end.

end Tests.Pipe;
