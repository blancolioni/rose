package Tests.Thread_Buffers is

   function Thread_Buffer_Test return Boolean;
   --  Each thread has its own invocation buffer (#2115). A task reads a
   --  pipe until it ends, while the main task writes a known stream of
   --  bytes into it, a small piece at a time. A read's data comes in the
   --  reading task's buffer, and each write fills the main task's buffer:
   --  with one buffer for the process, a write cleared or overwrote data
   --  that the task hadn't copied out yet, and the task read zeros, or
   --  bytes from further on. Every byte has to arrive, in order. The
   --  pipe is in a bank of the test's own, which it destroys at the end.

end Tests.Thread_Buffers;
