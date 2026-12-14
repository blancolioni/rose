package Rose.Interfaces.Objects is

   --  For the user-mode IDL target (see "User-mode target" in the IDL
   --  chapter of the Rose book).

   pragma Pure (Rose.Interfaces.Objects);

   Invocation_Error : exception;
   --  Raised by a generated client when a call through it fails.

   Interrupted : exception;
   --  Raised by a generated client, instead of Invocation_Error, when a
   --  call through it fails with Rose.Invocation.Interrupted: the program
   --  handles Interrupt, and an Interrupt cancelled or refused the call
   --  (#1076). It is a separate exception so that a handler for
   --  Invocation_Error doesn't swallow Ctrl-C. A generated command main
   --  turns it into the failure of the command, "interrupted".

   Not_Served : exception;
   --  Raised when an object of the program that is not attached to an
   --  interface is passed to another process as that interface.

end Rose.Interfaces.Objects;
