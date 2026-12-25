--  The reason that a failed call gives (#2184). A server that fails a
--  call with Exception_Raised can say why in the reply's data words, and
--  the client can read it back. A unit of its own, apart from
--  Rose.System_Calls, because Error_Reason returns a String: the programs
--  that are built without a secondary stack never with it.

package Rose.System_Calls.Reasons is

   Max_Reason_Length : constant :=
     Rose.Invocation.Max_Parameter_Words * Rose.Invocation.Word_Bytes;
   --  The most bytes of a reason that an error reply carries: as many as
   --  its data words hold, 32 on i686 and 64 on x86_64 (#2184).

   procedure Send_Reason
     (Params : in out Rose.Invocation.Invocation_Record;
      Reason : String);
   --  Put Reason in the data words of the error reply Params, which
   --  Send_Error has made, so that the client can say why the call
   --  failed (#2184). Byte I of Reason, from 0, is byte I mod Word_Bytes
   --  of Data (I / Word_Bytes), the low byte first, and the last word is
   --  padded with NULs. A longer reason is cut to Max_Reason_Length
   --  bytes, and an empty one sends no words.

   function Error_Reason
     (Params : Rose.Invocation.Invocation_Record)
      return String;
   --  The reason that Send_Reason put in the reply Params, up to its first
   --  NUL, or "" if there is none. Only an Exception_Raised error carries
   --  one: the kernel's own errors use the words for other things.

   function Failure_Message
     (Operation : String;
      Params    : Rose.Invocation.Invocation_Record)
      return String;
   --  The message of the exception that a client raises when the call
   --  Operation failed with the reply Params: Operation, and then ": " and
   --  the reason if there is one. The code that idle generates calls it,
   --  so that each call site stays one raise.

end Rose.System_Calls.Reasons;
