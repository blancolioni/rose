with Rose.Capabilities;
with Rose.Invocation;
with Rose.Launch_Manifests;
with Rose.Words;

package Rose.Launch_Calls is

   --  The names of a launch call (ADR 0052) that a program makes by hand,
   --  for one that has no client generated for the command it launches:
   --  a boot server, or a test that sends what no launcher would. A
   --  program that can, calls <Command>_Client instead.
   --
   --  The call is made as before, with each cap and word sent with these
   --  instead of Rose.System_Calls, and its names sent before it is
   --  invoked:
   --
   --     Rose.System_Calls.Initialize_Send (Params, Endpoint);
   --     Rose.Launch_Calls.Start;
   --     Rose.Launch_Calls.Send_Cap
   --       (Params, "Caps.Create_Endpoint", Create_Endpoint);
   --     Rose.Launch_Calls.Send_Names (Params);
   --     Rose.System_Calls.Receive_Words (Params, 1);
   --     Rose.System_Calls.Invoke_Capability (Params);
   --
   --  A call with more than four caps names each with Add_Name, in order,
   --  and sends them with Rose.System_Calls.Send_Caps (#234). The names
   --  and the buffer are the package's own, so one call is made at a
   --  time.

   procedure Start;
   --  Start the names of a call.

   procedure Add_Name
     (Kind : Rose.Launch_Manifests.Entry_Kind;
      Name : String);
   --  Name the next cap or word of Kind that the call sends.

   procedure Send_Cap
     (Params : in out Rose.Invocation.Invocation_Record;
      Name   : String;
      Cap    : Rose.Capabilities.Capability);
   --  Send Cap as Name, with Rose.System_Calls.Send_Cap.

   procedure Send_Word
     (Params : in out Rose.Invocation.Invocation_Record;
      Name   : String;
      Value  : Rose.Words.Word);
   --  Send Value as Name, with Rose.System_Calls.Send_Word.

   procedure Send_Names (Params : in out Rose.Invocation.Invocation_Record);
   --  Send the names as the call's buffer, whose only item they are. If
   --  they didn't fit, the call is sent with no buffer, and the command
   --  fails it.

end Rose.Launch_Calls;
