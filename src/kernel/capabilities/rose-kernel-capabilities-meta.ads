package Rose.Kernel.Capabilities.Meta is

   use Rose.Objects;

   Create_Endpoint_Endpoint        : constant Endpoint_Index := 1;
   Create_Entry_Cap_Endpoint       : constant Endpoint_Index := 2;
   Create_Page_Object_Cap_Endpoint : constant Endpoint_Index := 3;
   Create_Cap_Send_Cap_Endpoint    : constant Endpoint_Index := 4;
   Create_Cap_Singleton_Receive    : constant Endpoint_Index := 5;
   Create_Cap_Set_Endpoint         : constant Endpoint_Index := 6;
   Add_Cap_To_Set_Endpoint         : constant Endpoint_Index := 7;
   Remove_Cap_From_Set_Endpoint    : constant Endpoint_Index := 8;
   Get_Object_Id_Endpoint          : constant Endpoint_Index := 9;
   Derive_Cap                      : constant Endpoint_Index := 10;
   Create_Signal_Cap_Endpoint      : constant Endpoint_Index := 11;
   --  Make a signal cap for one of the caller's own signal bits, 8 to 31,
   --  which is data word 0 (ADR 0006, #708).
   Handle_Signal_Endpoint          : constant Endpoint_Index := 12;
   --  Data word 0 is a named signal (ADR 0006, section 2): Interrupt,
   --  Terminate or Stop. Data word 1, if it is sent, is the operation:
   --  Handle_Signal_Operation, the same as leaving it out, means that the
   --  caller handles the signal (#1075). Take_Signal_Operation, for
   --  Interrupt only, replies with one word: 1 if an Interrupt was
   --  pending, which is cleared, and 0 if not (#1664).
   --  Ignore_Signal_Operation, for Interrupt or Stop, means that the
   --  caller ignores the signal: the kernel drops it (#1663). Terminate
   --  can't be ignored, so that a shutdown still ends every process.
   --  Suspend_Signal_Operation, for Stop only, takes Stop's default
   --  action on the caller now: it is suspended, and the call returns
   --  when it is continued. So a process that handles Stop suspends
   --  itself when its handler is done, without the Suspend cap that its
   --  launcher holds (#1622).

   Handle_Signal_Operation         : constant := 0;
   Take_Signal_Operation           : constant := 1;
   Ignore_Signal_Operation         : constant := 2;
   Suspend_Signal_Operation        : constant := 3;
   Receive_On_Caps                 : constant Endpoint_Index := 16;
   Receive_On_Any_Cap              : constant Endpoint_Index := 17;
   --  Endpoint 28 was Enable_Kernel_Debug, which switched the logging of
   --  every call and reply on or off for the whole system. It is retired
   --  (ADR 0083, section 5): it fails as an unknown endpoint does, and
   --  trace flags, set through the kernel cap Process_Trace, replace it.
   Rescind_Cap                     : constant Endpoint_Index := 29;
   Delete_Cap                      : constant Endpoint_Index := 30;
   Exit_Process                    : constant Endpoint_Index := 31;

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

end Rose.Kernel.Capabilities.Meta;
