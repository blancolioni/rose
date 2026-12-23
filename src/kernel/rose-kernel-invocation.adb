with System.Storage_Elements;

with Rose.Addresses;
with Rose.Limits;
with Rose.Words;
with Rose.Boot.Console;

with Rose.Capabilities.Layout;

with Rose.Kernel.Processes;
with Rose.Kernel.Processes.Queue;
with Rose.Kernel.Processes.Debug;

with Rose.Kernel.Debug;
with Rose.Kernel.Panic;

with Rose.Kernel.Capabilities;

with Rose.Invocation.Trace;

package body Rose.Kernel.Invocation is

   function Check_Buffer
     (Params : Rose.Invocation.Invocation_Record)
      return Boolean;
   --  True if the buffer that the current process sends with Params, if
   --  any, is in user memory that it has mapped, and can write if the
   --  buffer is writable, so that the kernel can use it (#713). If not,
   --  the process is faulted for a buffer outside user memory, or mem is
   --  given the page fault for the first page that is missing, and the
   --  call is made again when mem resumes the process. Either way, the
   --  next process is chosen.

   function Lends_Too_Much
     (Params : Rose.Invocation.Invocation_Record)
      return Boolean;
   --  True if Params invokes an endpoint cap, so calls another process,
   --  and lends it a buffer of more than Rose.Limits.Max_Buffer_Pages
   --  pages, which the receiver couldn't map (#1910).

   ------------------
   -- Check_Buffer --
   ------------------

   function Check_Buffer
     (Params : Rose.Invocation.Invocation_Record)
      return Boolean
   is
      use Rose.Addresses;
      use Rose.Kernel.Processes;
      Pid      : constant Process_Id := Current_Process_Id;
      First    : constant Virtual_Address :=
                   To_Virtual_Address (Params.Buffer_Address);
      Length   : constant Virtual_Address :=
                   Virtual_Address (Params.Buffer_Length);
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
        or else Length = 0
      then
         return True;
      end if;

      if First < Virtual_Page_Bytes
        or else First >= User_Virtual_Bound
        or else Length > User_Virtual_Bound - First
      then
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.Put (": invalid buffer at ");
         Rose.Boot.Console.Put (Rose.Words.Word (First));
         Rose.Boot.Console.Put (", length ");
         Rose.Boot.Console.Put (Rose.Words.Word (Length));
         Rose.Boot.Console.New_Line;
         Set_Current_State (Pid, Faulted);
         Rose.Kernel.Processes.Queue.Choose_Process;
         return False;
      end if;

      declare
         Mapped : Boolean;
      begin
         Check_Buffer_Pages (Pid, Params, Mapped);
         if not Mapped then
            Rose.Kernel.Processes.Queue.Choose_Process;
         end if;
         return Mapped;
      end;
   end Check_Buffer;

   -----------------------------
   -- Fault_Invocation_Record --
   -----------------------------

   procedure Fault_Invocation_Record
     (Address : Rose.Addresses.Virtual_Address)
   is
      use Rose.Addresses;
      use Rose.Kernel.Processes;
      Record_Bytes : constant Virtual_Address :=
                       Rose.Invocation.Invocation_Record'Size / 8;
      Pid          : constant Process_Id := Current_Process_Id;
   begin

      --  A record in user memory whose page isn't mapped yet, such as a
      --  stack page of a restored process, which mem brings in when it is
      --  first used, is paged in as a buffer page is: mem gets the fault,
      --  and the call is made again when mem resumes the process (#1769).
      --  The kernel writes the reply into the record, so it is a write.

      if Address >= Virtual_Page_Bytes
        and then Address < User_Virtual_Bound - Record_Bytes
      then
         for Page in Virtual_Address_To_Page (Address)
           .. Virtual_Address_To_Page (Address + Record_Bytes - 1)
         loop
            if not Is_User_Page (Pid, Page) then
               Fault_Call (Pid, Page, Is_Mapped => False, Write => True);
               Rose.Kernel.Processes.Queue.Choose_Process;
               return;
            end if;
         end loop;
      end if;

      Rose.Kernel.Processes.Debug.Put (Current_Process_Id);
      Rose.Boot.Console.Put (": invalid invocation record at ");
      Rose.Boot.Console.Put (Rose.Words.Word (Address));
      Rose.Boot.Console.New_Line;
      Set_Current_State (Current_Process_Id, Faulted);
      Rose.Kernel.Processes.Queue.Choose_Process;
   end Fault_Invocation_Record;

   -----------------------
   -- Invoke_Capability --
   -----------------------

   procedure Invoke_Capability
     (Params : Rose.Invocation.Invocation_Access)
   is
      use Rose.Capabilities;
      use Rose.Capabilities.Layout;
      use Rose.Invocation;
      use Rose.Kernel.Processes;
      Pid : constant Process_Id := Current_Process_Id;
      Log         : constant Boolean :=
                      (Rose.Kernel.Processes.Trace
                         (Current_Process_Id)
                       or else Log_Invocation)
        and then not Params.Control.Flags
          (No_Trace);

      Log_Details : constant Boolean := False;
      Cap         : Rose.Capabilities.Layout.Capability_Layout;
   begin

      if Poison_Invocations then
         Poison_Unsent (Params.all);
      end if;

      --  A call to another process lends at most Max_Buffer_Pages pages.
      --  One that lends more fails, before its pages are faulted in, and
      --  reaches nobody (#1910).

      if Lends_Too_Much (Params.all) then
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.Put (": call fails: its buffer has ");
         Rose.Boot.Console.Put
           (Rose.Kernel.Processes.Buffer_Pages (Params.all));
         Rose.Boot.Console.Put (" pages");
         Rose.Boot.Console.New_Line;
         Start_Invocation (Pid);
         Rose.Kernel.Processes.Return_Error
           (Params, Rose.Invocation.Buffer_Too_Large);
         Set_Current_State (Pid, Ready);
         Rose.Kernel.Processes.Set_Current_Invocation (Params.all);
         Rose.Kernel.Processes.Queue.Choose_Process;
         return;
      end if;

      --  The buffer is checked before anything else, so that a call
      --  that faults on it has done nothing when it is made again.

      if not Check_Buffer (Params.all) then
         return;
      end if;

      Start_Invocation (Pid);

      if Params.Control.Flags (Block)
        or else Params.Control.Flags (Send_Buffer)
      then
         Set_Current_State (Pid, Blocked);
      end if;

      --  An invocation sends and asks for at most four caps, because
      --  Last_Sent_Cap and Last_Recv_Cap have two bits (#234).

      --  The caller's Reply_Cap is never read. A receiver gets a reply
      --  cap only when the caller asks for one with Create_Reply_Cap,
      --  and null otherwise, so that a null Reply_Cap means that no reply
      --  is wanted (#892). It used to be the cap that the caller invoked,
      --  an index in the caller's table that meant nothing to the
      --  receiver, which took it for a reply cap.

      --  Endpoint and Identifier aren't read either: a delivery writes
      --  them. A call that the kernel answers gets its own record back,
      --  so they are written here, so that the reply doesn't depend on
      --  what the caller left in them, or, once the kernel copies in only
      --  the words in use, on what its copy last held (#892).

      Params.Reply_Cap := Rose.Capabilities.Null_Capability;
      Params.Endpoint := 0;
      Params.Identifier := 0;

      if Rose.Invocation.Is_Next_Slot (Params.Control) then

         --  Which numbers are in use grants nothing, and tells nothing of
         --  what they hold, so any process may ask (#1038). The invoked
         --  number is where to start, and needn't be a cap the caller
         --  holds, so it is answered before the cap is checked.

         declare
            Next : constant Rose.Capabilities.Capability :=
                     Next_Cap (Pid, Params.Cap);
         begin
            Params.all :=
              (Control =>
                 (Flags  => (Reply => True, others => False),
                  others => <>),
               others  => <>);
            Rose.Invocation.Send_Word (Params.all, Rose.Words.Word (Next));
            Set_Current_State (Pid, Ready);
         end;

      elsif not Has_Cap (Pid, Params.Cap) then
         Rose.Kernel.Processes.Debug.Put (Pid);
         Rose.Boot.Console.Put (": invoke: bad cap ");
         Rose.Boot.Console.Put (Rose.Words.Word_32 (Params.Cap));
         Rose.Boot.Console.New_Line;
         Rose.Invocation.Trace.Put (Params.all, True);
         Rose.Kernel.Processes.Return_Error
           (Params, Rose.Invocation.Invalid_Capability);

      elsif Rose.Invocation.Is_Bind (Params.Control) then

         --  Binding is answered from the kernel's tables and never calls
         --  the server or blocks (ADR 0075), so it comes before the
         --  Interrupt check, and before a single-use interface cap would
         --  go: the caps it makes are the interface's own, which is still
         --  held.

         Get_Cap (Pid, Params.Cap, Cap);
         if Log then
            Rose.Kernel.Debug.Put_Call ("bind", Cap, Params.all);
         end if;
         Rose.Kernel.Capabilities.Bind (Cap, Params);

      elsif Rose.Invocation.Is_Delete (Params.Control) then

         --  Giving up a cap grants nothing, so any process may do it, with
         --  no cap to do it with (#1022). It is done before the cap's
         --  handler, so that it works for a cap of any kind, and for one
         --  that is no longer valid, which is when a holder most wants to
         --  drop it. A reply cap whose caller waits fails the call with
         --  Closed, as Discard_Cap does for the Delete_Cap cap.

         Rose.Kernel.Processes.Discard_Cap (Pid, Params.Cap);
         Params.Control.Flags := (Reply => True, others => False);
         Set_Current_State (Pid, Ready);

      else
         Get_Cap (Pid, Params.Cap, Cap);
         if Log then
            Rose.Kernel.Debug.Put_Call
              ("invoke", Cap, Params.all);
            if Log_Details then
               Rose.Kernel.Processes.Debug.Report_Process (Pid);
            end if;
         end if;

         --  An Interrupt that arrived while the process wasn't blocked
         --  refuses its next blocking call or receive (#1076). It is
         --  checked before a single-use cap goes.

         declare
            Refused : Boolean;
         begin
            Check_Interrupt (Pid, Cap, Params.all, Refused);

            if Refused then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Interrupted);
            else
               if Cap.Header.Single_Use then
                  Rose.Kernel.Processes.Delete_Cap (Pid, Params.Cap);
               end if;

               Rose.Kernel.Capabilities.Handle
                 (Cap, Params);
            end if;
         end;
      end if;

      if Params.Control.Flags (Rose.Invocation.Error) then
         Rose.Kernel.Processes.Set_Current_State
           (Rose.Kernel.Processes.Current_Process_Id,
            Rose.Kernel.Processes.Ready);
      end if;

      Rose.Kernel.Processes.Set_Current_Invocation (Params.all);
      Rose.Kernel.Processes.Queue.Choose_Process;

   end Invoke_Capability;

   --------------------------------
   -- Is_Valid_Invocation_Record --
   --------------------------------

   function Is_Valid_Invocation_Record
     (Address : Rose.Addresses.Virtual_Address)
      return Rose.Words.Word_32
   is
      use Rose.Addresses;
      use Rose.Kernel.Processes;
      Record_Bytes : constant Virtual_Address :=
                       Rose.Invocation.Invocation_Record'Size / 8;
      First        : constant Virtual_Address := Address;
      Pid          : constant Process_Id := Current_Process_Id;

      function Is_Mapped return Boolean;
      --  True if every page of the record is mapped in Pid, and Pid can
      --  reach it from user mode.

      ---------------
      -- Is_Mapped --
      ---------------

      function Is_Mapped return Boolean is
      begin
         for Page in Virtual_Address_To_Page (First)
           .. Virtual_Address_To_Page (First + Record_Bytes - 1)
         loop
            if not Is_User_Page (Pid, Page) then
               return False;
            end if;
         end loop;
         return True;
      end Is_Mapped;

   begin
      if First < Virtual_Page_Bytes
        or else First >= User_Virtual_Bound - Record_Bytes
      then
         return 0;
      end if;

      --  A record that passed at this address, with no page table changed
      --  since, would pass again (#717).

      if Has_Checked_Record (Pid, Address) then
         if Check_Record_Cache and then not Is_Mapped then
            Rose.Kernel.Panic.Panic
              ("checked invocation record is no longer mapped",
               Rose.Words.Word (Address));
         end if;
         return 1;
      end if;

      if not Is_Mapped then
         return 0;
      end if;

      Set_Checked_Record (Pid, Address);
      return 1;
   end Is_Valid_Invocation_Record;

   --------------------
   -- Lends_Too_Much --
   --------------------

   function Lends_Too_Much
     (Params : Rose.Invocation.Invocation_Record)
      return Boolean
   is
      use Rose.Kernel.Processes;
      use type Rose.Capabilities.Layout.Capability_Type;
      Pid    : constant Process_Id := Current_Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout;
   begin
      if Buffer_Pages (Params) <= Rose.Limits.Max_Buffer_Pages
        or else Params.Control.Flags (Rose.Invocation.Next_Slot)
        or else Params.Control.Flags (Rose.Invocation.Delete)
        or else not Has_Cap (Pid, Params.Cap)
      then
         return False;
      end if;

      Get_Cap (Pid, Params.Cap, Layout);
      return Layout.Header.Cap_Type = Rose.Capabilities.Layout.Endpoint_Cap;
   end Lends_Too_Much;

   -------------------
   -- Poison_Unsent --
   -------------------

   procedure Poison_Unsent
     (Params : in out Rose.Invocation.Invocation_Record)
   is
      use Rose.Invocation;
      use type Rose.Capabilities.Capability;
      use type Rose.Words.Word;
   begin
      for I in Params.Data'Range loop
         if Natural (I) >= Sent_Word_Count (Params) then
            Params.Data (I) := 16#BAD0_0000# + Rose.Words.Word (I);
         end if;
      end loop;

      for I in Params.Caps'Range loop
         if Natural (I) >= Sent_Cap_Count (Params) then
            Params.Caps (I) :=
              16#BAD0_0C00# + Rose.Capabilities.Capability (I);
         end if;
      end loop;

      if not Params.Control.Flags (Send_Buffer)
        and then not Params.Control.Flags (Writable_Buffer)
      then
         Params.Buffer_Address :=
           System.Storage_Elements.To_Address (16#BAD0_0B00#);
         Params.Buffer_Length := 16#0BAD_0B00#;
      end if;
   end Poison_Unsent;

end Rose.Kernel.Invocation;
