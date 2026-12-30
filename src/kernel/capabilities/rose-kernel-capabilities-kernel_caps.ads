package Rose.Kernel.Capabilities.Kernel_Caps is

   Enable_Paging_Endpoint     : constant Rose.Objects.Endpoint_Index := 1;
   Start_Checkpoint_Endpoint  : constant Rose.Objects.Endpoint_Index := 2;
   Start_Image_Write_Endpoint : constant Rose.Objects.Endpoint_Index := 3;
   Create_Process_Endpoint    : constant Rose.Objects.Endpoint_Index := 4;
   Add_Heap_Memory            : constant Rose.Objects.Endpoint_Index := 5;
   Set_Timeout_Endpoint       : constant Rose.Objects.Endpoint_Index := 6;
   Get_Current_Ticks_64_Endpoint : constant Rose.Objects.Endpoint_Index := 7;
   --  Reply with the tick count in two data words: the low 32 bits, then
   --  the high 32 bits. The caller has to ask for two words.

   Enter_Checkpoint_Endpoint  : constant Rose.Objects.Endpoint_Index := 8;
   Leave_Checkpoint_Endpoint  : constant Rose.Objects.Endpoint_Index := 9;

   Start_Log_Endpoint         : constant Rose.Objects.Endpoint_Index := 10;

   Trace_Endpoint             : constant Rose.Objects.Endpoint_Index := 11;
   --  Write the text in the data words, four characters to a word, to the
   --  log as a trace event of the calling process, if it is traced for
   --  events (Rose.Trace_Flags.Events, or trace-launch on the command
   --  line) and there is text. The reply's data word is the
   --  current tick count. See Rose.Trace.

   --  Restoring a checkpoint (Rose.Kernel.Processes.Snapshot). Only the
   --  restore server has these caps.

   Restore_Process_Endpoint   : constant Rose.Objects.Endpoint_Index := 12;
   --  The sent buffer holds a process record page and its cap pages.
   --  Recreate the process, not yet runnable, and reply with the same
   --  four caps as Create_Process, and its object id in the data words.

   Resume_Process_Endpoint    : constant Rose.Objects.Endpoint_Index := 13;
   --  Let the restored process whose object id is in data words 0 and 1
   --  run.

   Restore_Interrupt_Endpoint : constant Rose.Objects.Endpoint_Index := 14;
   --  Send interrupt data word 0 to the endpoint cap data word 3 of the
   --  restored process whose object id is in data words 1 and 2.

   Restart_Endpoint           : constant Rose.Objects.Endpoint_Index := 15;
   --  Restart the machine (#413). Only init has this cap: it restarts
   --  after an install, once the first checkpoint is in the log.

   Boot_Tags_Endpoint         : constant Rose.Objects.Endpoint_Index := 16;
   --  Data word 0 is a multiboot2 tag type, from 1 to 65535.  Reply with
   --  a cap that reads that tag (Read_Boot_Tag_Endpoint) and no other.
   --  Only init has this cap (#582).

   Read_Boot_Tag_Endpoint     : constant Rose.Objects.Endpoint_Index := 17;
   --  The cap's payload is a tag type.  Copy the first tag of that type
   --  from the boot loader's information, header included, into the sent
   --  buffer, which has to be writable, as far as it fits.  The reply's
   --  data word is the tag's whole size, or 0 if there is no such tag.

   Restore_Derivations_Endpoint : constant Rose.Objects.Endpoint_Index := 18;
   --  The sent buffer holds the pages of derivation records that follow
   --  the kernel's header page, and data word 0 is the number of records
   --  (ADR 0001).  Only the restore server has this cap, and calls it
   --  before it restores any process.

   --  Replacing a running process (ADR 0032, #862). Each names the
   --  processes it acts on by the caps it is sent: an endpoint cap to one
   --  of a process's objects, or a process cap. Only init has these caps,
   --  and it gives them to mem.

   Hold_Calls_Endpoint        : constant Rose.Objects.Endpoint_Index := 19;
   --  Hold the calls to the process of cap 0, except those to its
   --  endpoint whose id is in data words 0 and 1, if there is one, and
   --  those from the process of cap 1, if it is sent: the new version
   --  (#866). Sent again for a held process, it sets those again. An
   --  error, and nothing held, during a checkpoint.

   Release_Calls_Endpoint     : constant Rose.Objects.Endpoint_Index := 20;
   --  End the hold on the calls to the process of cap 0, which gets them.

   Swap_Processes_Endpoint    : constant Rose.Objects.Endpoint_Index := 21;
   --  The process of cap 1 takes the object id and endpoints of the
   --  process of cap 0, whose calls are held, and keeps them held. The
   --  process of cap 0 is retired: calls to it fail until it is ended.
   --  An error, and nothing changed, if the swap cannot be made.

   Process_State_Endpoint     : constant Rose.Objects.Endpoint_Index := 22;
   --  Reply with what the process of cap 0 is doing, in data word 0: 1 if
   --  it is waiting to receive, 2 if it is in a call of its own, and 0
   --  otherwise; and its object id, in the words that follow, so that mem
   --  can find the process that a cap names (#866).

   Restored_Endpoint_Endpoint : constant Rose.Objects.Endpoint_Index := 23;
   --  Data words 0 and 1 are the object id of a restored process, words 2
   --  and 3 an endpoint id, and word 4 a capability identifier.  Reply
   --  with an endpoint cap to that endpoint of the process, if it has
   --  one, so that the update boot can call the restored exec and command
   --  registry (#829, ADR 0031).  Only restore-install has this cap.

   Checkpoint_Hold_Endpoint   : constant Rose.Objects.Endpoint_Index := 24;
   --  Hold the calls to the process of cap 0, as Hold_Calls does, but
   --  only during a checkpoint, and until it ends: Leave_Checkpoint
   --  releases them. Only the checkpoint server has this cap. It holds
   --  the store's calls while the store and mem save their parts, so
   --  that no region is made or destroyed between the two (#1061). An
   --  error, and nothing held, outside a checkpoint, or if the process's
   --  calls are held already.

   Kernel_Log_Endpoint        : constant Rose.Objects.Endpoint_Index := 25;
   --  Write the text in the sent buffer to the kernel's log, a line for
   --  each line of the text, after the name of the calling process. Unlike
   --  Trace_Endpoint, it always writes. An error if no buffer is sent, or
   --  if it is longer than a page. Mem writes its messages here once it
   --  is serving, because a call to the console can wait on a process
   --  whose pages mem has dropped (#997, ADR 0028 section 8).

   Free_Caps_Endpoint         : constant Rose.Objects.Endpoint_Index := 26;
   --  Reply with the number of caps the calling process can still create,
   --  in data word 0: the slots of its table that are not in use. Mem
   --  refuses a launch when it has few left, since a call to it needs a
   --  reply cap in its table (#1131).

   --  Copying pages written during a checkpoint (ADR 0030). Only mem has
   --  these caps.

   Add_Copy_Frames_Endpoint   : constant Rose.Objects.Endpoint_Index := 27;
   --  Each data word sent is a frame that mem gives the kernel's reserve
   --  of frames for copies. Mem no longer uses them. Reply with the
   --  number of free frames in the reserve, in data word 0.

   Copy_Saved_Page_Endpoint   : constant Rose.Objects.Endpoint_Index := 28;
   --  Data word 0 is a frame. Data word 0 of the reply is 1 if the frame
   --  is in the checkpoint that is running: it was neither filled nor
   --  saved since the checkpoint started. If a writable buffer of a page
   --  is sent, the frame's contents when the checkpoint started, from its
   --  copy if it has one, are copied into it, and the frame is saved: a
   --  later write needs no copy. With no buffer, nothing changes. Data
   --  word 1 of the reply is 1 if a process has a page fault that waits
   --  for mem, which it can take with Next_Pending_Fault (#1336). Data
   --  word 2 is the number of the checkpoint that is running, from 1 for
   --  the first since boot, or 0 outside a checkpoint (#1959).

   End_Page_Copies_Endpoint   : constant Rose.Objects.Endpoint_Index := 29;
   --  Mem has saved its pages, or failed if data word 0 is 0. Stop
   --  copying, end the read-only flags, and resume the processes that
   --  waited to write. The pages written during the checkpoint go into
   --  the writable buffer sent, of a page, as four words each: the
   --  process's object id, low word first, the virtual page, and 0. Reply
   --  with their number in data word 0.

   Next_Pending_Fault_Endpoint : constant Rose.Objects.Endpoint_Index := 30;
   --  Reply with the next page fault that waits for mem to receive, and
   --  clear its pending flag: data word 0 is 1, then the faulting
   --  process's object id, the page, the frame if it is mapped or else 0,
   --  and the access, 0 to read, 1 to write and 2 to execute, as in the
   --  Page_Fault message. Data word 0 is 0 if none waits. Mem serves them
   --  between the pages it saves in a checkpoint (ADR 0030, section 7,
   --  as amended by #1336).

   Process_Readings_Endpoint : constant Rose.Objects.Endpoint_Index := 31;
   --  Fill the writable buffer sent, of a page, with a reading of each
   --  process in the table (Rose.Process_Readings), from the entry in
   --  data word 0 on, or the first if no word is sent. Reply with the
   --  number of readings in data word 0, the entry to ask from for the
   --  rest in data word 1, or 0 if there are no more, and the clock's
   --  tick count in data words 2 and 3, low word first. Only init has
   --  this cap, for the observe server (ADR 0054).

   Process_Caps_Endpoint : constant Rose.Objects.Endpoint_Index := 32;
   --  Fill the writable buffer sent, of a page, with a reading of each
   --  cap in use in the table of the process whose object id is data
   --  word 0 (Rose.Cap_Readings), from the slot in data word 1 on, or the
   --  first if that word isn't sent. Reply with the number of readings in
   --  data word 0, and the slot to ask from for the rest in data word 1,
   --  or 0 if there are no more. The process isn't told. Only init has
   --  this cap, for the observe server (ADR 0054, section 3; #1266).

   Restore_Boot_Endpoints_Endpoint : constant Rose.Objects.Endpoint_Index
     := 33;
   --  The boot servers' endpoints from a checkpoint, as
   --  Rose.Checkpoints.Saved_Boot_Endpoint, in the buffer sent, and
   --  their number in data word 0. Sent before the first Restore_Process,
   --  which maps each restored cap to a boot server by them (ADR 0080).
   --  Only restore has this cap.

   Create_Account_Endpoint : constant Rose.Objects.Endpoint_Index := 34;
   --  Make an account (ADR 0081; #2365), and reply with its four caps,
   --  as Rose.Account_Readings says, or fail with Request_Would_Block if
   --  all the kernel's accounts are in use. This is the role
   --  Processes.Accounting_Service, which init gives the supervisor.

   Process_Trace_Endpoint : constant Rose.Objects.Endpoint_Index := 35;
   --  Set the trace flags (Rose.Trace_Flags) of the process whose object
   --  id is data word 0 to data word 1, and reply with its flags before
   --  that, or, sent one word, reply with its flags. Fail with
   --  Invalid_Object if there is no such process, and with Request_Error
   --  for no words, or for a bit that isn't a flag (ADR 0083, section 2;
   --  #2426). Only init has this cap, for the observe server.

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access);

end Rose.Kernel.Capabilities.Kernel_Caps;
