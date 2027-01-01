with System.Storage_Elements;

with Rose.Trace_Flags;
with Rose.Words;

with Rose.Account_Readings;

with Rose.Devices;
with Rose.Limits;
with Rose.Cap_Readings;
with Rose.Process_Readings;

with Rose.Kernel.Accounts;
with Rose.Kernel.Processes;
with Rose.Kernel.Panic;

with Rose.Boot.Console;

with Rose.Kernel.Capabilities.Processes;

with Rose.Kernel.Clock;
with Rose.Kernel.Heap;

with Rose.Kernel.Checkpoint;
with Rose.Kernel.Checkpoint_Copies;

with Rose.Kernel.Processes.Debug;
with Rose.Kernel.Processes.Snapshot;

with Rose.Arch.Interrupts;

with Rose.Multiboot;

package body Rose.Kernel.Capabilities.Kernel_Caps is

   procedure Reply_With_Word
     (Params : Rose.Invocation.Invocation_Access;
      Value  : Rose.Words.Word);
   --  Reply to the current process with Value in data word 0.

   function Process_Cap
     (Pid : Rose.Kernel.Processes.Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Rose.Capabilities.Layout.Capability_Layout;

   function Process_Interface_Cap
     (Pid : Rose.Kernel.Processes.Process_Id)
      return Rose.Capabilities.Layout.Capability_Layout
   is (Process_Cap (Pid, Processes.Process_Interface_Endpoint));

   function Start_Process_Cap
     (Pid : Rose.Kernel.Processes.Process_Id)
      return Rose.Capabilities.Layout.Capability_Layout
   is (Process_Cap (Pid, Processes.Start_Process_Endpoint));

   function Initial_Cap
     (Pid : Rose.Kernel.Processes.Process_Id)
      return Rose.Capabilities.Layout.Capability_Layout
   is (Process_Cap (Pid, Processes.Initial_Cap_Endpoint));

   function Command_Endpoint_Cap
     (Pid : Rose.Kernel.Processes.Process_Id)
      return Rose.Capabilities.Layout.Capability_Layout
   is (Process_Cap (Pid, Processes.Command_Endpoint_Endpoint));

   procedure Write_Image
     (Current  : in out Rose.Objects.Object_Id;
      Storage  : out System.Storage_Elements.Storage_Array;
      Last     : out System.Storage_Elements.Storage_Offset;
      Complete : out Boolean);

   procedure Decode_Name
     (From  : Rose.Invocation.Invocation_Access;
      Name  : out String;
      Last  : out Natural;
      First : Rose.Invocation.Parameter_Word_Index := 0);
   --  The name in the words that From sends, from word First.

   procedure Handover
     (Endpoint : Rose.Objects.Endpoint_Index;
      Params   : Rose.Invocation.Invocation_Access);
   --  Hold_Calls, Release_Calls, Swap_Processes and Process_State (ADR
   --  0032).

   function Sent_Process
     (Params : Rose.Invocation.Invocation_Access;
      Index  : Rose.Invocation.Capability_Index)
      return Rose.Kernel.Processes.Process_Id;
   --  The process that the cap Params sent at Index names, if it is an
   --  endpoint cap or a process cap that the caller holds; otherwise
   --  Null_Process_Id.

   -----------------
   -- Decode_Name --
   -----------------

   procedure Decode_Name
     (From  : Rose.Invocation.Invocation_Access;
      Name  : out String;
      Last  : out Natural;
      First : Rose.Invocation.Parameter_Word_Index := 0)
   is
      use type Rose.Invocation.Parameter_Word_Index;
   begin
      Last := 0;
      if not From.Control.Flags (Rose.Invocation.Send_Words)
        or else From.Control.Last_Sent_Word < First
      then
         return;
      end if;
      for Sent_Word_Index in First .. From.Control.Last_Sent_Word loop
         declare
            use type Rose.Words.Word;
            Word : Rose.Words.Word :=
                     From.Data (Sent_Word_Index);
         begin
            for I in 1 .. 4 loop
               declare
                  Ascii : constant Rose.Words.Word := Word mod 256;
               begin
                  if Ascii /= 0 then
                     Last := Last + 1;
                     Name (Last) := Character'Val (Ascii);
                  end if;
               end;
               Word := Word / 256;
               exit when Word = 0;
            end loop;
         end;
      end loop;
   end Decode_Name;

   ------------
   -- Handle --
   ------------

   procedure Handle
     (Cap    : Rose.Capabilities.Layout.Capability_Layout;
      Params : Rose.Invocation.Invocation_Access)
   is
   begin
      case Cap.Header.Endpoint is
         when Enable_Paging_Endpoint =>
            Rose.Kernel.Processes.Set_Process_Handlers
              (On_Launch     => Params.Caps (0),
               On_Page_Fault => Params.Caps (2));
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);
         when Start_Log_Endpoint =>
            Rose.Kernel.Checkpoint.Set_Log_Handlers
              (Create => Params.Caps (0),
               Append => Params.Caps (1),
               Commit => Params.Caps (2));
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Start_Image_Write_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer) then
               Rose.Boot.Console.Put_Line
                 ("kernel: no image buffer");
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            if not Params.Control.Flags (Rose.Invocation.Writable_Buffer) then
               Rose.Boot.Console.Put_Line
                 ("kernel: image buffer is not writable");
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            if not Image_Write_Active then
               Checkpoint_Active := True;
               Image_Write_Active := True;
               Image_Writer := Rose.Kernel.Processes.Current_Object_Id;
               Current_Image_Object := Rose.Objects.Null_Object_Id;
            end if;

            declare
               Storage : System.Storage_Elements.Storage_Array
                 (1 .. Params.Buffer_Length);
               pragma Import (Ada, Storage);
               for Storage'Address use Params.Buffer_Address;
               Last    : System.Storage_Elements.Storage_Count;
               Complete : Boolean;
            begin
               Write_Image (Current_Image_Object, Storage, Last, Complete);

               Params.all :=
                 (Control => (Flags => (Rose.Invocation.Reply => True,
                                        Rose.Invocation.Send_Words => True,
                                        others                     => False),
                              Last_Sent_Word => 1,
                              others         => <>),
                  Data    => (Rose.Words.Word (Last), Boolean'Pos (Complete),
                              others => 0),
                  others  => <>);
               Rose.Kernel.Processes.Set_Current_State
                 (Rose.Kernel.Processes.Current_Process_Id,
                  Rose.Kernel.Processes.Ready);
            end;

         when Create_Process_Endpoint =>

            --  Word 0 is the flags: bit 0 makes the process transient,
            --  never saved in a checkpoint (#524). The name is in the
            --  words after it.

            declare
               use type Rose.Words.Word;
               Have_Words : constant Boolean :=
                              Params.Control.Flags
                                (Rose.Invocation.Send_Words);
               Flags : constant Rose.Words.Word :=
                         (if Have_Words then Params.Data (0) else 0);
               Max_Name_Length : constant Natural :=
                                   (if Have_Words
                                    then Natural
                                      (Params.Control.Last_Sent_Word) * 4
                                    else 0);
               Name : String (1 .. Max_Name_Length);
               Name_Last : Natural := 0;
            begin
               if Max_Name_Length > 0 then
                  Decode_Name (Params, Name, Name_Last, First => 1);
               end if;

               declare
                  use Rose.Kernel.Processes;
                  Would_Wait : Boolean;
                  Pid        : constant Process_Id :=
                                 New_Process
                                   (Name (1 .. Name_Last),
                                    Transient  => Flags mod 2 = 1,
                                    Would_Wait => Would_Wait);
               begin
                  --  The heap is low, and mem has been asked for more:
                  --  the launcher waits for mem's answer, and then asks
                  --  again (#1546, #1544).

                  if Pid = Null_Process_Id and then Would_Wait then
                     Rose.Kernel.Processes.Wait_For_Heap
                       (Rose.Kernel.Processes.Current_Process_Id);
                     return;
                  end if;

                  if Pid = Null_Process_Id then
                     Rose.Boot.Console.Put_Line ("kernel: out of processes");
                     Return_Error (Params,
                                   Rose.Invocation.Invalid_Operation,
                                   0);
                     Rose.Kernel.Processes.Set_Current_State
                       (Rose.Kernel.Processes.Current_Process_Id,
                        Rose.Kernel.Processes.Ready);
                     return;
                  end if;

                  Rose.Boot.Console.Put ("kernel: create process ");
                  Rose.Kernel.Processes.Debug.Put (Pid);

                  --  The new process is charged to its creator's account
                  --  (ADR 0081, section 2; #2364).

                  Inherit_Account (Pid, Current_Process_Id);
                  Inherit_Trace (Pid, Current_Process_Id);

                  if Params.Control.Flags (Rose.Invocation.Send_Caps) then
                     for Index in 0 .. Params.Control.Last_Sent_Cap loop
                        Copy_Cap (Current_Process_Id, Pid,
                                  Params.Caps (Index));
                     end loop;
                  end if;

                  Params.all :=
                    (Control =>
                       (Flags          =>
                            (Rose.Invocation.Reply => True,
                             others                => False),
                        others         => <>),
                     others  => <>);

                  Rose.Invocation.Send_Cap
                    (Params => Params.all,
                     Cap    =>
                       New_Cap
                         (Current_Process_Id,
                          Process_Interface_Cap (Pid)));
                  Rose.Invocation.Send_Cap
                    (Params => Params.all,
                     Cap    =>
                       New_Cap
                         (Current_Process_Id,
                          Start_Process_Cap (Pid)));
                  Rose.Invocation.Send_Cap
                    (Params => Params.all,
                     Cap    =>
                       New_Cap
                         (Current_Process_Id,
                          Initial_Cap (Pid)));
                  Rose.Invocation.Send_Cap
                    (Params => Params.all,
                     Cap    =>
                       New_Cap
                         (Current_Process_Id,
                          Command_Endpoint_Cap (Pid)));

               end;

               Rose.Kernel.Processes.Set_Current_State
                 (Rose.Kernel.Processes.Current_Process_Id,
                  Rose.Kernel.Processes.Ready);
            end;

         when Add_Heap_Memory =>

            --  mem gives nothing when it has no free page. The kernel asks
            --  no more until a checkpoint ends, rather than on every pass
            --  through the scheduler (#1051).

            if Natural (Params.Data (1)) = 0 then
               Rose.Kernel.Processes.Refuse_Heap_Requests;
            else
               Rose.Kernel.Heap.Increase_Heap_Bound
                 (Start  => Physical_Address (Params.Data (0)),
                  Amount => Physical_Bytes (Params.Data (1)));
            end if;

            --  A launch that waited for the heap asks again: for a
            --  process, or to be refused (#1544).

            Rose.Kernel.Processes.Heap_Answered;

         when Set_Timeout_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Words)
              or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Invalid_Operation);
               return;
            end if;

            declare
               Cap : constant Rose.Capabilities.Capability :=
                       Params.Caps (0);
               Timeout : constant Rose.Words.Word :=
                           Params.Data (0);
            begin
               Rose.Kernel.Clock.Set_Timeout
                 (Timeout, Rose.Kernel.Processes.Current_Object_Id, Cap);
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Get_Current_Ticks_64_Endpoint =>
            declare
               use type Rose.Invocation.Parameter_Word_Index;
               Low, High             : Rose.Words.Word;
               Stamp_Low, Stamp_High : Rose.Words.Word;
               With_Stamp            : Boolean;
               --  A caller that asks for four words gets the time-stamp
               --  counter at the latest tick as well (#1837).
            begin
               if not Params.Control.Flags (Rose.Invocation.Recv_Words)
                 or else Params.Control.Last_Recv_Word < 1
               then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Invalid_Operation);
                  return;
               end if;

               With_Stamp := Params.Control.Last_Recv_Word >= 3;
               Rose.Kernel.Clock.Current_Ticks_64 (Low, High);
               Rose.Kernel.Clock.Tick_Timestamp (Stamp_Low, Stamp_High);

               Params.all :=
                 (Control =>
                    (Flags          =>
                         (Rose.Invocation.Reply => True,
                          others                     => False),
                     others         => <>),
                  others  => <>);

               Rose.Invocation.Send_Word (Params.all, Low);
               Rose.Invocation.Send_Word (Params.all, High);
               if With_Stamp then
                  Rose.Invocation.Send_Word (Params.all, Stamp_Low);
                  Rose.Invocation.Send_Word (Params.all, Stamp_High);
               end if;
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Trace_Endpoint =>
            if Rose.Kernel.Processes.Traces
                (Rose.Kernel.Processes.Current_Process_Id,
                 Rose.Trace_Flags.Events)
              and then Params.Control.Flags (Rose.Invocation.Send_Words)
            then
               declare
                  Text : String (1 .. 4 * Rose.Invocation.Max_Parameter_Words);
                  Last : Natural;
               begin
                  Decode_Name (Params, Text, Last);
                  Rose.Kernel.Processes.Debug.Put
                    (Rose.Kernel.Processes.Current_Process_Id);
                  Rose.Boot.Console.Put (": trace: ");
                  Rose.Boot.Console.Put (Text (1 .. Last));
                  Rose.Boot.Console.New_Line;
               end;
            end if;

            Params.all :=
              (Control =>
                 (Flags  =>
                      (Rose.Invocation.Reply => True,
                       others                => False),
                  others => <>),
               others  => <>);
            Rose.Invocation.Send_Word
              (Params.all, Rose.Kernel.Clock.Current_Ticks);
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Kernel_Log_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else System.Storage_Elements.">" (Params.Buffer_Length, 4096)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               Text  : String (1 .. Natural (Params.Buffer_Length));
               pragma Import (Ada, Text);
               for Text'Address use Params.Buffer_Address;
               Start : Positive := 1;

               procedure Put_Line (Last : Natural);

               --------------
               -- Put_Line --
               --------------

               procedure Put_Line (Last : Natural) is
               begin
                  if Last >= Start then
                     Rose.Kernel.Processes.Debug.Put
                       (Rose.Kernel.Processes.Current_Process_Id);
                     Rose.Boot.Console.Put (": ");
                     Rose.Boot.Console.Put (Text (Start .. Last));
                     Rose.Boot.Console.New_Line;
                  end if;
               end Put_Line;

            begin
               for I in Text'Range loop
                  if Text (I) = Character'Val (10) then
                     Put_Line (I - 1);
                     Start := I + 1;
                  end if;
               end loop;
               Put_Line (Text'Last);
            end;

            Params.Control.Flags :=
              (Rose.Invocation.Reply => True, others => False);
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Free_Caps_Endpoint =>
            declare
               Free : constant Natural :=
                        Rose.Kernel.Processes.Free_Cap_Count
                          (Rose.Kernel.Processes.Current_Process_Id);
            begin
               Params.all :=
                 (Control =>
                    (Flags          =>
                         (Rose.Invocation.Reply => True,
                          others                     => False),
                     others         => <>),
                  others  => <>);

               Rose.Invocation.Send_Word (Params.all, Rose.Words.Word (Free));
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Add_Copy_Frames_Endpoint =>
            if Params.Control.Flags (Rose.Invocation.Send_Words) then
               for I in 0 .. Params.Control.Last_Sent_Word loop
                  declare
                     use type Rose.Words.Word;
                     Added : Boolean;
                  begin
                     Rose.Kernel.Checkpoint_Copies.Add_Frame
                       (Rose.Addresses.Physical_Page_Address
                          (Params.Data (I) mod 2 ** 20),
                        Added);
                  end;
               end loop;
            end if;

            Reply_With_Word
              (Params,
               Rose.Words.Word (Rose.Kernel.Checkpoint_Copies.Reserve_Count));

         when Copy_Saved_Page_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Words) then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               use type System.Storage_Elements.Storage_Offset;
               use type Rose.Words.Word;
               Frame : constant Rose.Addresses.Physical_Page_Address :=
                         Rose.Addresses.Physical_Page_Address
                           (Params.Data (0) mod 2 ** 20);
               Saved : Boolean;
            begin
               if Params.Control.Flags (Rose.Invocation.Send_Buffer) then
                  if not Params.Control.Flags
                    (Rose.Invocation.Writable_Buffer)
                    or else Params.Buffer_Length < 4096
                  then
                     Rose.Kernel.Processes.Return_Error
                       (Params, Rose.Invocation.Request_Error);
                     return;
                  end if;

                  Rose.Kernel.Checkpoint_Copies.Save_Frame
                    (Frame, Params.Buffer_Address, Saved);
               else
                  Saved := Rose.Kernel.Checkpoint_Copies.In_Checkpoint
                    (Frame);
               end if;

               Reply_With_Word
                 (Params, Rose.Words.Word (Boolean'Pos (Saved)));

               --  Whether a fault waits for mem, which it serves between
               --  the pages it saves (#1336).

               Rose.Invocation.Send_Word
                 (Params.all,
                  Rose.Words.Word
                    (Boolean'Pos
                       (Rose.Kernel.Processes.Has_Pending_Fault)));

               --  The checkpoint that is running, so that mem can tell
               --  one whose part it hasn't saved yet (#1959).

               Rose.Invocation.Send_Word
                 (Params.all, Rose.Kernel.Processes.Running_Checkpoint);
            end;

         when Next_Pending_Fault_Endpoint =>
            Params.all :=
              (Control =>
                 (Flags  => (Rose.Invocation.Reply => True, others => False),
                  others => <>),
               others  => <>);
            Rose.Kernel.Processes.Take_Pending_Fault (Params.all);
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when End_Page_Copies_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
              or else System.Storage_Elements."<"
                (Params.Buffer_Length, 4096)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               use Rose.Kernel.Checkpoint_Copies;
               use type Rose.Words.Word;
               use type Rose.Objects.Object_Id;
               Saved   : constant Boolean :=
                           Params.Control.Flags (Rose.Invocation.Send_Words)
                           and then Params.Data (0) /= 0;
               Entries : array (1 .. 1024) of Rose.Words.Word_32
                 with Import, Address => Params.Buffer_Address;
               Count   : Natural;
            begin
               if Copying then
                  Rose.Kernel.Processes.End_Page_Copies (Saved);
               end if;

               Count := Written_Count;

               for I in 1 .. Count loop
                  declare
                     Process : Rose.Objects.Object_Id;
                     Page    : Rose.Addresses.Virtual_Page_Address;
                  begin
                     Get_Written (I, Process, Page);
                     Entries (4 * I - 3) :=
                       Rose.Words.Word_32 (Process mod 2 ** 32);
                     Entries (4 * I - 2) :=
                       Rose.Words.Word_32 (Process / 2 ** 32);
                     Entries (4 * I - 1) := Rose.Words.Word_32 (Page);
                     Entries (4 * I) := 0;
                  end;
               end loop;

               Clear_Written;
               Reply_With_Word (Params, Rose.Words.Word (Count));
            end;

         when Enter_Checkpoint_Endpoint =>

            --  A checkpoint never holds a process half handed over (ADR
            --  0032, section 5).

            if Rose.Kernel.Processes.Handover_In_Progress then
               Rose.Boot.Console.Put_Line
                 ("kernel: no checkpoint during a handover");
               Rose.Kernel.Processes.Release_Memory;
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
            then
               Rose.Boot.Console.Put_Line
                 ("kernel: enter checkpoint needs a writable buffer");
               Rose.Kernel.Processes.Release_Memory;
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            --  Mem's tables are saved after the kernel's, so the snapshot
            --  waits until mem is in none of its operations, and mem's
            --  calls are held from the snapshot until the checkpoint ends
            --  (#1174). Until mem receives, the caller waits, and is then
            --  told to ask again.

            if not Rose.Kernel.Processes.Memory_Idle then
               Rose.Kernel.Processes.Wait_For_Memory
                 (Rose.Kernel.Processes.Current_Process_Id);
               return;
            end if;

            Rose.Kernel.Processes.Hold_Memory
              (Rose.Kernel.Processes.Current_Process_Id);

            declare
               Tables     : System.Storage_Elements.Storage_Array
                 (1 .. Params.Buffer_Length);
               pragma Import (Ada, Tables);
               for Tables'Address use Params.Buffer_Address;
               Page_Count : Natural;
               Success    : Boolean;
            begin
               Rose.Kernel.Checkpoint.Enter_Checkpoint
                 (Tables, Page_Count, Success);

               --  The error's word is the pages that the tables need,
               --  so that a caller whose buffer was too small can offer
               --  a larger one (#913).

               if not Success then
                  Rose.Kernel.Processes.Release_Memory;
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Request_Error,
                     Rose.Words.Word (Page_Count));
                  return;
               end if;

               Params.all :=
                 (Control => (Flags => (Rose.Invocation.Reply => True,
                                        Rose.Invocation.Send_Words => True,
                                        others                     => False),
                              Last_Sent_Word => 0,
                              others         => <>),
                  Data    => (Rose.Words.Word (Page_Count), others => 0),
                  others  => <>);
               Rose.Kernel.Processes.Set_Current_State
                 (Rose.Kernel.Processes.Current_Process_Id,
                  Rose.Kernel.Processes.Ready);
            end;

         when Leave_Checkpoint_Endpoint =>
            Rose.Kernel.Checkpoint.Leave_Checkpoint;
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Restore_Process_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags (Rose.Invocation.Send_Words)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               use Rose.Kernel.Processes;
               Pages   : System.Storage_Elements.Storage_Array
                 (1 .. Params.Buffer_Length);
               pragma Import (Ada, Pages);
               for Pages'Address use Params.Buffer_Address;
               Pid        : Process_Id;
               Success    : Boolean;
               Would_Wait : Boolean;
            begin
               Rose.Kernel.Processes.Snapshot.Restore_Process
                 (Pages          => Pages,
                  Next_Object_Id =>
                    Rose.Invocation.Get_Object_Id (Params.all, 0),
                  Pid            => Pid,
                  Success        => Success,
                  Would_Wait     => Would_Wait);

               --  The heap is low, and mem has been asked for more:
               --  restore waits for mem's answer, and then asks again, as
               --  a launcher does (#1769).

               if not Success and then Would_Wait then
                  Wait_For_Heap (Current_Process_Id);
                  return;
               end if;

               if not Success then
                  Rose.Boot.Console.Put_Line
                    ("kernel: cannot restore process");
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               Rose.Boot.Console.Put ("kernel: restored process ");
               Rose.Kernel.Processes.Debug.Put (Pid);
               Rose.Boot.Console.New_Line;

               Params.all :=
                 (Control =>
                    (Flags          =>
                         (Rose.Invocation.Reply => True,
                          others                => False),
                     others         => <>),
                  others  => <>);

               Rose.Invocation.Send_Object_Id
                 (Params.all, To_Object_Id (Pid));
               Rose.Invocation.Send_Cap
                 (Params => Params.all,
                  Cap    =>
                    New_Cap (Current_Process_Id, Process_Interface_Cap (Pid)));
               Rose.Invocation.Send_Cap
                 (Params => Params.all,
                  Cap    =>
                    New_Cap (Current_Process_Id, Start_Process_Cap (Pid)));
               Rose.Invocation.Send_Cap
                 (Params => Params.all,
                  Cap    =>
                    New_Cap (Current_Process_Id, Initial_Cap (Pid)));
               Rose.Invocation.Send_Cap
                 (Params => Params.all,
                  Cap    =>
                    New_Cap (Current_Process_Id, Command_Endpoint_Cap (Pid)));

               Set_Current_State (Current_Process_Id, Ready);
            end;

         when Resume_Process_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               Success : Boolean;
            begin
               Rose.Kernel.Processes.Snapshot.Resume_Restored_Process
                 (To_Process_Id
                    (Rose.Invocation.Get_Object_Id (Params.all, 0)),
                  Success);
               if not Success then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;
               Params.Control.Flags :=
                 (Rose.Invocation.Reply => True, others => False);
               Set_Current_State (Current_Process_Id, Ready);
            end;

         when Restore_Derivations_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               use type Rose.Words.Word;
               Bad : constant Boolean :=
                       not Params.Control.Flags (Rose.Invocation.Send_Buffer)
                       or else not Params.Control.Flags
                                     (Rose.Invocation.Send_Words)
                       or else Params.Data (0) > 4095;
            begin
               if Bad then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               declare
                  Pages   : System.Storage_Elements.Storage_Array
                    (1 .. Params.Buffer_Length);
                  pragma Import (Ada, Pages);
                  for Pages'Address use Params.Buffer_Address;
                  Success : Boolean;
               begin
                  Rose.Kernel.Processes.Snapshot.Restore_Derivations
                    (Pages        => Pages,
                     Record_Count => Natural (Params.Data (0)),
                     Success      => Success);
                  if not Success then
                     Rose.Boot.Console.Put_Line
                       ("kernel: cannot restore derivation records");
                     Return_Error (Params, Rose.Invocation.Request_Error);
                     return;
                  end if;
                  Params.Control.Flags :=
                    (Rose.Invocation.Reply => True, others => False);
                  Set_Current_State (Current_Process_Id, Ready);
               end;
            end;

         when Restore_Boot_Endpoints_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               Bad : constant Boolean :=
                       not Params.Control.Flags (Rose.Invocation.Send_Buffer)
                       or else not Params.Control.Flags
                                     (Rose.Invocation.Send_Words);
            begin
               if Bad then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               declare
                  Pages   : System.Storage_Elements.Storage_Array
                    (1 .. Params.Buffer_Length);
                  pragma Import (Ada, Pages);
                  for Pages'Address use Params.Buffer_Address;
                  Success : Boolean;
               begin
                  Rose.Kernel.Processes.Snapshot.Restore_Boot_Endpoints
                    (Pages          => Pages,
                     Endpoint_Count => Natural (Params.Data (0)),
                     Success        => Success);
                  if not Success then
                     Rose.Boot.Console.Put_Line
                       ("kernel: cannot restore the boot servers' endpoints");
                     Return_Error (Params, Rose.Invocation.Request_Error);
                     return;
                  end if;
                  Params.Control.Flags :=
                    (Rose.Invocation.Reply => True, others => False);
                  Set_Current_State (Current_Process_Id, Ready);
               end;
            end;

         when Restore_Interrupt_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               use type Rose.Words.Word;
               use type Rose.Invocation.Parameter_Word_Index;
               Success : Boolean;
            begin
               if Params.Data (0) > 63 then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               Rose.Kernel.Processes.Snapshot.Restore_Interrupt
                 (Interrupt =>
                    Rose.Arch.Interrupts.Interrupt_Vector (Params.Data (0)),
                  Object    => Rose.Invocation.Get_Object_Id (Params.all, 1),
                  Cap       =>
                    Rose.Capabilities.Capability
                      (Params.Data (1 + Rose.Invocation.Word_64_Words)),
                  Success   => Success);
               if not Success then
                  Rose.Boot.Console.Put_Line
                    ("kernel: cannot restore interrupt");
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;
               Params.Control.Flags :=
                 (Rose.Invocation.Reply => True, others => False);
               Set_Current_State (Current_Process_Id, Ready);
            end;

         when Restored_Endpoint_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               use type Rose.Capabilities.Capability;
               use type Rose.Invocation.Parameter_Word_Index;
               use type Rose.Objects.Endpoint_Id;
               use type Rose.Objects.Endpoint_Index;
               Pid      : Process_Id;
               Endpoint : Rose.Objects.Endpoint_Id;
               Local    : Rose.Objects.Endpoint_Index;
               New_Cap  : Rose.Capabilities.Capability;
            begin
               if not Params.Control.Flags (Rose.Invocation.Send_Words)
                 or else Params.Control.Last_Sent_Word
                   < 2 * Rose.Invocation.Word_64_Words
               then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               --  The process's object id, the endpoint's id and the
               --  cap's identifier, each 64-bit value Word_64_Words words.

               Pid :=
                 To_Process_Id (Rose.Invocation.Get_Object_Id (Params.all, 0));
               Endpoint :=
                 Rose.Objects.Endpoint_Id
                   (Rose.Invocation.Get_Object_Id
                      (Params.all, Rose.Invocation.Word_64_Words));

               --  Only the endpoints the process registered itself: this
               --  makes no new ones.

               Local :=
                 (if Pid = Null_Process_Id then 0
                  else Find_Endpoint (Pid, Endpoint));
               if Local = 0 then
                  Return_Error (Params, Rose.Invocation.Invalid_Object);
                  return;
               end if;

               New_Cap := Create_Cap (Current_Process_Id);
               if New_Cap = Rose.Capabilities.Null_Capability then
                  Return_Error (Params, Rose.Invocation.Out_Of_Capabilities);
                  return;
               end if;

               Set_Cap
                 (Current_Process_Id, New_Cap,
                  Rose.Capabilities.Layout.Endpoint_Capability
                    (To_Object_Id (Pid), Local,
                     Rose.Objects.Capability_Identifier
                       (Params.Data (2 * Rose.Invocation.Word_64_Words))));

               Params.all :=
                 (Control =>
                    (Flags  => (Rose.Invocation.Reply => True,
                                others                => False),
                     others => <>),
                  others  => <>);
               Rose.Invocation.Send_Cap (Params.all, New_Cap);
               Set_Current_State (Current_Process_Id, Ready);
            end;

         when Restart_Endpoint =>
            Rose.Boot.Console.Put_Line ("kernel: restarting");
            Rose.Arch.Restart;

         when Boot_Tags_Endpoint =>
            declare
               use Rose.Kernel.Processes;
               use type Rose.Capabilities.Capability;
               use type Rose.Invocation.Parameter_Word_Index;
               use type Rose.Words.Word;
               Tag_Type : constant Rose.Words.Word := Params.Data (0);
               New_Cap  : Rose.Capabilities.Capability;
            begin
               if not Params.Control.Flags (Rose.Invocation.Send_Words)
                 or else Params.Control.Last_Sent_Word /= 0
                 or else Tag_Type not in 1 .. 16#FFFF#
               then
                  Return_Error (Params, Rose.Invocation.Request_Error);
               else
                  New_Cap := Create_Cap (Current_Process_Id);
                  if New_Cap = Rose.Capabilities.Null_Capability then
                     Return_Error
                       (Params, Rose.Invocation.Out_Of_Capabilities);
                  else
                     Set_Cap
                       (Pid    => Current_Process_Id,
                        Cap    => New_Cap,
                        Layout =>
                          (Header  =>
                             (Cap_Type =>
                                  Rose.Capabilities.Layout.Kernel_Cap,
                              Endpoint => Read_Boot_Tag_Endpoint,
                              others   => <>),
                           Payload => Rose.Objects.Object_Id (Tag_Type)));
                     Params.Control.Flags :=
                       (Rose.Invocation.Reply     => True,
                        Rose.Invocation.Send_Caps => True,
                        others                    => False);
                     Params.Control.Last_Sent_Cap := 0;
                     Params.Caps (0) := New_Cap;
                  end if;
               end if;
               Set_Current_State (Current_Process_Id, Ready);
            end;

         when Hold_Calls_Endpoint | Release_Calls_Endpoint
            | Swap_Processes_Endpoint | Process_State_Endpoint
            | Checkpoint_Hold_Endpoint
         =>
            Handover (Cap.Header.Endpoint, Params);

         when Read_Boot_Tag_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
            else
               declare
                  Storage : System.Storage_Elements.Storage_Array
                    (1 .. Params.Buffer_Length);
                  pragma Import (Ada, Storage);
                  for Storage'Address use Params.Buffer_Address;
                  Size    : Rose.Words.Word_32;
               begin
                  Rose.Multiboot.Copy_Tag
                    (Tag_Type => Rose.Words.Word_32 (Cap.Payload),
                     To       => Storage,
                     Size     => Size);
                  Params.all :=
                    (Control =>
                       (Flags => (Rose.Invocation.Reply => True,
                                  others                => False),
                        others => <>),
                     others  => <>);
                  Rose.Invocation.Send_Word
                    (Params.all, Rose.Words.Word (Size));
               end;
            end if;
            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Process_Readings_Endpoint =>
            if not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
              or else System.Storage_Elements."<"
                (Params.Buffer_Length, Rose.Limits.Page_Size)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               First    : constant Rose.Words.Word :=
                            (if Params.Control.Flags
                               (Rose.Invocation.Send_Words)
                             then Params.Data (0)
                             else 0);
               Readings : Rose.Process_Readings.Process_Reading_Array
                 with Import, Address => Params.Buffer_Address;
               Count    : Natural;
               Next     : Rose.Words.Word;
               Low      : Rose.Words.Word;
               High     : Rose.Words.Word;
            begin
               Rose.Kernel.Processes.Read_Processes
                 (First, Readings, Count, Next);
               Rose.Kernel.Clock.Current_Ticks_64 (Low, High);
               Reply_With_Word (Params, Rose.Words.Word (Count));
               Rose.Invocation.Send_Word (Params.all, Next);
               Rose.Invocation.Send_Word (Params.all, Low);
               Rose.Invocation.Send_Word (Params.all, High);
            end;

         when Process_Caps_Endpoint =>
            if Rose.Invocation.Sent_Word_Count (Params.all) < 1
              or else not Params.Control.Flags (Rose.Invocation.Send_Buffer)
              or else not Params.Control.Flags
                (Rose.Invocation.Writable_Buffer)
              or else System.Storage_Elements."<"
                (Params.Buffer_Length, Rose.Limits.Page_Size)
            then
               Rose.Kernel.Processes.Return_Error
                 (Params, Rose.Invocation.Request_Error);
               return;
            end if;

            declare
               use type Rose.Kernel.Processes.Process_Id;
               Pid      : constant Rose.Kernel.Processes.Process_Id :=
                            Rose.Kernel.Processes.To_Process_Id
                              (Rose.Objects.Object_Id (Params.Data (0)));
               First    : constant Rose.Words.Word :=
                            (if Rose.Invocation.Sent_Word_Count
                               (Params.all) > 1
                             then Params.Data (1)
                             else 0);
               Readings : Rose.Cap_Readings.Cap_Reading_Array
                 with Import, Address => Params.Buffer_Address;
               Count    : Natural;
               Next     : Rose.Words.Word;
            begin
               if Pid = Rose.Kernel.Processes.Null_Process_Id then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Invalid_Object);
                  return;
               end if;

               Rose.Kernel.Processes.Read_Caps
                 (Pid, First, Readings, Count, Next);
               Reply_With_Word (Params, Rose.Words.Word (Count));
               Rose.Invocation.Send_Word (Params.all, Next);
            end;

         when Process_Trace_Endpoint =>

            --  Set or read a process's trace flags by its object id (ADR
            --  0083, section 2; #2426).

            declare
               use type Rose.Words.Word;
               use type Rose.Kernel.Processes.Process_Id;
               Count : constant Natural :=
                         (if Params.Control.Flags
                            (Rose.Invocation.Send_Words)
                          then Rose.Invocation.Sent_Word_Count (Params.all)
                          else 0);
               Pid   : constant Rose.Kernel.Processes.Process_Id :=
                         (if Count > 0
                          then Rose.Kernel.Processes.To_Process_Id
                            (Rose.Objects.Object_Id (Params.Data (0)))
                          else Rose.Kernel.Processes.Null_Process_Id);
            begin
               if Count = 0
                 or else (Count > 1
                          and then Params.Data (1)
                            > Rose.Trace_Flags.All_Flags)
               then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Request_Error);
               elsif Pid = Rose.Kernel.Processes.Null_Process_Id then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Invalid_Object);
               else
                  declare
                     Old : constant Rose.Words.Word :=
                             Rose.Kernel.Processes.Trace_Flags (Pid);
                  begin
                     if Count > 1 then
                        Rose.Kernel.Processes.Set_Trace_Flags
                          (Pid, Params.Data (1));
                     end if;
                     Reply_With_Word (Params, Old);
                  end;
               end if;
            end;

            Rose.Kernel.Processes.Set_Current_State
              (Rose.Kernel.Processes.Current_Process_Id,
               Rose.Kernel.Processes.Ready);

         when Create_Account_Endpoint =>

            --  A word asks for a trace of that many pages (ADR 0081,
            --  section 7; #2413), which one account at a time can have.

            declare
               use type Rose.Words.Word;
               use type Rose.Kernel.Accounts.Account_Reference;
               use type Rose.Capabilities.Capability;
               Pages     : constant Rose.Words.Word :=
                             (if Params.Control.Flags
                                (Rose.Invocation.Send_Words)
                              then Params.Data (0) else 0);
               Account   : Rose.Kernel.Accounts.Account_Reference :=
                             Rose.Kernel.Accounts.No_Account;
               Caps      : Rose.Capabilities.Capability_Array (1 .. 4);
               Endpoints : constant array (Caps'Range)
                 of Rose.Objects.Endpoint_Index :=
                   (Rose.Account_Readings.Read_Endpoint,
                    Rose.Account_Readings.Release_Endpoint,
                    Rose.Account_Readings.Charge_Endpoint,
                    Rose.Account_Readings.Stop_Endpoint);
            begin
               if Pages > Rose.Account_Readings.Max_Trace_Pages then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Request_Error);
                  return;
               end if;

               Account := Rose.Kernel.Accounts.Allocate (Natural (Pages));

               if Account = Rose.Kernel.Accounts.No_Account then
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Request_Would_Block);
                  return;
               end if;

               Rose.Kernel.Processes.Create_Caps
                 (Rose.Kernel.Processes.Current_Process_Id, Caps);

               if Caps (Caps'First) = Rose.Capabilities.Null_Capability then
                  Rose.Kernel.Accounts.Release (Account);
                  Rose.Kernel.Processes.Return_Error
                    (Params, Rose.Invocation.Out_Of_Capabilities);
                  return;
               end if;

               for Index in Caps'Range loop
                  Rose.Kernel.Processes.Set_Cap
                    (Pid    => Rose.Kernel.Processes.Current_Process_Id,
                     Cap    => Caps (Index),
                     Layout =>
                       (Header  =>
                          (Cap_Type =>
                             Rose.Capabilities.Layout.Account_Cap,
                           Endpoint => Endpoints (Index),
                           others   => <>),
                        Payload =>
                          Rose.Kernel.Accounts.To_Object_Id (Account)));
               end loop;

               Params.all :=
                 (Control =>
                    (Flags  =>
                       (Rose.Invocation.Reply => True,
                        others                => False),
                     others => <>),
                  others  => <>);

               --  Send_Cap sets Send_Caps with the first.

               for Index in Caps'Range loop
                  Rose.Invocation.Send_Cap (Params.all, Caps (Index));
               end loop;

               Rose.Kernel.Processes.Set_Current_State
                 (Rose.Kernel.Processes.Current_Process_Id,
                  Rose.Kernel.Processes.Ready);
            end;

         when others =>
            Rose.Kernel.Panic.Panic
              ("bad kernel cap endpoint");

      end case;
   end Handle;

   --------------
   -- Handover --
   --------------

   procedure Handover
     (Endpoint : Rose.Objects.Endpoint_Index;
      Params   : Rose.Invocation.Invocation_Access)
   is
      use Rose.Kernel.Processes;
      use type Rose.Invocation.Parameter_Word_Index;
      use type Rose.Objects.Endpoint_Id;
      use type Rose.Objects.Endpoint_Index;
      Swap   : constant Boolean := Endpoint = Swap_Processes_Endpoint;
      Hold   : constant Boolean :=
                 Endpoint = Hold_Calls_Endpoint
                   or else Endpoint = Checkpoint_Hold_Endpoint;
      First  : constant Process_Id := Sent_Process (Params, 0);
      Second : constant Process_Id :=
                 (if Swap then Sent_Process (Params, 1) else Null_Process_Id);
      State  : Rose.Words.Word := 0;
   begin
      if First = Null_Process_Id
        or else (Swap and then Second = Null_Process_Id)
        or else (Hold and then Is_Retired (First))
      then
         Return_Error (Params, Rose.Invocation.Request_Error);
         return;
      end if;

      case Endpoint is
         when Hold_Calls_Endpoint | Checkpoint_Hold_Endpoint =>

            --  An optional second cap names the one process whose calls
            --  get through the hold: the new version (#866), or mem
            --  (#1061).

            declare
               use type Rose.Invocation.Capability_Index;
               Except  : Rose.Objects.Endpoint_Id := 0;
               Caller  : Process_Id := Null_Process_Id;
               Success : Boolean;
            begin
               if Params.Control.Flags (Rose.Invocation.Send_Words) then
                  Except := Rose.Objects.Endpoint_Id (Params.Data (0));
                  if not Rose.Invocation.Object_Fits_In_Word
                    and then Params.Control.Last_Sent_Word >= 1
                  then
                     Except := Except
                       + 2 ** 32 * Rose.Objects.Endpoint_Id (Params.Data (1));
                  end if;
               end if;
               if Params.Control.Last_Sent_Cap >= 1 then
                  Caller := Sent_Process (Params, 1);
                  if Caller = Null_Process_Id then
                     Return_Error (Params, Rose.Invocation.Request_Error);
                     return;
                  end if;
               end if;
               if Endpoint = Checkpoint_Hold_Endpoint then
                  Hold_Calls_For_Checkpoint (First, Except, Caller, Success);
               else
                  Hold_Calls (First, Except, Caller, Success);
               end if;
               if not Success then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;
            end;

         when Release_Calls_Endpoint =>
            Release_Calls (First);

         when Swap_Processes_Endpoint =>
            declare
               Success : Boolean;
            begin
               Swap_Processes (First, Second, Success);
               if not Success then
                  Return_Error (Params, Rose.Invocation.Request_Error);
                  return;
               end if;
            end;

         when Process_State_Endpoint =>
            State :=
              (case Current_Activity (First) is
                  when Other     => 0,
                  when Receiving => 1,
                  when Calling   => 2,
                  when Pausing   => 2);

         when others =>
            null;
      end case;

      Params.all :=
        (Control =>
           (Flags  => (Rose.Invocation.Reply => True,
                       others                => False),
            others => <>),
         others  => <>);

      if Endpoint = Process_State_Endpoint then
         Rose.Invocation.Send_Word (Params.all, State);
         Rose.Invocation.Send_Object_Id (Params.all, To_Object_Id (First));
      end if;

      Set_Current_State (Current_Process_Id, Ready);
   end Handover;

   -----------------
   -- Process_Cap --
   -----------------

   function Process_Cap
     (Pid      : Rose.Kernel.Processes.Process_Id;
      Endpoint : Rose.Objects.Endpoint_Index)
      return Rose.Capabilities.Layout.Capability_Layout
   is
      use Rose.Capabilities.Layout;
   begin
      return Capability_Layout'
        (Header  =>
           Capability_Header'
             (Cap_Type         => Process_Cap,
              Endpoint         => Endpoint,
              others           => <>),
         Payload =>
           Rose.Kernel.Processes.To_Object_Id (Pid));
   end Process_Cap;

   ---------------------
   -- Reply_With_Word --
   ---------------------

   procedure Reply_With_Word
     (Params : Rose.Invocation.Invocation_Access;
      Value  : Rose.Words.Word)
   is
   begin
      Params.all :=
        (Control =>
           (Flags  => (Rose.Invocation.Reply => True, others => False),
            others => <>),
         others  => <>);
      Rose.Invocation.Send_Word (Params.all, Value);
      Rose.Kernel.Processes.Set_Current_State
        (Rose.Kernel.Processes.Current_Process_Id,
         Rose.Kernel.Processes.Ready);
   end Reply_With_Word;

   ------------------
   -- Sent_Process --
   ------------------

   function Sent_Process
     (Params : Rose.Invocation.Invocation_Access;
      Index  : Rose.Invocation.Capability_Index)
      return Rose.Kernel.Processes.Process_Id
   is
      use Rose.Kernel.Processes;
      use type Rose.Capabilities.Layout.Capability_Type;
      use type Rose.Invocation.Capability_Index;
      Pid    : constant Process_Id := Current_Process_Id;
      Layout : Rose.Capabilities.Layout.Capability_Layout;
   begin
      if not Params.Control.Flags (Rose.Invocation.Send_Caps)
        or else Index > Params.Control.Last_Sent_Cap
        or else not Has_Cap (Pid, Params.Caps (Index))
      then
         return Null_Process_Id;
      end if;

      Get_Cap (Pid, Params.Caps (Index), Layout);

      if Layout.Header.Cap_Type /= Rose.Capabilities.Layout.Endpoint_Cap
        and then Layout.Header.Cap_Type
          /= Rose.Capabilities.Layout.Process_Cap
      then
         return Null_Process_Id;
      end if;

      return To_Process_Id (Rose.Capabilities.Layout.Object_Of (Layout));
   end Sent_Process;

   -----------------
   -- Write_Image --
   -----------------

   procedure Write_Image
     (Current  : in out Rose.Objects.Object_Id;
      Storage  : out System.Storage_Elements.Storage_Array;
      Last     : out System.Storage_Elements.Storage_Offset;
      Complete : out Boolean)
   is
      pragma Unreferenced (Current);
      use System.Storage_Elements;
   begin
      Last := Storage'First - 1;
      Rose.Devices.To_Storage
        (Storage, Last, Rose.Words.Word_64'(System_Image_Start_Magic));
      Rose.Devices.To_Storage
        (Storage, Last, Rose.Words.Word_64'(System_Image_End_Magic));
      Complete := True;
   end Write_Image;

end Rose.Kernel.Capabilities.Kernel_Caps;
