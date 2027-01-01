with System.Machine_Code;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Devices.Port_IO;
with Rose.Invocation;
with Rose.Signals;
with Rose.System_Calls.Server;
with Rose.Threads;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Devices.Interrupt_Handler;
with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Signalled;
with Rose.Interfaces.Time.Timer.Client;

package body USB_UHCI.Host is

   use System.Storage_Elements;
   use Rose.Words;
   use Rose.USB;

   Page_Size : constant := 4096;

   Frame_List_Base : constant := First_DMA_Page * Page_Size;
   Queue_Base      : constant := Frame_List_Base + 4 * Page_Size;
   Buffer_Base     : constant := Frame_List_Base + 8 * Page_Size;
   Interrupt_Base  : constant := Frame_List_Base + 12 * Page_Size;
   Bulk_TD_Base    : constant := Frame_List_Base + 16 * Page_Size;
   Bulk_Data_Base  : constant := Frame_List_Base + 20 * Page_Size;
   --  Each controller has one page in each of these, by its index

   Frame_Count : constant := 1024;

   Interrupt_QH_Offset : constant := 16#00#;
   Control_QH_Offset   : constant := 16#10#;
   Bulk_QH_Offset      : constant := 16#20#;
   --  The interrupt queue head of every frame, which is the tree's head
   --  for an interval of one frame. The heads for 2, 4, 8, 16 and 32
   --  frames follow the bulk queue head.

   Max_Level : constant := 5;
   type Interval_Level is range 0 .. Max_Level;
   --  An interval of 2 ** Level frames

   Slot_Size        : constant := 16#80#;
   Slot_TD_Offset   : constant := 16#20#;
   Slot_Data_Offset : constant := 16#40#;
   --  Each interrupt slot's part of the interrupt page: its queue head,
   --  its transfer descriptor, and its buffer

   Bulk_Polls : constant := 500;
   --  A bulk transfer is polled every 10 ms, for five seconds at most
   First_TD_Offset     : constant := 16#100#;
   TD_Size             : constant := 32;
   --  A transfer descriptor is 16 bytes of the controller's, aligned to
   --  16, and 16 that are the software's, which nothing uses
   Max_TDs             : constant :=
                           (Page_Size - First_TD_Offset) / TD_Size;

   Setup_Offset     : constant := 0;
   Data_Offset      : constant := 16#40#;
   Max_Data_Length  : constant := Page_Size - Data_Offset;

   --  The registers, as offsets in BAR 4

   USBCMD    : constant Word_8 := 16#00#;
   USBSTS    : constant Word_8 := 16#02#;
   USBINTR   : constant Word_8 := 16#04#;
   FRNUM     : constant Word_8 := 16#06#;
   FRBASEADD : constant Word_8 := 16#08#;
   PORTSC_1  : constant Word_8 := 16#10#;
   --  PORTSC_2 follows it

   Command_Run          : constant Word_16 := 16#0001#;
   Command_Reset        : constant Word_16 := 16#0002#;
   Command_Global_Reset : constant Word_16 := 16#0004#;
   Command_Configured   : constant Word_16 := 16#0040#;
   Command_Max_Packet   : constant Word_16 := 16#0080#;
   --  Run, reset the controller, reset the bus, the configure flag, and
   --  64-byte packets for bandwidth reclamation

   Status_Halted : constant Word_16 := 16#0020#;
   Status_All    : constant Word_16 := 16#001F#;
   --  The status bits, which writing 1 clears; Halted isn't one of them

   Interrupt_On_Error    : constant Word_16 := 16#0001#;
   Interrupt_On_Complete : constant Word_16 := 16#0004#;
   --  Timeouts and CRC errors, and transfer descriptors marked IOC

   Started_Interrupts : constant Word_16 :=
                          Interrupt_On_Error or Interrupt_On_Complete;
   --  The interrupts that Start enables, which Is_Started looks for

   Port_Connected      : constant Word_16 := 16#0001#;
   Port_Connect_Change : constant Word_16 := 16#0002#;
   Port_Enabled        : constant Word_16 := 16#0004#;
   Port_Enable_Change  : constant Word_16 := 16#0008#;
   Port_Low_Speed      : constant Word_16 := 16#0100#;
   Port_Reset          : constant Word_16 := 16#0200#;

   Legacy_Support : constant := 48;
   --  LEGSUP, at C0 in the configuration space (#1966)

   Legacy_Take_Over : constant Word_32 := 16#8F00#;
   --  Clear the BIOS's SMI enables, and its status bits, which writing 1
   --  clears, and PIRQ's enable: the BIOS stops emulating a PS/2
   --  keyboard for USB keyboards, as Linux's uhci_reset_hc does
   --  (USBLEGSUP_RWC)

   Legacy_Running : constant Word_32 := 16#2000#;
   --  Only PIRQ's enable, so that the controller's interrupt goes to its
   --  line (Linux's USBLEGSUP_DEFAULT)

   Link_Terminate : constant Word_32 := 16#0001#;
   Link_Queue     : constant Word_32 := 16#0002#;
   Link_Depth     : constant Word_32 := 16#0004#;

   --  Short packet detect (bit 29) is never set: a short packet ends the
   --  data stage, and the status stage goes on, as a control transfer
   --  wants.

   TD_Short_Packet : constant Word_32 := 16#2000_0000#;
   --  Short packet detect: a short packet ends the transfer, and the
   --  controller leaves the descriptors after it in the queue, so that
   --  a bulk IN transfer ends with it. A control transfer has it clear.

   TD_Three_Errors : constant Word_32 := 16#1800_0000#;
   TD_Low_Speed    : constant Word_32 := 16#0400_0000#;
   TD_IOC          : constant Word_32 := 16#0100_0000#;
   TD_Active       : constant Word_32 := 16#0080_0000#;
   TD_Stalled      : constant Word_32 := 16#0040_0000#;
   TD_Timeout      : constant Word_32 := 16#0004_0000#;
   TD_Errors       : constant Word_32 := 16#0076_0000#;
   --  Stalled, data buffer error, babble, CRC or timeout, and bit stuff:
   --  the controller has stopped the queue at this descriptor. NAK isn't
   --  one: the descriptor stays active, and is tried again.

   PID_Setup : constant Word_32 := 16#2D#;
   PID_In    : constant Word_32 := 16#69#;
   PID_Out   : constant Word_32 := 16#E1#;

   Poll_Interval    : constant := 10;
   Transfer_Polls   : constant := 100;
   --  A transfer is polled every 10 ms, for a second at most

   Timer      : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Timer_Open : Boolean := False;

   Wait_Bit : constant := 8;
   --  The signal bit of Wait's timer. The server's poll timer has
   --  another, which can fire while Wait waits (#2186).

   Restored_Bit : constant Word := 2 ** Rose.Signals.Restored_Signal;
   --  The kernel's Restored bit, which ends a wait (#2440)

   Wait_Signal  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Wait_Receive : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The cap that Wait's timer signals, and the cap that Wait receives
   --  the kernel's Signalled message with, made by the first Wait, as
   --  Rose.Timer_Waits makes them (#1073)

   Hook         : Interrupt_Hook := null;
   Signals_Hook : Signal_Hook := null;

   procedure Barrier
     with Inline;
   --  Keep the compiler from moving memory accesses across this point.
   --  The controller sees memory as the CPU writes it, in order, on x86.

   function Get_32 (Address : Integer_Address) return Word_32;
   procedure Put_32 (Address : Integer_Address; Value : Word_32);

   function Frame_List (Controller : UHCI_Controller) return Integer_Address
   is (Frame_List_Base + Integer_Address (Controller.Index) * Page_Size);

   function Queues (Controller : UHCI_Controller) return Integer_Address
   is (Queue_Base + Integer_Address (Controller.Index) * Page_Size);

   function Buffer (Controller : UHCI_Controller) return Integer_Address
   is (Buffer_Base + Integer_Address (Controller.Index) * Page_Size);

   function TD
     (Controller : UHCI_Controller;
      Index      : Natural)
      return Integer_Address
   is (Queues (Controller) + First_TD_Offset
       + Integer_Address (Index) * TD_Size);

   function Skeleton
     (Controller : UHCI_Controller;
      Level      : Interval_Level)
      return Integer_Address
   is (Queues (Controller)
       + (if Level = 0 then Interrupt_QH_Offset
          else Bulk_QH_Offset + 16#10# * Integer_Address (Level)));
   --  The tree's queue head for an interval of 2 ** Level frames

   function Level_Of (Interval : Positive) return Interval_Level;
   --  The level of the largest interval of the tree that is no more than
   --  Interval

   function Slot_QH
     (Controller : UHCI_Controller;
      Slot       : Interrupt_Slot)
      return Integer_Address
   is (Interrupt_Base + Integer_Address (Controller.Index) * Page_Size
       + Integer_Address (Slot - 1) * Slot_Size);

   function Slot_TD
     (Controller : UHCI_Controller;
      Slot       : Interrupt_Slot)
      return Integer_Address
   is (Slot_QH (Controller, Slot) + Slot_TD_Offset);

   function Slot_Data
     (Controller : UHCI_Controller;
      Slot       : Interrupt_Slot)
      return Integer_Address
   is (Slot_QH (Controller, Slot) + Slot_Data_Offset);

   function Bulk_TD
     (Controller : UHCI_Controller;
      Index      : Natural)
      return Integer_Address
   is (Bulk_TD_Base + Integer_Address (Controller.Index) * Page_Size
       + Integer_Address (Index) * TD_Size);

   function Bulk_Data (Controller : UHCI_Controller) return Integer_Address
   is (Bulk_Data_Base + Integer_Address (Controller.Index) * Page_Size);

   Max_Bulk_TDs : constant := Page_Size / TD_Size;

   function In_16
     (Controller : UHCI_Controller;
      Register   : Word_8)
      return Word_16
   is (Rose.Devices.Port_IO.Port_In_16
         (Port_In_16_Cap (Controller.Index), Register));

   procedure Out_16
     (Controller : UHCI_Controller;
      Register   : Word_8;
      Value      : Word_16);

   procedure Out_32
     (Controller : UHCI_Controller;
      Register   : Word_8;
      Value      : Word_32);

   function PORTSC (Port : Positive) return Word_8
   is (PORTSC_1 + 2 * Word_8 (Port - 1));

   procedure Set_Up_Schedule (Controller : UHCI_Controller);
   --  Clear the controller's page of queue heads and transfer
   --  descriptors, link its queue heads, each empty, and point each
   --  frame at the head of the tree for its interval

   -------------
   -- Barrier --
   -------------

   procedure Barrier is
   begin
      System.Machine_Code.Asm
        ("", Volatile => True, Clobber => "memory");
   end Barrier;

   -------------------
   -- Bulk_Transfer --
   -------------------

   procedure Bulk_Transfer
     (Controller      : in out UHCI_Controller;
      Address         : Rose.USB.Device_Address;
      Endpoint        : Rose.Words.Word_8;
      Max_Packet_Size : Positive;
      Toggle          : in out Natural;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status)
   is
      Is_In       : constant Boolean := (Endpoint and 16#80#) /= 0;
      Data_Length : constant Natural := Data'Length;
      Packets     : constant Natural :=
                      Natural'Max
                        (1, (Data_Length + Max_Packet_Size - 1)
                         / Max_Packet_Size);
      --  An OUT transfer of no bytes is one zero-length packet
      Bulk_QH     : constant Integer_Address :=
                      Queues (Controller) + Bulk_QH_Offset;
      Done_Count  : Natural := 0;
      --  The descriptors that completed, which the toggle moves on by

      function Size_Of (P : Positive) return Natural
      is (Natural'Min (Max_Packet_Size,
                       Data_Length - (P - 1) * Max_Packet_Size));
      --  The bytes of packet P

   begin
      Length := 0;

      if Data_Length > Max_Bulk_Length or else Packets > Max_Bulk_TDs then
         Status := Failed;
         return;
      end if;

      if not Is_In and then Data_Length > 0 then
         declare
            Out_Bytes : Byte_Array (1 .. Data_Length)
              with Import, Volatile,
                   Address => To_Address (Bulk_Data (Controller));
         begin
            Out_Bytes := Data;
         end;
      end if;

      for P in 1 .. Packets loop
         declare
            Item     : constant Integer_Address := Bulk_TD (Controller, P - 1);
            Size     : constant Natural := Size_Of (P);
            Max_Size : constant Word_32 :=
                         (if Size = 0 then 16#7FF# else Word_32 (Size - 1));
         begin
            Put_32 (Item,
                    (if P = Packets then Link_Terminate
                     else Word_32 (Bulk_TD (Controller, P)) or Link_Depth));
            Put_32 (Item + 4,
                    TD_Three_Errors or TD_Active
                    or (if Is_In then TD_Short_Packet else 0)
                    or (if P = Packets then TD_IOC else 0));
            Put_32 (Item + 8,
                    Max_Size * 2 ** 21
                    or Word_32 ((Toggle + P - 1) mod 2) * 2 ** 19
                    or Word_32 (Endpoint and 16#0F#) * 2 ** 15
                    or Word_32 (Address) * 2 ** 8
                    or (if Is_In then PID_In else PID_Out));
            Put_32 (Item + 12,
                    Word_32 (Bulk_Data (Controller)
                             + Integer_Address ((P - 1) * Max_Packet_Size)));
         end;
      end loop;

      Barrier;
      Put_32 (Bulk_QH + 4, Word_32 (Bulk_TD (Controller, 0)));

      Status := Timed_Out;

      --  The transfer is over when every descriptor has completed, when
      --  one has failed, or, for IN, when one has completed short: the
      --  controller leaves those after it.

      for Poll in 1 .. Bulk_Polls loop
         Controller.Wait (Poll_Interval);

         --  A restore ends the wait (#2440), and leaves the controller
         --  reset and its DMA pages gone: the transfer fails without
         --  touching them, and Restored starts the controller again.

         if not Controller.Is_Started then
            Length := 0;
            Status := Failed;
            return;
         end if;

         Barrier;

         declare
            Over : Boolean := True;
         begin
            Length := 0;
            Done_Count := 0;
            for P in 1 .. Packets loop
               declare
                  State  : constant Word_32 :=
                             Get_32 (Bulk_TD (Controller, P - 1) + 4);
                  Actual : constant Natural :=
                             Natural ((State + 1) and 16#7FF#);
               begin
                  if (State and TD_Active) /= 0 then
                     Over := False;
                     exit;
                  elsif (State and TD_Errors) /= 0 then
                     Status :=
                       (if (State and TD_Stalled) /= 0 then Stalled
                        elsif (State and TD_Timeout) /= 0 then Timed_Out
                        else Failed);
                     exit;
                  end if;

                  Done_Count := Done_Count + 1;
                  Length := Length + Actual;
                  if P = Packets or else (Is_In and then Actual < Size_Of (P))
                  then
                     Status := Completed;
                     exit;
                  end if;
               end;
            end loop;

            exit when Over;
         end;
      end loop;

      --  Take the descriptors out of the queue, finished or not, and let
      --  a frame go by, so that the controller is done with them before
      --  the next transfer uses them.

      Put_32 (Bulk_QH + 4, Link_Terminate);
      Barrier;
      Toggle := (Toggle + Done_Count) mod 2;

      if Status /= Completed then
         Length := 0;
         Controller.Wait (Poll_Interval);
         return;
      end if;

      Length := Natural'Min (Length, Data_Length);

      if Is_In and then Length > 0 then
         declare
            In_Bytes : Byte_Array (1 .. Length)
              with Import, Volatile,
                   Address => To_Address (Bulk_Data (Controller));
         begin
            Data (Data'First .. Data'First + Length - 1) := In_Bytes;
         end;
      end if;
   end Bulk_Transfer;

   ----------------------
   -- Control_Transfer --
   ----------------------

   overriding procedure Control_Transfer
     (Controller      : in out UHCI_Controller;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Max_Packet_Size : Positive;
      Setup           : Rose.USB.Requests.Setup_Packet;
      Data            : in out Rose.USB.Byte_Array;
      Length          : out Natural;
      Status          : out Rose.USB.Transfer_Status)
   is
      Data_Length : constant Natural := Natural (Setup.Length);
      Packets     : constant Natural :=
                      (Data_Length + Max_Packet_Size - 1) / Max_Packet_Size;
      Count       : constant Natural := Packets + 2;
      --  The setup stage's descriptor, the data stage's, and the status
      --  stage's
      Is_In       : constant Boolean := Rose.USB.Requests.Is_In (Setup);
      Control_QH  : constant Integer_Address :=
                      Queues (Controller) + Control_QH_Offset;
      Data_Buffer : constant Integer_Address :=
                      Buffer (Controller) + Data_Offset;

      procedure Put_TD
        (Index  : Natural;
         PID    : Word_32;
         Toggle : Word_32;
         Size   : Natural;
         Where  : Integer_Address);
      --  Fill in transfer descriptor Index, for Size bytes at Where,
      --  linked to the next, or ending the queue if it is the last

      ------------
      -- Put_TD --
      ------------

      procedure Put_TD
        (Index  : Natural;
         PID    : Word_32;
         Toggle : Word_32;
         Size   : Natural;
         Where  : Integer_Address)
      is
         Item     : constant Integer_Address := TD (Controller, Index);
         Last     : constant Boolean := Index = Count - 1;
         Max_Size : constant Word_32 :=
                      (if Size = 0 then 16#7FF# else Word_32 (Size - 1));
      begin
         Put_32 (Item,
                 (if Last then Link_Terminate
                  else Word_32 (TD (Controller, Index + 1)) or Link_Depth));
         Put_32 (Item + 4,
                 TD_Three_Errors or TD_Active
                 or (if Speed = Low_Speed then TD_Low_Speed else 0)
                 or (if Last then TD_IOC else 0));
         Put_32 (Item + 8,
                 Max_Size * 2 ** 21
                 or Toggle * 2 ** 19
                 or Word_32 (Address) * 2 ** 8
                 or PID);
         Put_32 (Item + 12, Word_32 (Where));
      end Put_TD;

   begin
      Length := 0;

      if Data'Length < Data_Length
        or else Data_Length > Max_Data_Length
        or else Count > Max_TDs
      then
         Status := Failed;
         return;
      end if;

      declare
         Setup_Bytes : Byte_Array (1 .. Rose.USB.Requests.Setup_Length)
           with Import, Volatile,
                Address => To_Address (Buffer (Controller) + Setup_Offset);
      begin
         Setup_Bytes := Rose.USB.Requests.To_Bytes (Setup);
      end;

      if not Is_In and then Data_Length > 0 then
         declare
            Out_Bytes : Byte_Array (1 .. Data_Length)
              with Import, Volatile, Address => To_Address (Data_Buffer);
         begin
            Out_Bytes := Data (Data'First .. Data'First + Data_Length - 1);
         end;
      end if;

      --  The data stage's packets toggle from DATA1, and the status
      --  stage, the other way, is always DATA1.

      Put_TD (0, PID_Setup, 0, Rose.USB.Requests.Setup_Length,
              Buffer (Controller) + Setup_Offset);
      for P in 1 .. Packets loop
         Put_TD (P, (if Is_In then PID_In else PID_Out),
                 Word_32 (P mod 2),
                 Natural'Min (Max_Packet_Size,
                              Data_Length - (P - 1) * Max_Packet_Size),
                 Data_Buffer + Integer_Address ((P - 1) * Max_Packet_Size));
      end loop;
      Put_TD (Count - 1, (if Is_In and then Data_Length > 0
                          then PID_Out else PID_In),
              1, 0, 0);

      Barrier;
      Put_32 (Control_QH + 4, Word_32 (TD (Controller, 0)));

      Status := Timed_Out;

      for Poll in 1 .. Transfer_Polls loop
         Controller.Wait (Poll_Interval);

         --  As in Bulk_Transfer: after a restore, fail without touching
         --  the DMA pages (#2440).

         if not Controller.Is_Started then
            Length := 0;
            Status := Failed;
            return;
         end if;

         Barrier;

         declare
            Done : Boolean := True;
         begin
            for I in 0 .. Count - 1 loop
               declare
                  State : constant Word_32 := Get_32 (TD (Controller, I) + 4);
               begin
                  if (State and TD_Active) /= 0 then
                     Done := False;
                     exit;
                  elsif (State and TD_Errors) /= 0 then
                     Status :=
                       (if (State and TD_Stalled) /= 0 then Stalled
                        elsif (State and TD_Timeout) /= 0 then Timed_Out
                        else Failed);
                     Done := True;
                     exit;
                  end if;
               end;
            end loop;

            if Done then
               if Status = Timed_Out
                 and then (Get_32 (TD (Controller, Count - 1) + 4)
                           and (TD_Active or TD_Errors)) = 0
               then
                  Status := Completed;
               end if;
               exit;
            end if;
         end;
      end loop;

      --  Take the descriptors out of the queue, finished or not, and let
      --  a frame go by, so that the controller is done with them before
      --  the next transfer uses them.

      Put_32 (Control_QH + 4, Link_Terminate);
      Barrier;

      if Status /= Completed then
         Controller.Wait (Poll_Interval);
         return;
      end if;

      for P in 1 .. Packets loop
         Length := Length
           + Natural ((Get_32 (TD (Controller, P) + 4) + 1) and 16#7FF#);
      end loop;
      Length := Natural'Min (Length, Data_Length);

      if Is_In and then Length > 0 then
         declare
            In_Bytes : Byte_Array (1 .. Length)
              with Import, Volatile, Address => To_Address (Data_Buffer);
         begin
            Data (Data'First .. Data'First + Length - 1) := In_Bytes;
         end;
      end if;
   end Control_Transfer;

   ------------------
   -- Disable_Port --
   ------------------

   overriding procedure Disable_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive)
   is
   begin
      Out_16 (Controller, PORTSC (Port), 0);
   end Disable_Port;

   ------------
   -- Get_32 --
   ------------

   function Get_32 (Address : Integer_Address) return Word_32 is
      Value : Word_32
        with Import, Volatile, Address => To_Address (Address);
   begin
      return Value;
   end Get_32;

   -----------------
   -- Interrupted --
   -----------------

   procedure Interrupted
     (Controller : in out UHCI_Controller;
      Status     : out Rose.Words.Word_16)
   is
   begin
      Status := In_16 (Controller, USBSTS) and Status_All;
      if Status /= 0 then
         Out_16 (Controller, USBSTS, Status);
      end if;
   end Interrupted;

   -------------
   -- Is_Free --
   -------------

   function Is_Free
     (Controller : UHCI_Controller;
      Slot       : Interrupt_Slot)
      return Boolean
   is (not Controller.Slots (Slot).Used);

   ----------------
   -- Is_Started --
   ----------------

   function Is_Started (Controller : UHCI_Controller) return Boolean
   is (In_16 (Controller, USBINTR) = Started_Interrupts);

   --------------
   -- Level_Of --
   --------------

   function Level_Of (Interval : Positive) return Interval_Level is
      Level : Interval_Level := 0;
   begin
      while Level < Max_Level and then 2 ** Natural (Level + 1) <= Interval
      loop
         Level := Level + 1;
      end loop;
      return Level;
   end Level_Of;

   ---------------
   -- Map_Pages --
   ---------------

   procedure Map_Pages is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, DMA_Pages_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Map_Pages;

   ------------
   -- Out_16 --
   ------------

   procedure Out_16
     (Controller : UHCI_Controller;
      Register   : Word_8;
      Value      : Word_16)
   is
   begin
      Rose.Devices.Port_IO.Port_Out_16
        (Port_Out_16_Cap (Controller.Index), Register, Value);
   end Out_16;

   ------------
   -- Out_32 --
   ------------

   procedure Out_32
     (Controller : UHCI_Controller;
      Register   : Word_8;
      Value      : Word_32)
   is
   begin
      Rose.Devices.Port_IO.Port_Out_32
        (Port_Out_32_Cap (Controller.Index), Register, Value);
   end Out_32;

   --------------------
   -- Poll_Interrupt --
   --------------------

   procedure Poll_Interrupt
     (Controller : in out UHCI_Controller;
      Slot       : Interrupt_Slot;
      Data       : out Report_Buffer;
      Length     : out Natural;
      Event      : out Interrupt_Event)
   is
      State_Of : Slot_State renames Controller.Slots (Slot);
      Item     : constant Integer_Address := Slot_TD (Controller, Slot);
      State    : Word_32;
   begin
      Data := (others => 0);
      Length := 0;
      Event := No_Report;

      if not State_Of.Used or else not State_Of.Running then
         return;
      end if;

      Barrier;
      State := Get_32 (Item + 4);

      if (State and TD_Active) /= 0 then
         return;
      end if;

      if (State and TD_Errors) /= 0 then
         State_Of.Running := False;
         Event := Halted;
         return;
      end if;

      Length := Natural'Min (Natural ((State + 1) and 16#7FF#),
                             Max_Report_Length);
      if Length > 0 then
         declare
            Bytes : Byte_Array (1 .. Length)
              with Import, Volatile,
                   Address => To_Address (Slot_Data (Controller, Slot));
         begin
            Data (1 .. Length) := Bytes;
         end;
      end if;
      Event := Report;

      --  The next report has the other toggle. The controller moved the
      --  queue head past the descriptor, so pointing it back polls the
      --  endpoint again.

      State_Of.Toggle := 1 - State_Of.Toggle;
      Put_32 (Item + 8,
              (Get_32 (Item + 8) and not (2 ** 19))
              or State_Of.Toggle * 2 ** 19);
      Put_32 (Item + 4,
              TD_Three_Errors or TD_Active or TD_IOC
              or (State and TD_Low_Speed));
      Barrier;
      Put_32 (Slot_QH (Controller, Slot) + 4, Word_32 (Item));
   end Poll_Interrupt;

   ----------------
   -- Port_Count --
   ----------------

   overriding function Port_Count
     (Controller : UHCI_Controller)
      return Natural
   is
      pragma Unreferenced (Controller);
   begin
      return 2;
   end Port_Count;

   ------------
   -- Put_32 --
   ------------

   procedure Put_32 (Address : Integer_Address; Value : Word_32) is
      Target : Word_32
        with Import, Volatile, Address => To_Address (Address);
   begin
      Target := Value;
   end Put_32;

   ---------------
   -- Read_Port --
   ---------------

   overriding procedure Read_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive;
      Connected  : out Boolean;
      Changed    : out Boolean)
   is
      Value : constant Word_16 := In_16 (Controller, PORTSC (Port));
   begin
      Connected := (Value and Port_Connected) /= 0;
      Changed := (Value and Port_Connect_Change) /= 0;

      --  Writing 1 to a change bit clears it. The port stays enabled, or
      --  not, as it was.

      if (Value and (Port_Connect_Change or Port_Enable_Change)) /= 0 then
         Out_16 (Controller, PORTSC (Port),
                 Value and (Port_Enabled or Port_Connect_Change
                              or Port_Enable_Change));
      end if;
   end Read_Port;

   ----------------
   -- Reset_Port --
   ----------------

   overriding procedure Reset_Port
     (Controller : in out UHCI_Controller;
      Port       : Positive;
      Enabled    : out Boolean;
      Speed      : out Rose.USB.Speed_Type)
   is
      Register : constant Word_8 := PORTSC (Port);
      Value    : Word_16;
   begin
      Enabled := False;
      Speed := Full_Speed;

      --  The root port drives the reset for 50 ms (USB 2.0, 7.1.7.5).
      --  The port enables only once the reset is over, and may take a
      --  few tries, as Linux's uhci_hub finds.

      Out_16 (Controller, Register, Port_Reset);
      Controller.Wait (50);
      Out_16 (Controller, Register, 0);

      for Attempt in 1 .. 10 loop
         Controller.Wait (Poll_Interval);
         Value := In_16 (Controller, Register);
         exit when (Value and Port_Connected) = 0;

         Out_16 (Controller, Register,
                 Port_Enabled or Port_Connect_Change or Port_Enable_Change);
         Value := In_16 (Controller, Register);
         if (Value and Port_Enabled) /= 0 then
            Enabled := True;
            Speed :=
              (if (Value and Port_Low_Speed) /= 0 then Low_Speed
               else Full_Speed);
            exit;
         end if;
      end loop;

      --  The device has 10 ms to recover from the reset (TRSTRCY).

      if Enabled then
         Controller.Wait (10);
      end if;
   end Reset_Port;

   ------------------------
   -- Set_Interrupt_Hook --
   ------------------------

   procedure Set_Interrupt_Hook (Hook : Interrupt_Hook) is
   begin
      Host.Hook := Hook;
   end Set_Interrupt_Hook;

   ---------------------
   -- Set_Signal_Hook --
   ---------------------

   procedure Set_Signal_Hook (Hook : Signal_Hook) is
   begin
      Signals_Hook := Hook;
   end Set_Signal_Hook;

   ---------------------
   -- Set_Up_Schedule --
   ---------------------

   procedure Set_Up_Schedule (Controller : UHCI_Controller) is
      Control_QH : constant Integer_Address :=
                     Queues (Controller) + Control_QH_Offset;
      Bulk_QH    : constant Integer_Address :=
                     Queues (Controller) + Bulk_QH_Offset;
   begin
      declare
         Pages : Storage_Array (1 .. Page_Size)
           with Import, Volatile, Address => To_Address (Queues (Controller));
      begin
         Pages := (others => 0);
      end;

      for Level in Interval_Level loop
         Put_32 (Skeleton (Controller, Level),
                 (if Level = 0 then Word_32 (Control_QH)
                  else Word_32 (Skeleton (Controller, Level - 1)))
                 or Link_Queue);
         Put_32 (Skeleton (Controller, Level) + 4, Link_Terminate);
      end loop;

      Put_32 (Control_QH, Word_32 (Bulk_QH) or Link_Queue);
      Put_32 (Control_QH + 4, Link_Terminate);
      Put_32 (Bulk_QH, Link_Terminate);
      Put_32 (Bulk_QH + 4, Link_Terminate);

      --  Frame F starts at the head of the largest interval that divides
      --  it, so the head for 2 ** L frames is in every 2 ** L'th frame,
      --  and the heads after it in it too.

      for Frame in 0 .. Frame_Count - 1 loop
         declare
            Level : Interval_Level := 0;
         begin
            while Level < Max_Level
              and then Frame mod 2 ** Natural (Level + 1) = 0
            loop
               Level := Level + 1;
            end loop;

            Put_32 (Frame_List (Controller) + Integer_Address (Frame) * 4,
                    Word_32 (Skeleton (Controller, Level)) or Link_Queue);
         end;
      end loop;

      Barrier;
   end Set_Up_Schedule;

   -----------
   -- Start --
   -----------

   procedure Start
     (Controller : in out UHCI_Controller;
      Index      : Controller_Index;
      Success    : out Boolean)
   is
      PCI : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;

      procedure Write_Legacy_Support (Value : Word_32);
      --  Write LEGSUP. A controller that isn't an Intel design may not
      --  have it, and the write is then left out (#1966).

      --------------------------
      -- Write_Legacy_Support --
      --------------------------

      procedure Write_Legacy_Support (Value : Word_32) is
      begin
         PCI.Write_Config (Legacy_Support, Value);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end Write_Legacy_Support;

   begin
      Controller.Index := Index;
      Controller.Slots := (others => <>);
      Success := False;

      Rose.Interfaces.Devices.Pci_Device.Client.Open
        (PCI, PCI_Device_Cap (Index));
      Write_Legacy_Support (Legacy_Take_Over);
      PCI.Set_Command (16#0005#);

      --  Stop the controller, reset the bus, which resets every device on
      --  it, for 50 ms (USB 2.0, 7.1.7.5), and then the controller.

      Out_16 (Controller, USBINTR, 0);
      Out_16 (Controller, USBCMD, 0);
      Out_16 (Controller, USBCMD, Command_Global_Reset);
      Controller.Wait (50);
      Out_16 (Controller, USBCMD, 0);
      Controller.Wait (Poll_Interval);

      Out_16 (Controller, USBCMD, Command_Reset);
      for Attempt in 1 .. 10 loop
         Controller.Wait (Poll_Interval);
         exit when (In_16 (Controller, USBCMD) and Command_Reset) = 0;
      end loop;

      if (In_16 (Controller, USBCMD) and Command_Reset) /= 0 then
         return;
      end if;

      Set_Up_Schedule (Controller);

      Out_32 (Controller, FRBASEADD, Word_32 (Frame_List (Controller)));
      Out_16 (Controller, FRNUM, 0);
      Out_16 (Controller, USBSTS, Status_All);
      Out_16 (Controller, USBINTR, Started_Interrupts);
      Out_16 (Controller, USBCMD,
              Command_Run or Command_Configured or Command_Max_Packet);
      Write_Legacy_Support (Legacy_Running);

      Controller.Wait (Poll_Interval);
      Success := (In_16 (Controller, USBSTS) and Status_Halted) = 0;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Success := False;
   end Start;

   ---------------------
   -- Start_Interrupt --
   ---------------------

   procedure Start_Interrupt
     (Controller      : in out UHCI_Controller;
      Slot            : Interrupt_Slot;
      Address         : Rose.USB.Device_Address;
      Speed           : Rose.USB.Speed_Type;
      Endpoint        : Rose.Words.Word_8;
      Max_Packet_Size : Positive;
      Interval        : Positive)
   is
      Level : constant Interval_Level := Level_Of (Interval);
      Head  : constant Integer_Address := Skeleton (Controller, Level);
      QH    : constant Integer_Address := Slot_QH (Controller, Slot);
      Item  : constant Integer_Address := Slot_TD (Controller, Slot);
      Size  : constant Natural :=
                Natural'Min (Max_Packet_Size, Max_Report_Length);
   begin
      Controller.Slots (Slot) :=
        (Used     => True,
         Running  => True,
         Interval => 2 ** Natural (Level),
         Toggle   => 0);

      Put_32 (Item, Link_Terminate);
      Put_32 (Item + 4,
              TD_Three_Errors or TD_Active or TD_IOC
              or (if Speed = Low_Speed then TD_Low_Speed else 0));
      Put_32 (Item + 8,
              Word_32 (Size - 1) * 2 ** 21
              or Word_32 (Endpoint and 16#0F#) * 2 ** 15
              or Word_32 (Address) * 2 ** 8
              or PID_In);
      Put_32 (Item + 12, Word_32 (Slot_Data (Controller, Slot)));

      --  The new queue head goes straight after the head of its interval,
      --  in front of the others there.

      Put_32 (QH + 4, Word_32 (Item));
      Put_32 (QH, Get_32 (Head));
      Barrier;
      Put_32 (Head, Word_32 (QH) or Link_Queue);
      Barrier;
   end Start_Interrupt;

   --------------------
   -- Stop_Interrupt --
   --------------------

   procedure Stop_Interrupt
     (Controller : in out UHCI_Controller;
      Slot       : Interrupt_Slot)
   is
      QH       : constant Integer_Address := Slot_QH (Controller, Slot);
      Previous : Integer_Address;
      Next     : Word_32;
   begin
      if not Controller.Slots (Slot).Used then
         return;
      end if;

      --  Find the queue head that links to it, from the head of its
      --  interval, and link that to the one after it.

      Previous :=
        Skeleton (Controller, Level_Of (Controller.Slots (Slot).Interval));
      for Step in 1 .. Max_Interrupt_Endpoints + 1 loop
         Next := Get_32 (Previous);
         exit when (Next and Link_Terminate) /= 0;
         if Integer_Address (Next and not 16#F#) = QH then
            Put_32 (Previous, Get_32 (QH));
            exit;
         end if;
         Previous := Integer_Address (Next and not 16#F#);
      end loop;

      Barrier;
      Controller.Slots (Slot) := (others => <>);

      --  The controller may be reading the queue head in this frame.

      Controller.Wait (2);
   end Stop_Interrupt;

   ----------
   -- Wait --
   ----------

   overriding procedure Wait
     (Controller   : in out UHCI_Controller;
      Milliseconds : Positive)
   is
      pragma Unreferenced (Controller);
      use type Rose.Objects.Endpoint_Id;
   begin
      if not Timer_Open then
         Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
         Wait_Signal := Rose.System_Calls.Create_Signal_Cap (Wait_Bit);
         Wait_Receive :=
           Rose.System_Calls.Server.Create_Receive_Cap
             (Rose.System_Calls.Create_Endpoint_Capability,
              Rose.Interfaces.Processes.Signalled.Signal_Endpoint);
         Timer_Open := True;
      end if;

      --  Rose.Timer_Waits would drop an interrupt that came meanwhile,
      --  which the kernel sends to this receive as to any other, so it
      --  would never be acknowledged, and its line, which the network
      --  card shares, would stay masked.

      declare
         Handle : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                    Timer.Set_Timer
                      (Rose.Words.Word (Milliseconds), Wait_Signal);
         Params : aliased Rose.Invocation.Invocation_Record;
         Kept   : Word := 0;
         --  The signal bits besides Wait_Bit that came meanwhile
      begin
         loop
            Rose.System_Calls.Initialize_Receive (Params, Wait_Receive);
            Rose.System_Calls.Receive_Words
              (Params,
               Natural (Rose.Invocation.Parameter_Word_Index'Last) + 1);
            Rose.System_Calls.Invoke_Capability (Params);

            if not Params.Control.Flags (Rose.Invocation.Error) then
               if Params.Endpoint
                 = Rose.Interfaces.Devices.Interrupt_Handler
                     .Handle_Interrupt_Endpoint
               then
                  if Hook /= null then
                     Hook (Params.Identifier);
                  end if;
               elsif Params.Control.Flags (Rose.Invocation.Send_Words) then
                  Kept := Kept
                    or (Params.Data (0)
                        and not (2 ** Wait_Bit or Restored_Bit));

                  --  The kernel gives a restored process the Restored
                  --  bit, which ends the wait: the timer is a boot
                  --  module, and lost the timer that this wait set when
                  --  the checkpoint was taken (#1378, #2440). The bit is
                  --  the restore notice, which starts the controller
                  --  again, so it goes back to Rose.Threads, to come
                  --  before anything else (#1077).

                  if (Params.Data (0) and Restored_Bit) /= 0 then
                     Rose.Threads.Keep_Restored (Params);
                  end if;

                  exit when (Params.Data (0)
                             and (2 ** Wait_Bit or Restored_Bit)) /= 0;
               end if;
            end if;
         end loop;

         --  The timer forgets a timer that has fired, so the cap for
         --  destroying it is no use now (#503).

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);

         --  Only now, with the receive over: a hook that raises a bit
         --  again would have it back at once from a receive here
         --  (#2186).

         if Kept /= 0 and then Signals_Hook /= null then
            Signals_Hook (Kept);
         end if;
      end;
   end Wait;

end USB_UHCI.Host;
