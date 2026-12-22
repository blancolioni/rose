with System.Machine_Code;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Devices.Port_IO;
with Rose.Invocation;
with Rose.System_Calls.Server;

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
   --  Each controller has one page in each of these, by its index

   Frame_Count : constant := 1024;

   Interrupt_QH_Offset : constant := 16#00#;
   Control_QH_Offset   : constant := 16#10#;
   Bulk_QH_Offset      : constant := 16#20#;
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
   --  The signal bit of Wait's timer. The poll's timer has another, and
   --  is never set while Wait waits.

   Wait_Signal  : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   Wait_Receive : Rose.Capabilities.Capability :=
                    Rose.Capabilities.Null_Capability;
   --  The cap that Wait's timer signals, and the cap that Wait receives
   --  the kernel's Signalled message with, made by the first Wait, as
   --  Rose.Timer_Waits makes them (#1073)

   Hook : Interrupt_Hook := null;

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
   --  descriptors, link its three queue heads, each empty, and point
   --  every frame at the first

   -------------
   -- Barrier --
   -------------

   procedure Barrier is
   begin
      System.Machine_Code.Asm
        ("", Volatile => True, Clobber => "memory");
   end Barrier;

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
   -- Set_Up_Schedule --
   ---------------------

   procedure Set_Up_Schedule (Controller : UHCI_Controller) is
      Interrupt_QH : constant Integer_Address :=
                       Queues (Controller) + Interrupt_QH_Offset;
      Control_QH   : constant Integer_Address :=
                       Queues (Controller) + Control_QH_Offset;
      Bulk_QH      : constant Integer_Address :=
                       Queues (Controller) + Bulk_QH_Offset;
   begin
      declare
         Pages : Storage_Array (1 .. Page_Size)
           with Import, Volatile, Address => To_Address (Queues (Controller));
      begin
         Pages := (others => 0);
      end;

      Put_32 (Interrupt_QH, Word_32 (Control_QH) or Link_Queue);
      Put_32 (Interrupt_QH + 4, Link_Terminate);
      Put_32 (Control_QH, Word_32 (Bulk_QH) or Link_Queue);
      Put_32 (Control_QH + 4, Link_Terminate);
      Put_32 (Bulk_QH, Link_Terminate);
      Put_32 (Bulk_QH + 4, Link_Terminate);

      for Frame in 0 .. Frame_Count - 1 loop
         Put_32 (Frame_List (Controller) + Integer_Address (Frame) * 4,
                 Word_32 (Interrupt_QH) or Link_Queue);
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
      Out_16 (Controller, USBINTR,
              Interrupt_On_Error or Interrupt_On_Complete);
      Out_16 (Controller, USBCMD,
              Command_Run or Command_Configured or Command_Max_Packet);
      Write_Legacy_Support (Legacy_Running);

      Controller.Wait (Poll_Interval);
      Success := (In_16 (Controller, USBSTS) and Status_Halted) = 0;

   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Success := False;
   end Start;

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
      begin
         loop
            Rose.System_Calls.Initialize_Receive (Params, Wait_Receive);
            Rose.System_Calls.Receive_Words (Params, 1);
            Rose.System_Calls.Invoke_Capability (Params);

            if not Params.Control.Flags (Rose.Invocation.Error) then
               if Params.Endpoint
                 = Rose.Interfaces.Devices.Interrupt_Handler
                     .Handle_Interrupt_Endpoint
               then
                  if Hook /= null then
                     Hook (Params.Identifier);
                  end if;
               elsif Params.Control.Flags (Rose.Invocation.Send_Words)
                 and then (Params.Data (0) and 2 ** Wait_Bit) /= 0
               then
                  exit;
               end if;
            end if;
         end loop;

         --  The timer forgets a timer that has fired, so the cap for
         --  destroying it is no use now (#503).

         Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      end;
   end Wait;

end USB_UHCI.Host;
