with System.Machine_Code;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.System_Calls;

package body E1000.Device is

   use Ada.Streams;
   use System.Storage_Elements;
   use Rose.Words;

   Page_Size      : constant := 4096;
   Base           : constant := First_DMA_Page * Page_Size;
   Rx_Ring_Base   : constant := Base;
   Tx_Ring_Base   : constant := Base + 16#100#;
   Rx_Buffer_Base : constant := Base + Page_Size;
   Tx_Buffer_Base : constant := Base + 9 * Page_Size;

   Buffer_Size     : constant := 2048;
   Rx_Count        : constant := 16;
   Tx_Count        : constant := 8;
   Descriptor_Size : constant := 16;
   --  A ring's length must be a multiple of 128 bytes: eight descriptors

   --  The registers, as offsets in BAR 0 (8254x Software Developer's
   --  Manual, section 13)

   CTRL   : constant := 16#0000#;
   STATUS : constant := 16#0008#;
   EERD   : constant := 16#0014#;
   FCAL   : constant := 16#0028#;
   FCAH   : constant := 16#002C#;
   FCT    : constant := 16#0030#;
   FCTTV  : constant := 16#0170#;
   ICR    : constant := 16#00C0#;
   IMS    : constant := 16#00D0#;
   IMC    : constant := 16#00D8#;
   RCTL   : constant := 16#0100#;
   TCTL   : constant := 16#0400#;
   TIPG   : constant := 16#0410#;
   RDBAL  : constant := 16#2800#;
   RDBAH  : constant := 16#2804#;
   RDLEN  : constant := 16#2808#;
   RDH    : constant := 16#2810#;
   RDT    : constant := 16#2818#;
   TDBAL  : constant := 16#3800#;
   TDBAH  : constant := 16#3804#;
   TDLEN  : constant := 16#3808#;
   TDH    : constant := 16#3810#;
   TDT    : constant := 16#3818#;
   MTA    : constant := 16#5200#;
   RAL0   : constant := 16#5400#;
   RAH0   : constant := 16#5404#;

   CTRL_ASDE    : constant Word_32 := 16#0000_0020#;
   CTRL_SLU     : constant Word_32 := 16#0000_0040#;
   CTRL_LRST    : constant Word_32 := 16#0000_0008#;
   CTRL_ILOS    : constant Word_32 := 16#0000_0080#;
   CTRL_RST     : constant Word_32 := 16#0400_0000#;
   CTRL_VME     : constant Word_32 := 16#4000_0000#;
   CTRL_PHY_RST : constant Word_32 := 16#8000_0000#;

   STATUS_LU : constant Word_32 := 16#0000_0002#;

   RAH_AV : constant Word_32 := 16#8000_0000#;
   --  The address in RAL0 and RAH0 is valid

   RCTL_EN    : constant Word_32 := 16#0000_0002#;
   RCTL_BAM   : constant Word_32 := 16#0000_8000#;
   RCTL_SECRC : constant Word_32 := 16#0400_0000#;
   --  Receive, with broadcasts, and strip the frame check sequence. The
   --  buffer size field, 0, is 2048 bytes.

   TCTL_EN   : constant Word_32 := 16#0000_0002#;
   TCTL_PSP  : constant Word_32 := 16#0000_0008#;
   TCTL_CT   : constant Word_32 := 16#0F# * 16#10#;
   TCTL_COLD : constant Word_32 := 16#40# * 16#1000#;
   --  Transmit, padding short frames, with the collision threshold and
   --  distance that the manual gives for full duplex

   TIPG_Copper : constant Word_32 := 16#0060_200A#;
   --  The inter-packet gaps for a copper link: 10, 8 and 6

   ICR_TXDW   : constant Word_32 := 16#01#;
   ICR_LSC    : constant Word_32 := 16#04#;
   ICR_RXDMT0 : constant Word_32 := 16#10#;
   ICR_RXO    : constant Word_32 := 16#40#;
   ICR_RXT0   : constant Word_32 := 16#80#;

   Enabled_Causes : constant Word_32 :=
                      ICR_TXDW or ICR_LSC or ICR_RXDMT0 or ICR_RXO
                      or ICR_RXT0;
   --  The interrupts that the driver takes: a frame sent or received, the
   --  receive ring running low or over, and the link

   Descriptor_Done : constant Word_8 := 16#01#;
   End_Of_Packet   : constant Word_8 := 16#02#;
   --  A descriptor's status bits

   Command_EOP  : constant Word_8 := 16#01#;
   Command_IFCS : constant Word_8 := 16#02#;
   Command_RS   : constant Word_8 := 16#08#;
   --  A transmit descriptor's command: the frame ends here, the card adds
   --  its frame check sequence, and reports when it is done

   Reset_Polls : constant := 1_000_000;
   --  How many times to read CTRL or EERD before giving up on the card

   type Model_State is
      record
         Started  : Boolean := False;
         Kind     : Model := I82540;
         Rx_Next  : Natural := 0;
         --  The receive descriptor that the card fills next
         Tx_Tail  : Natural := 0;
         --  The transmit descriptor that the next frame goes in
         Tx_Clean : Natural := 0;
         --  The oldest transmit descriptor not yet taken back
         MAC      : Word_64 := 0;
      end record;

   State : Model_State;

   Registers : Integer_Address := Register_Window;
   --  Where BAR 0 starts, in the window

   procedure Barrier
     with Inline;
   --  Keep the compiler from moving memory accesses across this point.
   --  The card sees memory as the CPU writes it, in order, on x86.

   function Get_8 (Address : Integer_Address) return Word_8;
   function Get_16 (Address : Integer_Address) return Word_16;
   procedure Put_8 (Address : Integer_Address; Value : Word_8);
   procedure Put_16 (Address : Integer_Address; Value : Word_16);
   procedure Put_32 (Address : Integer_Address; Value : Word_32);

   function Read (Register : Integer_Address) return Word_32;
   procedure Write (Register : Integer_Address; Value : Word_32);
   --  The card's registers, through the window

   function Rx_Descriptor (Index : Natural) return Integer_Address
   is (Rx_Ring_Base + Descriptor_Size * Integer_Address (Index));

   function Tx_Descriptor (Index : Natural) return Integer_Address
   is (Tx_Ring_Base + Descriptor_Size * Integer_Address (Index));

   function Rx_Buffer (Index : Natural) return Integer_Address
   is (Rx_Buffer_Base + Buffer_Size * Integer_Address (Index));

   function Tx_Buffer (Index : Natural) return Integer_Address
   is (Tx_Buffer_Base + Buffer_Size * Integer_Address (Index));

   procedure Clear (Address : Integer_Address; Length : Storage_Count);
   --  Zero Length bytes of the DMA pages from Address

   procedure Clear_Causes;
   --  Read the interrupt cause register, which clears it

   function Read_EEPROM
     (Kind  : Model;
      Index : Word_32;
      Data  : out Word_16)
      return Boolean;
   --  Read word Index of the card's EEPROM through EERD. False if the
   --  card never says that the read is done.

   procedure Read_MAC (Kind : Model);
   --  The card's address, from the receive address registers, which the
   --  card loads from its EEPROM when it is reset, or from the EEPROM
   --  itself if they aren't valid, in which case they are set from it.
   --  State.MAC is 0 if neither gives one.

   procedure Reclaim_Transmit;
   --  Take back the transmit descriptors that the card has finished with

   procedure Set_Up_Rings;
   --  Clear both rings, give every receive descriptor its buffer, and
   --  give the card the rings

   -------------
   -- Barrier --
   -------------

   procedure Barrier is
   begin
      System.Machine_Code.Asm
        ("", Volatile => True, Clobber => "memory");
   end Barrier;

   -----------
   -- Clear --
   -----------

   procedure Clear (Address : Integer_Address; Length : Storage_Count) is
      Bytes : Storage_Array (1 .. Length)
        with Import, Volatile, Address => To_Address (Address);
   begin
      Bytes := (others => 0);
   end Clear;

   ------------------
   -- Clear_Causes --
   ------------------

   procedure Clear_Causes is
      Cause : constant Word_32 := Read (ICR);
      pragma Unreferenced (Cause);
   begin
      null;
   end Clear_Causes;

   -------------------
   -- Frame_Waiting --
   -------------------

   function Frame_Waiting return Boolean is
   begin
      return State.Started
        and then (Get_8 (Rx_Descriptor (State.Rx_Next) + 12)
                  and Descriptor_Done) /= 0;
   end Frame_Waiting;

   -----------
   -- Get_8 --
   -----------

   function Get_8 (Address : Integer_Address) return Word_8 is
      Value : Word_8
        with Import, Volatile, Address => To_Address (Address);
   begin
      return Value;
   end Get_8;

   ------------
   -- Get_16 --
   ------------

   function Get_16 (Address : Integer_Address) return Word_16 is
      Value : Word_16
        with Import, Volatile, Address => To_Address (Address);
   begin
      return Value;
   end Get_16;

   -----------------
   -- Interrupted --
   -----------------

   procedure Interrupted
     (Ours         : out Boolean;
      Link_Changed : out Boolean)
   is
      Cause : constant Word_32 :=
                (if State.Started then Read (ICR) else 0);
   begin
      Ours := (Cause and Enabled_Causes) /= 0;
      Link_Changed := (Cause and ICR_LSC) /= 0;
      if Ours then
         Reclaim_Transmit;
      end if;
   end Interrupted;

   -------------
   -- Link_Up --
   -------------

   function Link_Up return Boolean is
   begin
      return State.Started and then (Read (STATUS) and STATUS_LU) /= 0;
   end Link_Up;

   -----------------
   -- MAC_Address --
   -----------------

   function MAC_Address return Rose.Words.Word_64 is
   begin
      return State.MAC;
   end MAC_Address;

   ---------------
   -- Map_Pages --
   ---------------

   procedure Map_Pages is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, DMA_Pages_Cap);
      Rose.System_Calls.Invoke_Capability (Params);
   end Map_Pages;

   -------------------
   -- Map_Registers --
   -------------------

   procedure Map_Registers
     (Memory  : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_32;
      Success : out Boolean)
   is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Memory);
      Rose.System_Calls.Send_Word (Params, Word'(Register_Window));
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      Success := not Params.Control.Flags (Rose.Invocation.Error);
      Registers := Register_Window + Integer_Address (Offset mod Page_Size);
   end Map_Registers;

   -----------
   -- Put_8 --
   -----------

   procedure Put_8 (Address : Integer_Address; Value : Word_8) is
      Target : Word_8
        with Import, Volatile, Address => To_Address (Address);
   begin
      Target := Value;
   end Put_8;

   ------------
   -- Put_16 --
   ------------

   procedure Put_16 (Address : Integer_Address; Value : Word_16) is
      Target : Word_16
        with Import, Volatile, Address => To_Address (Address);
   begin
      Target := Value;
   end Put_16;

   ------------
   -- Put_32 --
   ------------

   procedure Put_32 (Address : Integer_Address; Value : Word_32) is
      Target : Word_32
        with Import, Volatile, Address => To_Address (Address);
   begin
      Target := Value;
   end Put_32;

   ----------
   -- Read --
   ----------

   function Read (Register : Integer_Address) return Word_32 is
      Value : Word_32
        with Import, Volatile, Address => To_Address (Registers + Register);
   begin
      return Value;
   end Read;

   -----------------
   -- Read_EEPROM --
   -----------------

   function Read_EEPROM
     (Kind  : Model;
      Index : Word_32;
      Data  : out Word_16)
      return Boolean
   is

      --  The 82540 has the address in bits 15 .. 8 and says that the
      --  read is done in bit 4; the 82541 has the address in bits
      --  15 .. 2, and done in bit 1. Both start the read with bit 0, and
      --  give the word in bits 31 .. 16.

      Start : constant Word_32 := 1;
      Done  : constant Word_32 :=
                (case Kind is
                    when I82540 => 16#10#,
                    when I82541 => 16#02#);
      Shift : constant Word_32 :=
                (case Kind is
                    when I82540 => 2 ** 8,
                    when I82541 => 2 ** 2);
      Value : Word_32;
   begin
      Data := 0;
      Write (EERD, Start or Index * Shift);
      for I in 1 .. Reset_Polls loop
         Value := Read (EERD);
         if (Value and Done) /= 0 then
            Data := Word_16 (Value / 2 ** 16);
            return True;
         end if;
      end loop;
      return False;
   end Read_EEPROM;

   --------------
   -- Read_MAC --
   --------------

   procedure Read_MAC (Kind : Model) is
      Low  : constant Word_32 := Read (RAL0);
      High : constant Word_32 := Read (RAH0);
      Bytes : array (0 .. 5) of Word_8;
   begin
      State.MAC := 0;

      if (High and RAH_AV) /= 0
        and then (Low /= 0 or else High mod 2 ** 16 /= 0)
      then
         for I in 0 .. 3 loop
            Bytes (I) := Word_8 (Low / 2 ** (8 * I) mod 256);
         end loop;
         Bytes (4) := Word_8 (High mod 256);
         Bytes (5) := Word_8 (High / 256 mod 256);
      else

         --  Words 0 to 2 of the EEPROM are the address, the first byte
         --  of each word first.

         for I in 0 .. 2 loop
            declare
               Data : Word_16;
            begin
               if not Read_EEPROM (Kind, Word_32 (I), Data) then
                  return;
               end if;
               Bytes (2 * I) := Word_8 (Data mod 256);
               Bytes (2 * I + 1) := Word_8 (Data / 256);
            end;
         end loop;

         Write (RAL0,
                Word_32 (Bytes (0)) + Word_32 (Bytes (1)) * 2 ** 8
                + Word_32 (Bytes (2)) * 2 ** 16
                + Word_32 (Bytes (3)) * 2 ** 24);
         Write (RAH0,
                Word_32 (Bytes (4)) + Word_32 (Bytes (5)) * 2 ** 8
                + RAH_AV);
      end if;

      for B of Bytes loop
         State.MAC := State.MAC * 256 + Word_64 (B);
      end loop;
   end Read_MAC;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Model_State'Read (Stream, State);
   end Read_State;

   -------------
   -- Receive --
   -------------

   procedure Receive
     (Frame : out Ada.Streams.Stream_Element_Array;
      Last  : out Ada.Streams.Stream_Element_Offset)
   is
   begin
      Last := Frame'First - 1;

      if not Frame_Waiting then
         return;
      end if;

      Barrier;

      declare
         Index      : constant Natural := State.Rx_Next;
         Descriptor : constant Integer_Address := Rx_Descriptor (Index);
         Length     : constant Word_16 := Get_16 (Descriptor + 8);
         Status     : constant Word_8 := Get_8 (Descriptor + 12);
         Errors     : constant Word_8 := Get_8 (Descriptor + 13);
      begin

         --  A frame is in one buffer, since the card never receives one
         --  longer than 1522 bytes without long packets (RCTL.LPE), so a
         --  descriptor without its end is dropped, as is one with errors.

         if (Status and End_Of_Packet) /= 0
           and then Errors = 0
           and then Length > 0
         then
            declare
               Count   : constant Stream_Element_Offset :=
                           Stream_Element_Offset'Min
                             (Frame'Length,
                              Stream_Element_Offset'Min
                                (Stream_Element_Offset (Length),
                                 Max_Frame_Size));
               Data    : Stream_Element_Array (1 .. Count)
                 with Import, Address => To_Address (Rx_Buffer (Index));
            begin
               Frame (Frame'First .. Frame'First + Count - 1) := Data;
               Last := Frame'First + Count - 1;
            end;
         end if;

         --  The descriptor goes back to the card as the new tail, which
         --  it may fill once it has filled the one before.

         Put_8 (Descriptor + 12, 0);
         State.Rx_Next := (Index + 1) mod Rx_Count;
         Barrier;
         Write (RDT, Word_32 (Index));
      end;
   end Receive;

   ----------------------
   -- Reclaim_Transmit --
   ----------------------

   procedure Reclaim_Transmit is
   begin
      while State.Tx_Clean /= State.Tx_Tail
        and then (Get_8 (Tx_Descriptor (State.Tx_Clean) + 12)
                  and Descriptor_Done) /= 0
      loop
         State.Tx_Clean := (State.Tx_Clean + 1) mod Tx_Count;
      end loop;
   end Reclaim_Transmit;

   ----------
   -- Send --
   ----------

   procedure Send
     (Frame : Ada.Streams.Stream_Element_Array;
      Sent  : out Boolean)
   is
      Index : constant Natural := State.Tx_Tail;
      Next  : constant Natural := (Index + 1) mod Tx_Count;
   begin
      Sent := False;

      if not State.Started
        or else Frame'Length = 0
        or else Frame'Length > Max_Frame_Size
      then
         return;
      end if;

      Reclaim_Transmit;

      --  The ring is full when the tail would reach the oldest descriptor
      --  that hasn't been taken back.

      if Next = State.Tx_Clean then
         return;
      end if;

      declare
         Descriptor : constant Integer_Address := Tx_Descriptor (Index);
         Data       : Stream_Element_Array (1 .. Frame'Length)
           with Import, Address => To_Address (Tx_Buffer (Index));
      begin
         Data := Frame;
         Put_32 (Descriptor, Word_32 (Tx_Buffer (Index)));
         Put_32 (Descriptor + 4, 0);
         Put_16 (Descriptor + 8, Word_16 (Frame'Length));
         Put_8 (Descriptor + 10, 0);
         Put_8 (Descriptor + 11, Command_EOP or Command_IFCS or Command_RS);
         Put_8 (Descriptor + 12, 0);
         Put_8 (Descriptor + 13, 0);
         Put_16 (Descriptor + 14, 0);
         Barrier;
         State.Tx_Tail := Next;
         Write (TDT, Word_32 (Next));
         Sent := True;
      end;
   end Send;

   ------------------
   -- Set_Up_Rings --
   ------------------

   procedure Set_Up_Rings is
   begin
      Clear (Base, Page_Size);

      for I in 0 .. Rx_Count - 1 loop
         Put_32 (Rx_Descriptor (I), Word_32 (Rx_Buffer (I)));
      end loop;

      Barrier;

      --  The card may fill every receive descriptor but the one before
      --  the head, since a full ring would look like an empty one.

      Write (RDBAL, Rx_Ring_Base);
      Write (RDBAH, 0);
      Write (RDLEN, Rx_Count * Descriptor_Size);
      Write (RDH, 0);
      Write (RDT, Rx_Count - 1);

      Write (TDBAL, Tx_Ring_Base);
      Write (TDBAH, 0);
      Write (TDLEN, Tx_Count * Descriptor_Size);
      Write (TDH, 0);
      Write (TDT, 0);

      State.Rx_Next := 0;
      State.Tx_Tail := 0;
      State.Tx_Clean := 0;
   end Set_Up_Rings;

   -----------
   -- Start --
   -----------

   procedure Start
     (Kind    : Model;
      Success : out Boolean)
   is
      Reset : Boolean := False;
   begin
      State := (Kind => Kind, others => <>);
      Success := False;

      --  Mask every interrupt, reset the card, and wait until it says
      --  that the reset is done, then mask them again, since the reset
      --  may have changed the mask.

      Write (IMC, 16#FFFF_FFFF#);
      Write (CTRL, Read (CTRL) or CTRL_RST);
      for I in 1 .. Reset_Polls loop
         if (Read (CTRL) and CTRL_RST) = 0 then
            Reset := True;
            exit;
         end if;
      end loop;

      Write (IMC, 16#FFFF_FFFF#);
      Clear_Causes;

      if not Reset then
         return;
      end if;

      --  Set the link up, with the speed that the PHY finds, and no flow
      --  control.

      Write (CTRL,
             (Read (CTRL) or CTRL_SLU or CTRL_ASDE)
             and not (CTRL_LRST or CTRL_ILOS or CTRL_VME or CTRL_PHY_RST));
      Write (FCAL, 0);
      Write (FCAH, 0);
      Write (FCT, 0);
      Write (FCTTV, 0);

      for I in Integer_Address range 0 .. 127 loop
         Write (MTA + 4 * I, 0);
      end loop;

      Read_MAC (Kind);
      if State.MAC = 0 then
         return;
      end if;

      Set_Up_Rings;

      Write (RCTL, RCTL_EN or RCTL_BAM or RCTL_SECRC);
      Write (TIPG, TIPG_Copper);
      Write (TCTL, TCTL_EN or TCTL_PSP or TCTL_CT or TCTL_COLD);

      State.Started := True;
      Clear_Causes;
      Write (IMS, Enabled_Causes);
      Success := True;
   end Start;

   -----------
   -- Write --
   -----------

   procedure Write (Register : Integer_Address; Value : Word_32) is
      Target : Word_32
        with Import, Volatile, Address => To_Address (Registers + Register);
   begin
      Target := Value;
   end Write;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Model_State'Write (Stream, State);
   end Write_State;

end E1000.Device;
