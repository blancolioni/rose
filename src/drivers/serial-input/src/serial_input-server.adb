with Ada.Text_IO;

with Rose.Devices.Port_IO;
with Rose.Invocation;
with Rose.Kernel_Command_Line;
with Rose.Keys;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Input_Listener.Client;
with Rose.Interfaces.Devices.Input_Sources.Client;
with Rose.Interfaces.Devices.Interrupt_Handler.Server;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer;

package body Serial_Input.Server is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;
   use type Rose.Words.Word_8;

   package Listener_Client renames
     Rose.Interfaces.Devices.Input_Listener.Client;

   --  COM2's registers, by their offsets in the two port ranges: the
   --  received byte and IIR in Read_Ports_Cap's, from 2F8, and IER and
   --  MCR in Write_Ports_Cap's, from 2F9. The console writes the data
   --  port and reads the line status for serial-console (#904); this
   --  process only reads the data port, and never reads the line status,
   --  since IIR says whether a byte is waiting.

   Data_Offset : constant Rose.Words.Word_8 := 0;
   IIR_Offset  : constant Rose.Words.Word_8 := 2;
   IER_Offset  : constant Rose.Words.Word_8 := 0;
   MCR_Offset  : constant Rose.Words.Word_8 := 3;

   No_Interrupt_Pending : constant Rose.Words.Word_8 := 16#01#;
   --  IIR's bit 0, set when the port has nothing to say. A port that
   --  isn't there reads as FF, which has it set too.

   Received_Data_Interrupt : constant Rose.Words.Word_8 := 16#01#;
   --  IER's bit 0: interrupt when a byte has come. The other interrupts
   --  stay off, so IIR only ever tells of a received byte.

   Modem_Control : constant Rose.Words.Word_8 := 16#0B#;
   --  DTR, RTS and OUT2, which on a PC lets the port's interrupt reach
   --  the interrupt controller

   type Interrupt_Object is
     new Rose.Interfaces.Devices.Interrupt_Handler.Server
       .Interrupt_Handler_Interface
     with null record;

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word);
   --  Read every byte that is waiting, and send what they make as keys

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restorable_Object);
   --  The boot has a command line of its own, and the port was reset
   --  with the machine: read the one, and set the other up again.

   Context        : aliased Rose.Server.Server_Context;
   The_Interrupt  : aliased Interrupt_Object;
   The_Restorable : aliased Restorable_Object;

   Sources  : Rose.Interfaces.Devices.Input_Sources.Client
     .Input_Sources_Client;
   Listener : Listener_Client.Input_Listener_Client;

   Has_Source  : Boolean := False;
   Has_Console : Boolean := False;
   Reading     : Boolean := False;

   Pending_Code  : Rose.Words.Word := 0;
   Pending_Count : Natural := 0;
   --  A UTF-8 sequence's code point so far, and the bytes still to come

   After_Return : Boolean := False;
   --  The last byte was a carriage return, so a line feed now is the
   --  same line end

   function Add_Source return Boolean;
   --  Add a source to input, unless there is one. False if input refused.

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Put_Byte (Byte : Rose.Words.Word_8);
   --  Take one byte of the text that came, and send the key that it
   --  ends, if any

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   procedure Register_IRQ;
   --  Have the kernel send COM2's interrupt to Handle_Interrupt

   procedure Send_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers);
   --  Send Key to input, through a new source if the old one has gone

   procedure Start;
   --  Read the kernel's command line, and read the port if it has
   --  serial-input, or leave it quiet if it hasn't: at the launch, and
   --  at each restore.

   ----------------
   -- Add_Source --
   ----------------

   function Add_Source return Boolean is
   begin
      if not Has_Source then
         declare
            New_Listener : Rose.Interfaces.Devices.Input_Listener
              .Input_Listener_Object'Class := Sources.Add_Source;
         begin
            Listener_Client.Open
              (Listener, New_Listener.Input_Listener_Cap);
            Has_Source := True;
         end;
      end if;
      return True;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         return False;
   end Add_Source;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server (Sources : Rose.Capabilities.Capability) is
   begin
      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap);

      Has_Console := Open_Console;

      Rose.Interfaces.Devices.Interrupt_Handler.Server.Attach
        (Context, The_Interrupt'Access);
      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);

      Rose.Interfaces.Devices.Input_Sources.Client.Open
        (Server.Sources, Sources);

      --  The interrupt is registered on every boot, since a restore may
      --  turn reading on. The port raises it only while IER has it on.

      Register_IRQ;
      Start;
   end Create_Server;

   ----------------------
   -- Handle_Interrupt --
   ----------------------

   overriding procedure Handle_Interrupt
     (Item : in out Interrupt_Object;
      Code : Rose.Words.Word)
   is
      pragma Unreferenced (Item, Code);
   begin

      --  The interrupt has no reply: the kernel sends it, and doesn't
      --  wait. IRQ 3 is edge-triggered, so every byte waiting is read:
      --  the port raises it again only once it has nothing more to say.

      while Reading
        and then (Rose.Devices.Port_IO.Port_In_8
                    (Read_Ports_Cap, IIR_Offset)
                  and No_Interrupt_Pending) = 0
      loop
         Put_Byte
           (Rose.Devices.Port_IO.Port_In_8 (Read_Ports_Cap, Data_Offset));
      end loop;
   end Handle_Interrupt;

   ---------------------------
   -- Interrupt_Handler_Cap --
   ---------------------------

   overriding function Interrupt_Handler_Cap
     (Item : in out Interrupt_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Devices.Interrupt_Handler.Server.Cap_Of
         (Context, Item));

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Console_Writer_Cap,
                   Rose.Interfaces.Streams.Writer.Write_Endpoint);
      --  The console's Writer interface gives its Write cap by binding
      --  (#2206).
   begin
      if Write /= Rose.Capabilities.Null_Capability then
         Rose.Standard_Streams.Set (Standard_Output => Write);
         return True;
      else
         return False;
      end if;
   end Open_Console;

   --------------
   -- Put_Byte --
   --------------

   procedure Put_Byte (Byte : Rose.Words.Word_8) is
      Value : constant Rose.Words.Word := Rose.Words.Word (Byte);
   begin

      --  A byte that goes on a UTF-8 sequence. A sequence that breaks off
      --  is dropped, and the byte that broke it is read afresh.

      if Pending_Count > 0 then
         if Byte in 16#80# .. 16#BF# then
            Pending_Code := Pending_Code * 64 + Value mod 64;
            Pending_Count := Pending_Count - 1;
            if Pending_Count = 0
              and then Pending_Code in 16#80# .. Rose.Keys.Last_Code_Point
            then
               Send_Key (Pending_Code);
            end if;
            return;
         end if;
         Pending_Count := 0;
      end if;

      case Byte is
         when 13 =>
            Send_Key (10);
            After_Return := True;
            return;
         when 10 =>
            if not After_Return then
               Send_Key (10);
            end if;
         when 8 | 127 =>
            Send_Key (8);
         when 9 | 27 | 32 .. 126 =>
            Send_Key (Value);
         when 1 .. 7 | 11 | 12 | 14 .. 26 =>
            Send_Key (Value, Rose.Keys.Control);
         when 16#C2# .. 16#DF# =>
            Pending_Code := Value mod 32;
            Pending_Count := 1;
         when 16#E0# .. 16#EF# =>
            Pending_Code := Value mod 16;
            Pending_Count := 2;
         when 16#F0# .. 16#F4# =>
            Pending_Code := Value mod 8;
            Pending_Count := 3;
         when others =>
            null;
      end case;
      After_Return := False;
   end Put_Byte;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      if Has_Console then
         Ada.Text_IO.Put_Line (Text);
         Ada.Text_IO.Flush;
      end if;
   end Put_Line;

   ------------------
   -- Register_IRQ --
   ------------------

   --  The kernel sends the interrupt to the Handle_Interrupt endpoint
   --  itself. Identifier 0 is the first object attached to the
   --  Interrupt_Handler server, which is The_Interrupt.

   procedure Register_IRQ is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Register_IRQ_Cap);
      Rose.System_Calls.Send_Cap
        (Params,
         Rose.Server.Create_Endpoint
           (Rose.Interfaces.Devices.Interrupt_Handler
             .Handle_Interrupt_Endpoint));
      Rose.System_Calls.Invoke_Capability (Params);
   end Register_IRQ;

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability
   is (Rose.Interfaces.Processes.Restorable.Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Restorable_Object) is
      pragma Unreferenced (Item);
   begin
      Start;
   end Restored;

   --------------
   -- Send_Key --
   --------------

   procedure Send_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set := Rose.Keys.No_Modifiers)
   is
   begin

      --  input keeps its sources through a restore, so the source added
      --  at the launch serves every boot. If input has dropped it, the
      --  key goes through a new one.

      for Attempt in 1 .. 2 loop
         exit when not Add_Source;
         begin
            Listener.On_Event (Rose.Keys.Pack (Key, Modifiers));
            return;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Has_Source := False;
         end;
      end loop;
   end Send_Key;

   -----------
   -- Start --
   -----------

   procedure Start is
   begin
      Reading :=
        Rose.Kernel_Command_Line.Has_Argument
          (Command_Line_Cap, "serial-input");
      Pending_Count := 0;
      After_Return := False;

      if not Reading then
         Rose.Devices.Port_IO.Port_Out_8
           (Write_Ports_Cap, IER_Offset, 0);
         return;
      end if;

      if not Add_Source then
         Reading := False;
         Rose.Devices.Port_IO.Port_Out_8
           (Write_Ports_Cap, IER_Offset, 0);
         Put_Line ("serial-input: input refused a source: not reading COM2");
         return;
      end if;

      --  A byte already waiting raises the interrupt as soon as IER lets
      --  it, so none is lost to the start.

      Rose.Devices.Port_IO.Port_Out_8
        (Write_Ports_Cap, MCR_Offset, Modem_Control);
      Rose.Devices.Port_IO.Port_Out_8
        (Write_Ports_Cap, IER_Offset, Received_Data_Interrupt);
      Put_Line ("serial-input: reading COM2");
   end Start;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Serial_Input.Server;
