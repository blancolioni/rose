with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Invocation;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Pci_Device.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Streams.Writer;

package body Mmio_Probe.Server is

   use Rose.Words;

   Window_Address : constant := 16#E000_0000#;
   --  Where the BAR's pages are mapped: the start of the device window.

   Command_Memory_Space : constant Word_32 := 16#0002#;
   --  The command register's bit that makes the device answer in memory
   --  space. The driver sets it, not init (#1776).

   Expected_Revision : constant Word_32 := 16#10#;
   --  The low byte of HcRevision on an OHCI 1.0 controller

   function Hex (Value : Word_32) return String;
   --  Value in hexadecimal, as 16#...#

   function Map_Registers return Boolean;
   --  Map the BAR's pages at Window_Address, and return True, or False if
   --  the call fails

   function Open_Console
     (Cap : Rose.Capabilities.Capability)
      return Boolean;
   --  Make the console that Cap writes to standard output, or return
   --  False if Cap gives none.

   procedure Put_Line (Text : String);
   --  Write Text and a new line, and flush it

   ---------
   -- Hex --
   ---------

   function Hex (Value : Word_32) return String is
      Digits_Of : constant String := "0123456789ABCDEF";
      Result    : String (1 .. 8);
      V         : Word_32 := Value;
      First     : Positive := Result'Last;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digits_Of (Natural (V mod 16) + 1);
         V := V / 16;
         if Result (I) /= '0' then
            First := I;
         end if;
      end loop;
      return "16#" & Result (First .. Result'Last) & "#";
   end Hex;

   -------------------
   -- Map_Registers --
   -------------------

   function Map_Registers return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Memory_Cap);
      Rose.System_Calls.Send_Word (Params, Word'(Window_Address));
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error);
   end Map_Registers;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console
     (Cap : Rose.Capabilities.Capability)
      return Boolean
   is
      use type Rose.Capabilities.Capability;
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Cap,
                   Rose.Interfaces.Streams.Writer.Write_Endpoint);
      --  The console's Writer interface gives its Write cap
      --  by binding (#2206).
   begin
      if Write /= Rose.Capabilities.Null_Capability then
         Rose.Standard_Streams.Set (Standard_Output => Write);
         return True;
      else
         return False;
      end if;
   end Open_Console;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      Ada.Text_IO.Put_Line (Text);
      Ada.Text_IO.Flush;
   end Put_Line;

   -----------
   -- Start --
   -----------

   procedure Start is
      use System.Storage_Elements;
      PCI   : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;
      Is_IO : Boolean;
      Base  : Word_32;
      Size  : Word_32;
   begin
      if not Open_Console (Console_Writer_Cap) then
         return;
      end if;

      --  Without a controller, init refuses both requests, and the call
      --  to the empty slot fails (#1983).

      begin
         Rose.Interfaces.Devices.Pci_Device.Client.Open (PCI, PCI_Device_Cap);
         PCI.Get_Bar (0, Is_IO, Base, Size);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Put_Line ("mmio_probe: no OHCI controller");
            return;
      end;

      Put_Line ("mmio_probe: OHCI registers at " & Hex (Base)
                & ", " & Hex (Size) & " bytes");

      if Is_IO or else not Map_Registers then
         Put_Line ("mmio_probe test: map the memory BAR: FAIL");
         return;
      end if;

      PCI.Set_Command (Command_Memory_Space);

      declare
         Revision : Word_32
           with Import, Volatile,
                Address => To_Address
                  (Integer_Address (Window_Address)
                   + Integer_Address (Base mod 4096));
         Value    : constant Word_32 := Revision;
      begin
         Put_Line ("mmio_probe: HcRevision is " & Hex (Value));
         Put_Line ("mmio_probe test: HcRevision through pci-memory: "
                   & (if Value mod 256 = Expected_Revision
                     then "ok" else "FAIL"));
      end;
   end Start;

end Mmio_Probe.Server;
