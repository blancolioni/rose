with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Capabilities;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Objects;
with Rose.Interfaces.Storage.Block_Array;
with Rose.Interfaces.Storage.Block_Device_Events.Client;
with Rose.Interfaces.Storage.Block_Devices.Client;
with Rose.Interfaces.Storage.Removable_Block_Array.Client;
with Rose.Interfaces.Streams.Writer;

package body Block_Probe.Server is

   use System.Storage_Elements;
   use type Rose.Words.Word_32;
   use type Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
   use type Rose.Interfaces.Storage.Block_Array.Block_Size_Type;

   package Array_Client renames
     Rose.Interfaces.Storage.Removable_Block_Array.Client;

   --  block_probe registers with usb-storage, which signals it when a
   --  stick comes or goes: usb-storage never calls it. It takes the
   --  events when the signal comes, and tests each stick that comes
   --  there and then.

   type Held_Array is
      record
         Used   : Boolean := False;
         Number : Rose.Words.Word_32 := 0;
      end record;

   Max_Held : constant := 4;
   type Held_Index is range 1 .. Max_Held;

   type Held_Arrays is array (Held_Index) of Held_Array;
   type Client_Array is
     array (Held_Index) of Array_Client.Removable_Block_Array_Client;

   Held    : Held_Arrays;
   Clients : Client_Array;

   Events      : Rose.Interfaces.Storage.Block_Device_Events.Client
     .Block_Device_Events_Client;
   Context     : aliased Rose.Server.Server_Context;
   Has_Console : Boolean := False;

   Events_Bit : constant := 8;
   --  usb-storage has events to take

   Buffer : Storage_Array (1 .. Pattern_Bytes) := (others => 0)
     with Alignment => 4096;
   --  A call lends at most 64 KiB, the pages that the buffer touches:
   --  aligned, 64 KiB is 16 pages, and not one more. Write_Blocks lends
   --  Buffer itself.

   Invoke_Buffer : Storage_Array (1 .. Pattern_Bytes) := (others => 0)
     with Alignment => 4096;
   --  Read_Blocks lends the invoke buffer, and copies it to Buffer: the
   --  run-time system's has room for only 4 KiB.

   function First_Pattern (K : Storage_Offset) return Storage_Element
   is (Storage_Element ((K * 31 + 7) mod 251));
   --  Byte K of the pattern that the test script writes

   function Second_Pattern (K : Storage_Offset) return Storage_Element
   is (Storage_Element ((K * 13 + 101) mod 253));
   --  Byte K of the pattern that block_probe writes

   procedure Forget (Number : Rose.Words.Word_32);
   --  The stick Number has gone: check that a call through its block
   --  array fails, and forget it

   function Image (Value : Rose.Words.Word_64) return String;
   --  Value without a leading space

   procedure On_Events;
   --  Take usb-storage's events: test each stick that has come, and
   --  forget each that has gone

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Probe (Number : Rose.Words.Word_32);
   --  Take the block array of stick Number, and test it

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
      Signal : Rose.Capabilities.Capability;
   begin
      Has_Console := Open_Console;
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Length);

      Signal := Rose.System_Calls.Create_Signal_Cap (Events_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Events_Bit, On_Events'Access);

      declare
         Devices : Rose.Interfaces.Storage.Block_Devices.Client
           .Block_Devices_Client;
      begin
         Rose.Interfaces.Storage.Block_Devices.Client.Open
           (Devices, Block_Devices_Cap);
         declare
            Registration : Rose.Interfaces.Storage.Block_Device_Events
              .Block_Device_Events_Object'Class :=
                Devices.Register (Signal);
         begin
            Rose.Interfaces.Storage.Block_Device_Events.Client.Open
              (Events, Registration.Block_Device_Events_Cap);
         end;
         Put_Line ("block_probe: registered with Block_Devices: ok");
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("block_probe: could not register with Block_Devices");
   end Create_Server;

   ------------
   -- Forget --
   ------------

   procedure Forget (Number : Rose.Words.Word_32) is
      Where : constant String :=
                "block_probe: block array "
                & Image (Rose.Words.Word_64 (Number));
   begin
      for I in Held'Range loop
         if Held (I).Used and then Held (I).Number = Number then
            declare
               Count : Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
               Size  : Rose.Interfaces.Storage.Block_Array.Block_Size_Type;
            begin
               Clients (I).Get_Parameters (Count, Size);
               Put_Line (Where & ": gone, but a call through it still works");
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Put_Line (Where & ": gone: a call through it fails: ok");
            end;
            Array_Client.Close (Clients (I));
            Held (I) := (others => <>);
         end if;
      end loop;
   end Forget;

   -----------
   -- Image --
   -----------

   function Image (Value : Rose.Words.Word_64) return String is
      S : constant String := Rose.Words.Word_64'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   ---------------
   -- On_Events --
   ---------------

   procedure On_Events is
      use Rose.Interfaces.Storage.Block_Device_Events;
      Kind   : Natural;
      Number : Rose.Words.Word_32;
   begin
      loop
         Events.Next_Event (Kind, Number);
         exit when Kind = No_Event;
         if Kind = Added then
            Probe (Number);
         elsif Kind = Gone then
            Forget (Number);
         end if;
      end loop;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("block_probe: a call to usb-storage failed");
   end On_Events;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
      use type Rose.Capabilities.Capability;
      Write : constant Rose.Capabilities.Capability :=
                Rose.System_Calls.Bound_Cap
                  (Console_Writer_Cap,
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

   -----------
   -- Probe --
   -----------

   procedure Probe (Number : Rose.Words.Word_32) is
      Where : constant String :=
                "block_probe: block array "
                & Image (Rose.Words.Word_64 (Number));
      Slot  : Held_Index'Base := 0;
      Count : Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
      Size  : Rose.Interfaces.Storage.Block_Array.Block_Size_Type;
      Bad   : Storage_Offset := 0;

      function First_Bad
        (Pattern : not null access
           function (K : Storage_Offset) return Storage_Element)
         return Storage_Offset;
      --  The first byte of Buffer that isn't Pattern's, from 1, or 0 if
      --  every one is

      procedure Not_The_Test_Stick;
      --  Say so, and delete the caps to the stick's block array, without
      --  releasing it, which would eject it: block_probe neither writes
      --  to it nor checks it when it goes.

      ---------------
      -- First_Bad --
      ---------------

      function First_Bad
        (Pattern : not null access
           function (K : Storage_Offset) return Storage_Element)
         return Storage_Offset
      is
      begin
         for K in Buffer'Range loop
            if Buffer (K) /= Pattern (K - 1) then
               return K;
            end if;
         end loop;
         return 0;
      end First_Bad;

      ------------------------
      -- Not_The_Test_Stick --
      ------------------------

      procedure Not_The_Test_Stick is
      begin
         Put_Line (Where & ": not the test stick");
         Array_Client.Forget (Clients (Slot));
         Held (Slot) := (others => <>);
      end Not_The_Test_Stick;

   begin
      for I in Held'Range loop
         if not Held (I).Used then
            Slot := I;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Put_Line (Where & ": no room for it");
         return;
      end if;

      declare
         Item : Rose.Interfaces.Storage.Removable_Block_Array
           .Removable_Block_Array_Object'Class :=
             Events.Get_Block_Array (Number);
      begin
         Array_Client.Open (Clients (Slot), Item.Removable_Block_Array_Cap);
      end;
      Held (Slot) := (Used => True, Number => Number);

      Clients (Slot).Get_Parameters (Count, Size);
      Put_Line (Where & ": " & Image (Rose.Words.Word_64 (Count))
                & " blocks of " & Image (Rose.Words.Word_64 (Size))
                & " bytes: ok");

      if Size /= 512
        or else Count < Write_Block + Pattern_Bytes / 512
      then
         Not_The_Test_Stick;
         return;
      end if;

      --  The test script's pattern, in one call of 64 KiB: one SCSI
      --  READ (10), which usb-storage reads in 32 bulk transfers. A stick
      --  without it is another test's, such as media's FAT stick
      --  (#2035), which block_probe never writes to.

      Buffer := (others => 0);
      Clients (Slot).Read_Blocks (Read_Block, Pattern_Bytes / 512, Buffer);
      Bad := First_Bad (First_Pattern'Access);
      if Bad = 0 then
         Put_Line (Where & ": read the test pattern: ok");
      else
         Not_The_Test_Stick;
         return;
      end if;

      --  A read past the last block fails.

      begin
         Clients (Slot).Read_Blocks (Count - 1, 2, Buffer);
         Put_Line (Where & ": a read past its end worked");
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Put_Line (Where & ": a read past its end fails: ok");
      end;

      --  The second pattern, written, flushed and read back, which the
      --  test script finds in the image once QEMU has stopped.

      for K in Buffer'Range loop
         Buffer (K) := Second_Pattern (K - 1);
      end loop;
      Clients (Slot).Write_Blocks (Write_Block, Pattern_Bytes / 512, Buffer);
      Clients (Slot).Flush;
      Buffer := (others => 0);
      Clients (Slot).Read_Blocks (Write_Block, Pattern_Bytes / 512, Buffer);
      Bad := First_Bad (Second_Pattern'Access);
      if Bad = 0 then
         Put_Line (Where & ": wrote, flushed and read back 64 KiB: ok");
      else
         Put_Line (Where & ": what it wrote is wrong at byte "
                   & Image (Rose.Words.Word_64 (Bad - 1)));
      end if;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line (Where & ": a call failed");
   end Probe;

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
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

end Block_Probe.Server;
