with System.Storage_Elements;

with Rose.Init_Capabilities;
with Rose.Invocation;
with Rose.System_Calls;

with Rose.Interfaces.Devices.Pci_Bus.Client;
with Rose.Interfaces.Storage.Bank.Client;
with Rose.Interfaces.Storage.Store.Client;

package body Init.Grants is

   use Rose.Words;
   use type System.Storage_Elements.Storage_Element;

   Framebuffer_Tag : constant := 8;
   --  The multiboot2 framebuffer information tag

   Tag_Buffer : System.Storage_Elements.Storage_Array (0 .. 31);
   --  Room for the start of the framebuffer tag, up to its type.  It is
   --  not on the stack, which is small in init.

   Max_PCI_Claims : constant := 16;

   type PCI_Claim is
      record
         Location : Word_32;
         Owner    : Owner_Id;
      end record;

   PCI_Claims      : array (1 .. Max_PCI_Claims) of PCI_Claim;
   PCI_Claim_Count : Natural := 0;
   --  The PCI devices given to programs, by their location (bus, slot and
   --  function), which is the same however a driver asks for the device:
   --  by its ids or by its class (#1967).

   function Claim_Device
     (Owner  : Owner_Id;
      Client : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client)
      return Rose.Capabilities.Capability;
   --  Give Owner the device that pci found for Client, and return its
   --  interface cap, unless another owner has it or there is no room: then
   --  the null cap.

   Max_Grants : constant := 96;
   --  The drivers' ports, interrupts and pages, and those of init's
   --  tests. 32 was too few once virtio_net had its card (#295), and a
   --  driver that reads and writes a range of ports has had two since
   --  they were claimed by direction (#2378).

   type Grant_Kind is
     (Port_In_Grant, Port_Out_Grant,
      Interrupt_Grant, Shared_Interrupt_Grant, Page_Grant);
   --  A shared interrupt grant is a PCI device's interrupt line, which
   --  other PCI drivers may have too (#1965). Ports are claimed for
   --  reading and for writing apart, so a port's reader and its writer
   --  can be different processes: the console writes COM2's data port
   --  for serial-console, and serial-input reads it (#2378).

   function Conflicts (Held, Wanted : Grant_Kind) return Boolean
   is (if Held in Interrupt_Grant | Shared_Interrupt_Grant
         and then Wanted in Interrupt_Grant | Shared_Interrupt_Grant
       then Held = Interrupt_Grant or else Wanted = Interrupt_Grant
       else Held = Wanted);
   --  True if another owner's grant of kind Held, of the same things,
   --  stops a grant of kind Wanted.

   function Interrupt_Cap
     (Kind   : Grant_Kind;
      Owner  : Owner_Id;
      Vector : Rose.Words.Word)
      return Rose.Capabilities.Capability;
   --  As Interrupt, recording the grant as Kind.

   type Grant_Record is
      record
         Kind        : Grant_Kind;
         First, Last : Word;
         Owner       : Owner_Id;
      end record;

   Grants      : array (1 .. Max_Grants) of Grant_Record;
   Grant_Count : Natural := 0;

   Last_Owner : Owner_Id := 1000;

   System_Bank_Client : Rose.Interfaces.Storage.Bank.Client.Bank_Client;
   Have_System_Bank   : Boolean := False;
   --  The system bank, once System_Bank has made it

   function Claim
     (Kind        : Grant_Kind;
      Owner       : Owner_Id;
      First, Last : Word)
      return Boolean;
   --  Record that Owner has First .. Last of Kind, and return True, unless
   --  another owner has any of them, or there is no room.

   function Read_Framebuffer_Tag return Boolean;
   --  Read the start of the framebuffer tag into Tag_Buffer, and return
   --  True if it is an RGB framebuffer below 4 GB.  The tag has the
   --  address as 64 bits at 8, the pitch at 16, the width at 20, the
   --  height at 24, the bits per pixel at 28, and the type at 29, which
   --  is 1 for RGB.

   function Get_Word
     (Offset : System.Storage_Elements.Storage_Offset)
      return Word_32;
   --  The little-endian word at Offset in Tag_Buffer

   ----------
   -- Bank --
   ----------

   function Bank
     (Pages   : Rose.Words.Word;
      Regions : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
      use Rose.Interfaces.Storage.Bank.Client;
   begin
      if not Have_System_Bank
        or else Pages = 0
        or else Regions = 0
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Get_Interface_Cap
        (Create_Sub_Bank (System_Bank_Client, Word_64 (Pages), Regions));
   end Bank;

   --------------
   -- Boot_Tag --
   --------------

   function Boot_Tag
     (Tag : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
   begin
      return Init.Calls.Call (Rose.Init_Capabilities.Boot_Tags_Cap, Tag);
   end Boot_Tag;

   -----------
   -- Claim --
   -----------

   function Claim
     (Kind        : Grant_Kind;
      Owner       : Owner_Id;
      First, Last : Word)
      return Boolean
   is
   begin
      if Owner = No_Owner then
         return True;
      end if;

      for Grant of Grants (1 .. Grant_Count) loop
         if Conflicts (Grant.Kind, Kind)
           and then Grant.Owner /= Owner
           and then First <= Grant.Last
           and then Last >= Grant.First
         then
            return False;
         end if;
      end loop;

      --  An owner asking again for what it has, such as a BAR's ports
      --  for each size and direction (#295), needs no second record.

      for Grant of Grants (1 .. Grant_Count) loop
         if Grant.Kind = Kind
           and then Grant.Owner = Owner
           and then Grant.First = First
           and then Grant.Last = Last
         then
            return True;
         end if;
      end loop;

      if Grant_Count = Max_Grants then
         return False;
      end if;

      Grant_Count := Grant_Count + 1;
      Grants (Grant_Count) := (Kind, First, Last, Owner);
      return True;
   end Claim;

   ------------------
   -- Claim_Device --
   ------------------

   function Claim_Device
     (Owner  : Owner_Id;
      Client : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client)
      return Rose.Capabilities.Capability
   is
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;
      Cap      : constant Rose.Capabilities.Capability :=
                   Device_Client.Get_Interface_Cap (Client);
      Location : constant Word_32 := Device_Client.Location (Client);

      function Refuse return Rose.Capabilities.Capability;

      ------------
      -- Refuse --
      ------------

      function Refuse return Rose.Capabilities.Capability is
      begin
         Rose.System_Calls.Delete_Cap (Cap);
         return Rose.Capabilities.Null_Capability;
      end Refuse;

   begin
      if Device_Client.Has_Error then
         return Refuse;
      end if;

      for Item of PCI_Claims (1 .. PCI_Claim_Count) loop
         if Item.Location = Location then
            return (if Item.Owner = Owner then Cap else Refuse);
         end if;
      end loop;

      if PCI_Claim_Count = Max_PCI_Claims then
         return Refuse;
      end if;

      PCI_Claim_Count := PCI_Claim_Count + 1;
      PCI_Claims (PCI_Claim_Count) := (Location, Owner);
      return Cap;
   end Claim_Device;

   -----------------
   -- Device_Page --
   -----------------

   function Device_Page
     (Owner : Owner_Id;
      Page  : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
   begin
      if not Claim (Page_Grant, Owner, Page, Page) then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Init.Calls.Call
        (Rose.Init_Capabilities.Device_Pages_Cap, (1 => Page));
   end Device_Page;

   ------------------
   -- Device_Pages --
   ------------------

   function Device_Pages
     (Owner : Owner_Id;
      First : Rose.Words.Word;
      Count : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
   begin
      if Count = 0
        or else not Claim (Page_Grant, Owner, First, First + Count - 1)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Init.Calls.Call
        (Rose.Init_Capabilities.Device_Identity_Ranges_Cap,
         (First, Count));
   end Device_Pages;

   -----------------
   -- Framebuffer --
   -----------------

   function Framebuffer
     (Owner : Owner_Id)
      return Rose.Capabilities.Capability
   is
      Page_Bytes : constant := 4096;

      Max_Pages  : constant := 4_000;
      --  2560 by 1600 pixels of 32 bits. The range is this big if it can
      --  be, whatever the mode this boot has, so that a restore can take
      --  a bigger one at the same address (#1587). The screen driver maps
      --  only what the mode needs.

   begin
      if not Read_Framebuffer_Tag then
         return Rose.Capabilities.Null_Capability;
      end if;

      declare
         Address : constant Word_64 := Word_64 (Get_Word (8));
         Length  : constant Word_64 :=
                     Address mod Page_Bytes
                     + Word_64 (Get_Word (16)) * Word_64 (Get_Word (24));
         First   : constant Word := Word (Address / Page_Bytes);
         Count   : constant Word_64 :=
                     (Length + Page_Bytes - 1) / Page_Bytes;
         Wide    : constant Word_64 := Word_64'Max (Count, Max_Pages);
      begin
         if Length = Address mod Page_Bytes
           or else Word_64 (First) + Count > 2 ** 32 / Page_Bytes
         then
            return Rose.Capabilities.Null_Capability;
         end if;

         --  The wide range, unless another owner has some of it, or it
         --  passes 4 GB: then only this mode's pages.

         if Word_64 (First) + Wide <= 2 ** 32 / Page_Bytes
           and then Claim (Page_Grant, Owner,
                           First, First + Word (Wide) - 1)
         then
            return Init.Calls.Call
              (Rose.Init_Capabilities.Device_Ranges_Cap,
               (First, Word (Wide)));
         elsif Claim (Page_Grant, Owner, First, First + Word (Count) - 1)
         then
            return Init.Calls.Call
              (Rose.Init_Capabilities.Device_Ranges_Cap,
               (First, Word (Count)));
         else
            return Rose.Capabilities.Null_Capability;
         end if;
      end;
   end Framebuffer;

   --------------
   -- Get_Word --
   --------------

   function Get_Word
     (Offset : System.Storage_Elements.Storage_Offset)
      return Word_32
   is
      use System.Storage_Elements;
      Result : Word_32 := 0;
   begin
      for I in reverse Offset .. Offset + 3 loop
         Result := Result * 256 + Word_32 (Tag_Buffer (I));
      end loop;
      return Result;
   end Get_Word;

   ---------------------
   -- Has_Framebuffer --
   ---------------------

   function Has_Framebuffer return Boolean is
   begin
      return Read_Framebuffer_Tag and then Tag_Buffer (28) = 32;
   end Has_Framebuffer;

   ---------------
   -- Interrupt --
   ---------------

   function Interrupt
     (Owner  : Owner_Id;
      Vector : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is (Interrupt_Cap (Interrupt_Grant, Owner, Vector));

   -------------------
   -- Interrupt_Cap --
   -------------------

   function Interrupt_Cap
     (Kind   : Grant_Kind;
      Owner  : Owner_Id;
      Vector : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
   begin
      if not Claim (Kind, Owner, Vector, Vector) then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Init.Calls.Call
        (Rose.Init_Capabilities.Interrupts_Cap, (1 => Vector));
   end Interrupt_Cap;

   ----------------
   -- Next_Owner --
   ----------------

   function Next_Owner return Owner_Id is
   begin
      Last_Owner := Last_Owner + 1;
      return Last_Owner;
   end Next_Owner;

   -------------------
   -- PCI_Bus_Ports --
   -------------------

   function PCI_Bus_Ports
     (Owner    : Owner_Id;
      Bus      : Rose.Capabilities.Capability;
      Devices  : Init.Calls.Array_Of_Words;
      BAR      : Rose.Words.Word;
      Endpoint : Rose.Words.Word;
      Size     : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
      use type Rose.Capabilities.Capability;
      package Bus_Client renames Rose.Interfaces.Devices.Pci_Bus.Client;
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;
      Bus_Item : Bus_Client.Pci_Bus_Client;
      Device   : Device_Client.Pci_Device_Client;
      Index    : Positive := Devices'First;
      Result   : Rose.Capabilities.Capability :=
                   Rose.Capabilities.Null_Capability;
   begin
      if Bus = Rose.Capabilities.Null_Capability then
         return Rose.Capabilities.Null_Capability;
      end if;

      Bus_Client.Open (Bus_Item, Bus);

      while Index < Devices'Last loop
         Device :=
           Bus_Client.Find_Device
             (Bus_Item, Word_32 (Devices (Index)),
              Word_32 (Devices (Index + 1)), 0);
         if not Bus_Client.Has_Error then
            Result := PCI_Ports (Owner, Device, BAR, Endpoint, Size);
            Device_Client.Close (Device);
            exit;
         end if;
         Index := Index + 2;
      end loop;

      --  Opening the bus client fetched its Find_Device cap.  Bus itself
      --  is init's, and stays.

      Rose.System_Calls.Delete_Cap
        (Bus_Client.Get_Find_Device_Cap (Bus_Item));
      return Result;
   end PCI_Bus_Ports;

   ---------------
   -- PCI_Class --
   ---------------

   function PCI_Class
     (Owner    : Owner_Id;
      Bus      : Rose.Capabilities.Capability;
      Class    : Rose.Words.Word;
      Subclass : Rose.Words.Word;
      Prog_IF  : Rose.Words.Word;
      Index    : Rose.Words.Word;
      Client   : out Rose.Interfaces.Devices.Pci_Device.Client
                       .Pci_Device_Client)
      return Rose.Capabilities.Capability
   is
      package Bus_Client renames Rose.Interfaces.Devices.Pci_Bus.Client;
      Bus_Item : Bus_Client.Pci_Bus_Client;
   begin
      Bus_Client.Open (Bus_Item, Bus);
      Client := Bus_Client.Find_Class
        (Bus_Item, Word_32 (Class), Word_32 (Subclass), Word_32 (Prog_IF),
         Natural (Index));
      if Bus_Client.Has_Error then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Claim_Device (Owner, Client);
   end PCI_Class;

   ----------------
   -- PCI_Device --
   ----------------

   function PCI_Device
     (Owner  : Owner_Id;
      Bus    : Rose.Capabilities.Capability;
      Vendor : Rose.Words.Word;
      Device : Rose.Words.Word;
      Index  : Rose.Words.Word;
      Client : out Rose.Interfaces.Devices.Pci_Device.Client
                     .Pci_Device_Client)
      return Rose.Capabilities.Capability
   is
      package Bus_Client renames Rose.Interfaces.Devices.Pci_Bus.Client;
      Bus_Item : Bus_Client.Pci_Bus_Client;
   begin
      Bus_Client.Open (Bus_Item, Bus);
      Client := Bus_Client.Find_Device
        (Bus_Item, Word_32 (Vendor), Word_32 (Device), Natural (Index));
      if Bus_Client.Has_Error then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Claim_Device (Owner, Client);
   end PCI_Device;

   -------------------
   -- PCI_Interrupt --
   -------------------

   function PCI_Interrupt
     (Owner  : Owner_Id;
      Device : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client)
      return Rose.Capabilities.Capability
   is
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;
      Line : constant Natural := Device_Client.Interrupt_Line (Device);
   begin
      if Device_Client.Has_Error or else Line > 15 then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Interrupt_Cap
        (Shared_Interrupt_Grant, Owner,
         Rose.Init_Capabilities.First_Device_Vector + Rose.Words.Word (Line));
   end PCI_Interrupt;

   ----------------
   -- PCI_Memory --
   ----------------

   function PCI_Memory
     (Owner  : Owner_Id;
      Device : Rose.Interfaces.Devices.Pci_Device.Client.Pci_Device_Client;
      BAR    : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;
      Page_Bytes : constant := 4096;
      Is_IO      : Boolean;
      Base, Span : Rose.Words.Word_32;
   begin
      if BAR > 5 then
         return Rose.Capabilities.Null_Capability;
      end if;

      --  The pci server gives a 64-bit BAR above 4 GB a size of 0, and
      --  fails for the upper half of one, so a BAR it sizes is below
      --  4 GB.

      Device_Client.Get_Bar (Device, Natural (BAR), Is_IO, Base, Span);

      if Device_Client.Has_Error or else Is_IO or else Span = 0
        or else Base = 0 or else Span - 1 > Rose.Words.Word_32'Last - Base
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      declare
         First : constant Word := Word (Base / Page_Bytes);
         Last  : constant Word := Word ((Base + (Span - 1)) / Page_Bytes);
      begin
         if not Claim (Page_Grant, Owner, First, Last) then
            return Rose.Capabilities.Null_Capability;
         end if;

         return Init.Calls.Call
           (Rose.Init_Capabilities.Device_Ranges_Cap,
            (First, Last - First + 1,
             Rose.Init_Capabilities.Device_Range_Uncached));
      end;
   end PCI_Memory;

   ---------------
   -- PCI_Ports --
   ---------------

   function PCI_Ports
     (Owner    : Owner_Id;
      Device   : Rose.Interfaces.Devices.Pci_Device.Client
                   .Pci_Device_Client;
      BAR      : Rose.Words.Word;
      Endpoint : Rose.Words.Word;
      Size     : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
      package Device_Client renames
        Rose.Interfaces.Devices.Pci_Device.Client;
      Is_IO      : Boolean;
      Base, Span : Rose.Words.Word_32;
   begin
      if BAR > 5 then
         return Rose.Capabilities.Null_Capability;
      end if;

      Device_Client.Get_Bar (Device, Natural (BAR), Is_IO, Base, Span);

      if Device_Client.Has_Error or else not Is_IO or else Span = 0
        or else Base > 16#FFFF# or else Span > 16#1_0000# - Base
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Ports
        (Owner, Endpoint, Size, Word (Base), Word (Base + Span - 1));
   end PCI_Ports;

   -----------
   -- Ports --
   -----------

   function Ports
     (Owner    : Owner_Id;
      Endpoint : Rose.Words.Word;
      Size     : Rose.Words.Word;
      First    : Rose.Words.Word;
      Last     : Rose.Words.Word)
      return Rose.Capabilities.Capability
   is
   begin
      if First > Last
        or else not Claim
          ((if Endpoint in Rose.Init_Capabilities.Port_In_Endpoint
                         | Rose.Init_Capabilities.Port_In_Range_Endpoint
            then Port_In_Grant
            else Port_Out_Grant),
           Owner, First, Last)
      then
         return Rose.Capabilities.Null_Capability;
      end if;

      return Init.Calls.Call
        (Rose.Init_Capabilities.Ports_Cap, (Endpoint, Size, First, Last));
   end Ports;

   --------------------------
   -- Read_Framebuffer_Tag --
   --------------------------

   function Read_Framebuffer_Tag return Boolean is
      use type Rose.Capabilities.Capability;
      Reader : constant Rose.Capabilities.Capability :=
                 Boot_Tag (Framebuffer_Tag);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Word := 0;
   begin
      if Reader = Rose.Capabilities.Null_Capability then
         return False;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Reader);
      Rose.System_Calls.Send_Buffer
        (Params, Tag_Buffer'Length, Tag_Buffer'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if not Params.Control.Flags (Rose.Invocation.Error)
        and then Params.Control.Flags (Rose.Invocation.Send_Words)
      then
         Size := Params.Data (0);
      end if;
      Rose.System_Calls.Delete_Cap (Reader);

      return Size >= 30
        and then Tag_Buffer (29) = 1
        and then Get_Word (12) = 0;
   end Read_Framebuffer_Tag;

   -----------------
   -- System_Bank --
   -----------------

   procedure System_Bank
     (Storage : Rose.Capabilities.Capability;
      Bank    : out Rose.Capabilities.Capability;
      Reserve : out Rose.Capabilities.Capability)
   is
      use Rose.Interfaces.Storage.Bank.Client;
      use Rose.Interfaces.Storage.Store.Client;
      use type Rose.Capabilities.Capability;
      Store : Store_Client;
   begin
      Bank := Rose.Capabilities.Null_Capability;
      Reserve := Rose.Capabilities.Null_Capability;

      if Storage = Rose.Capabilities.Null_Capability then
         return;
      end if;

      Open (Store, Storage);
      System_Bank_Client := Create_Sub_Bank (Get_Root_Bank (Store), 0, 0);
      Bank := Get_Interface_Cap (System_Bank_Client);
      Reserve := Get_Reserve_Storage_Cap (System_Bank_Client);
      Have_System_Bank := Bank /= Rose.Capabilities.Null_Capability;
   end System_Bank;

end Init.Grants;
