with Ada.Streams;
with Ada.Text_IO;
with System.Storage_Elements;

with Rose.Invocation;
with Rose.Server;
with Rose.Standard_Streams;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Devices.Usb_Device.Client;
with Rose.Interfaces.Devices.Usb_Offers.Client;
with Rose.Interfaces.Devices.Usb_Registry.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Storage.Block_Array;
with Rose.Interfaces.Storage.Block_Device_Events.Client;
with Rose.Interfaces.Storage.Block_Device_Events.Server;
with Rose.Interfaces.Storage.Block_Devices.Server;
with Rose.Interfaces.Storage.Removable_Block_Array.Client;
with Rose.Interfaces.Storage.Removable_Block_Array.Server;
with Rose.Interfaces.Streams.Writer;

package body USB_Storage.Server is

   use Ada.Streams;
   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word;
   use type Rose.Words.Word_32;
   use type Rose.Interfaces.Storage.Block_Array.Block_Address_Type;

   package Device_Client renames Rose.Interfaces.Devices.Usb_Device.Client;
   package Offers_Client renames Rose.Interfaces.Devices.Usb_Offers.Client;
   package Array_Server renames
     Rose.Interfaces.Storage.Removable_Block_Array.Server;
   package Events_Server renames
     Rose.Interfaces.Storage.Block_Device_Events.Server;
   package Devices_Server renames Rose.Interfaces.Storage.Block_Devices.Server;

   subtype Block_Address is
     Rose.Interfaces.Storage.Block_Array.Block_Address_Type;
   subtype Block_Size_Type is
     Rose.Interfaces.Storage.Block_Array.Block_Size_Type;

   --  usb-storage registers a handler with usb for the bulk-only SCSI
   --  interface (class 8, subclass 6, protocol 50 hex) once it has
   --  published Block_Devices, and takes its offers when their signal
   --  comes: usb never calls a class process (#2012). It sets each stick
   --  up with the bulk-only transport and SCSI commands to its first LUN,
   --  and then serves it as a Removable_Block_Array, an object attached
   --  for the stick, whose caps the generated server rescinds when it is
   --  detached (ADR 0070, section 4). It tells the processes registered
   --  with Block_Devices of each array that comes and goes by a signal,
   --  and they take the events; it never calls them.

   Transport_Error : exception;
   --  A command that the stick couldn't carry out, or that went wrong in
   --  the bulk-only transport, which has been reset. A call that meets it
   --  fails.

   Max_Transfer : constant Stream_Element_Offset :=
                    Rose.Interfaces.Devices.Usb_Device.Max_Transfer;
   --  The most bytes of one bulk transfer, the size of the chunks of a
   --  command's data

   Max_Command_Bytes : constant := 65536;
   --  The most bytes that one READ (10) or WRITE (10) moves

   Data : Stream_Element_Array (1 .. Max_Command_Bytes) := (others => 0);
   --  The data of the command being run, here rather than on the stack

   Invoke_Buffer : System.Storage_Elements.Storage_Array (1 .. 4096) :=
                     (others => 0)
     with Alignment => 4096;
   --  The buffer that a bulk transfer's call lends usb-uhci, of up to
   --  Max_Transfer bytes, even without a console, which would give the
   --  run-time system's

   type Direction_Type is (No_Stage, Data_In, Data_Out);
   --  The command's data stage

   Max_Sticks : constant := 8;
   type Stick_Count is range 0 .. Max_Sticks;
   subtype Stick_Index is Stick_Count range 1 .. Max_Sticks;

   type Stick_State is
      record
         Used             : Boolean := False;
         Fresh            : Boolean := False;
         --  Taken, and not yet set up
         Handler          : Positive := 1;
         Key              : Rose.Words.Word_32 := 0;
         --  The handler that took it, and the key it was offered with
         Vendor           : Natural := 0;
         Product          : Natural := 0;
         Interface_Number : Natural := 0;
         Bulk_In          : Natural := 0;
         Bulk_Out         : Natural := 0;
         --  The addresses of its bulk endpoints
         Served           : Boolean := False;
         --  Its block array is attached, as device Number
         Number           : Rose.Words.Word_32 := 0;
         Block_Count      : Block_Address := 0;
         Block_Bytes      : Natural := 0;
         Read_Only        : Boolean := False;
         --  The medium is write-protected
      end record;

   type Stick_Array is array (Stick_Index) of Stick_State;

   type Known_Stick is
      record
         Used        : Boolean := False;
         Vendor      : Natural := 0;
         Product     : Natural := 0;
         Block_Count : Block_Address := 0;
         Block_Bytes : Natural := 0;
         Read_Only   : Boolean := False;
      end record;

   type Known_Array is array (Stick_Index) of Known_Stick;

   Returning : Known_Array;
   --  The sticks served at the checkpoint that haven't been served again
   --  since the restore. One that is, the same size, is served as a new
   --  block array without a word on the console: the user saw it come
   --  before (#2056).
   type Client_Array is
     array (Stick_Index) of Device_Client.Usb_Device_Client;

   type Array_Object is limited new
     Array_Server.Removable_Block_Array_Interface with
      record
         Index : Stick_Count := 0;
      end record;
   --  The block array of the stick in Sticks (Index), attached while it
   --  is served

   overriding function Removable_Block_Array_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability;

   overriding function Block_Array_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability;

   overriding function Resource_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Get_Parameters
     (Item        : in out Array_Object;
      Block_Count : out Block_Address;
      Block_Size  : out Block_Size_Type);

   overriding procedure Read_Blocks
     (Item   : in out Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Blocks : out System.Storage_Elements.Storage_Array);

   overriding procedure Write_Blocks
     (Item   : in out Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Blocks : System.Storage_Elements.Storage_Array);

   overriding procedure Flush (Item : in out Array_Object);
   --  SYNCHRONIZE CACHE. A stick that refuses it has no cache to write,
   --  and the flush succeeds.

   overriding procedure Release (Item : in out Array_Object);
   --  The holder ejects the stick: forget it, which tells every
   --  registered process that it has gone, and give its interface up.
   --  The generated server then detaches the array, which rescinds its
   --  caps.

   type Array_Objects is array (Stick_Index) of aliased Array_Object;

   Max_Events : constant := 32;

   type Event_Record is
      record
         Kind   : Natural := 0;
         Number : Rose.Words.Word_32 := 0;
      end record;

   type Event_Array is array (1 .. Max_Events) of Event_Record;

   type Event_Queue is
      record
         Events : Event_Array;
         First  : Positive := 1;
         Count  : Natural := 0;
      end record;
   --  A registration's events that it hasn't taken, oldest first

   Max_Registrations : constant := 4;
   type Registration_Count is range 0 .. Max_Registrations;
   subtype Registration_Index is
     Registration_Count range 1 .. Max_Registrations;

   type Events_Object is
     new Events_Server.Block_Device_Events_Interface with
      record
         Index : Registration_Count := 0;
      end record;

   overriding function Block_Device_Events_Cap
     (Item : in out Events_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Next_Event
     (Item   : in out Events_Object;
      Kind   : out Natural;
      Number : out Rose.Words.Word_32);

   overriding function Get_Block_Array
     (Item   : in out Events_Object;
      Number : Rose.Words.Word_32)
      return Rose.Interfaces.Storage.Removable_Block_Array
        .Removable_Block_Array_Object'Class;

   type Devices_Object is
     new Devices_Server.Block_Devices_Interface with null record;

   overriding function Block_Devices_Cap
     (Item : in out Devices_Object)
      return Rose.Capabilities.Capability;

   overriding function Register
     (Item   : in out Devices_Object;
      Signal : Rose.Capabilities.Capability)
      return Rose.Interfaces.Storage.Block_Device_Events
        .Block_Device_Events_Object'Class;

   type Registration_Array is
     array (Registration_Index) of aliased Events_Object;
   type Queue_Array is array (Registration_Index) of Event_Queue;
   type Signal_Array is
     array (Registration_Index) of Rose.Capabilities.Capability;

   type Restorable_Object is limited new
     Rose.Interfaces.Processes.Restorable.Server.Restorable_Interface
     with null record;

   overriding function Restorable_Cap
     (Item : in out Restorable_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Restored (Item : in out Restorable_Object);
   --  Every stick has been reset, and usb tells of each as gone and then
   --  offered again: rescind every block array now, so that no holder
   --  reads a stick that may have been changed meanwhile through it
   --  (ADR 0070, section 5), and take usb's events.

   Max_Handlers : constant := 2;
   type Handler_Array is
     array (1 .. Max_Handlers) of Offers_Client.Usb_Offers_Client;

   Context        : aliased Rose.Server.Server_Context;
   The_Restorable : aliased Restorable_Object;
   The_Devices    : aliased Devices_Object;

   Sticks  : Stick_Array;
   Clients : Client_Array;
   Arrays  : Array_Objects;

   Registrations      : Registration_Array;
   Queues             : Queue_Array;
   Signals            : Signal_Array :=
                          (others => Rose.Capabilities.Null_Capability);
   Registration_Total : Registration_Count := 0;

   Handlers      : Handler_Array;
   Handler_Total : Natural := 0;
   Extra_Handler : Boolean := False;
   --  The handlers registered with usb, and whether the second has been

   Registry : Rose.Interfaces.Devices.Usb_Registry.Client
     .Usb_Registry_Client;

   Next_Number : Rose.Words.Word_32 := 0;
   --  The last device number given out, which a restore keeps, so that
   --  no number is used twice
   Next_Tag    : Rose.Words.Word_32 := 0;
   --  The last command block wrapper's tag

   Restored_Count : Natural := 0;
   --  The block arrays that the last restore rescinded, for the console

   Registered  : Boolean := False;
   Has_Console : Boolean := False;
   Tracing     : Boolean := False;
   --  self-tests is on the kernel's command line: register a second
   --  handler with an offer pending, for scripts/test-boot

   Work_Bit   : constant := 8;
   Offers_Bit : constant := 9;
   --  Registering and setting up sticks; usb has events for a handler

   Work_Signal   : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;
   Offers_Signal : Rose.Capabilities.Capability :=
                     Rose.Capabilities.Null_Capability;

   No_Data : constant Stream_Element_Array (1 .. 0) := (others => 0);

   procedure Accept_Offer
     (Handler  : Positive;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural);
   --  Take the interface Key that Handler was offered, if it is a
   --  bulk-only SCSI interface and there is room, and raise the work
   --  signal to set it up, or decline it

   function Check_Request
     (Item   : Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Length : System.Storage_Elements.Storage_Count)
      return Stick_Index;
   --  The stick of Item, if it is served, and Count blocks from Start are
   --  in it and fit in Length bytes. Raise Constraint_Error, which fails
   --  the call, if not.

   procedure Clear_Halt
     (Index    : Stick_Index;
      Endpoint : Natural);
   --  CLEAR_FEATURE (ENDPOINT_HALT) of a bulk endpoint that stalled. If
   --  that fails too, reset the transport and raise Transport_Error.

   procedure Command_Failed
     (Index : Stick_Index;
      What  : String)
     with No_Return;
   --  The stick refused the command What: ask why with REQUEST SENSE, say
   --  so on the console, and raise Transport_Error

   procedure Forget
     (Index          : Stick_Index;
      Detach_Array   : Boolean;
      Release_Device : Boolean);
   --  Forget the stick in Index. If its block array is served, tell every
   --  registration that it has gone, and with Detach_Array detach it,
   --  which rescinds its caps. Release_Device: give its interface up as
   --  well, which hasn't gone.

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural;
      Is_In         : Boolean)
      return Natural;
   --  The address of the first bulk endpoint of interface Number, first
   --  alternate setting, in the direction Is_In says, in the bytes of a
   --  configuration, or 0 if there is none

   function Get_32
     (Bytes : Stream_Element_Array;
      First : Stream_Element_Offset)
      return Rose.Words.Word_32;
   --  The big-endian number in Bytes (First .. First + 3), as SCSI has
   --  them

   function Has_Argument (Name : String) return Boolean;
   --  Whether the kernel's command line has the word Name

   function Hex (Value : Natural; Width : Positive) return String;
   --  Value in hexadecimal, in Width digits

   function Image (Value : Rose.Words.Word_64) return String;
   --  Value without a leading space

   function Is_Status
     (Bytes : Stream_Element_Array;
      Tag   : Rose.Words.Word_32)
      return Boolean;
   --  Whether Bytes are a command status wrapper for the command whose
   --  tag is Tag

   function Name (Index : Stick_Index) return String;
   --  "stick VVVV:PPPP", for the console

   procedure On_Offers;
   --  Take each handler's events from usb: offers and removals

   procedure On_Work;
   --  Register the handler, the first time, and set up the sticks taken
   --  since the last time

   function Open_Console return Boolean;
   --  Make the console standard output. False if there is no console.

   procedure Push
     (Index  : Registration_Index;
      Kind   : Natural;
      Number : Rose.Words.Word_32);
   --  Add an event to the queue of registration Index, and signal it. A
   --  Gone for an Added that it hasn't taken takes the Added away
   --  instead, since the device has come and gone unseen.

   procedure Put_Line (Text : String);
   --  Write Text and a new line to the console, and flush it

   procedure Queue_Event
     (Kind   : Natural;
      Number : Rose.Words.Word_32);
   --  Push an event to every registration

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability);
   --  Invoke the signal cap Signal, which never waits

   procedure Register_Handler (Protocol : Natural);
   --  Register a handler with usb for class 8 and subclass 6 (SCSI) and
   --  Protocol, with Offers_Signal

   procedure Request_Sense
     (Index     : Stick_Index;
      Sense_Key : out Natural;
      Code      : out Natural);
   --  REQUEST SENSE: why the last command failed, as its sense key and
   --  its additional sense code and qualifier, or 0 and 0 if the stick
   --  doesn't say

   procedure Reset_Recovery (Index : Stick_Index);
   --  The bulk-only transport's reset recovery: a Bulk-Only Mass Storage
   --  Reset, then CLEAR_FEATURE (ENDPOINT_HALT) of both bulk endpoints.
   --  A failure is left to the next command to meet.

   procedure Run_Command
     (Index     : Stick_Index;
      Command   : Stream_Element_Array;
      Direction : Direction_Type;
      Length    : Stream_Element_Offset;
      Received  : out Stream_Element_Offset;
      Passed    : out Boolean);
   --  Send the SCSI command Command to LUN 0 of the stick in Index with
   --  the bulk-only transport, moving Data (1 .. Length) in Direction in
   --  chunks of Max_Transfer bytes, and take its status. Received is the
   --  bytes that came in or went out, and Passed whether the command
   --  passed. A stall in the data stage ends it, and the status says
   --  what happened. Raise Transport_Error, once the transport has been
   --  reset, if the status doesn't come or makes no sense.

   procedure Set_Up (Index : Stick_Index);
   --  Find the bulk endpoints of the stick in Index, send it INQUIRY,
   --  wait for it to be ready, and read its capacity and whether it is
   --  write-protected. Then attach its block array, and tell the
   --  registrations of it. Give it up if any of it fails.

   function Wait_Ready (Index : Stick_Index) return Boolean;
   --  Send TEST UNIT READY until the stick is ready, as it may not be
   --  just after a reset, up to 20 times. False if it never is.

   ------------------
   -- Accept_Offer --
   ------------------

   procedure Accept_Offer
     (Handler  : Positive;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural)
   is
   begin

      --  With self-tests, register a second handler while this offer is
      --  waiting to be taken: usb answers at once, since it never waits
      --  on a class process (#2012). It matches what the first takes
      --  first, so it is offered nothing.

      if Tracing and then not Extra_Handler then
         Extra_Handler := True;
         Register_Handler (Rose.Interfaces.Devices.Usb_Registry.Any);
         Put_Line ("usb-storage: registered another handler with an offer "
                   & "pending: ok");
      end if;

      if Class /= 8 or else Subclass /= 6 or else Protocol /= 16#50# then
         Handlers (Handler).Decline (Key);
         return;
      end if;

      for I in Sticks'Range loop
         if not Sticks (I).Used then
            declare
               Device : Rose.Interfaces.Devices.Usb_Device
                 .Usb_Device_Object'Class :=
                   Handlers (Handler).Get_Device (Key);
            begin
               Device_Client.Open (Clients (I), Device.Usb_Device_Cap);
            end;

            begin
               Handlers (Handler).Take (Key);
            exception
               when Rose.Interfaces.Objects.Invocation_Error =>
                  Device_Client.Close (Clients (I));
                  raise;
            end;

            Sticks (I) := (Used    => True,
                           Fresh   => True,
                           Handler => Handler,
                           Key     => Key,
                           Vendor  => Vendor,
                           Product => Product,
                           others  => <>);
            Raise_Signal (Work_Signal);
            return;
         end if;
      end loop;

      Handlers (Handler).Decline (Key);
      Put_Line ("usb-storage: no room for another stick: declined "
                & Hex (Vendor, 4) & ":" & Hex (Product, 4));
   end Accept_Offer;

   ---------------------
   -- Block_Array_Cap --
   ---------------------

   overriding function Block_Array_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability
   is (Array_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Storage.Removable_Block_Array
          .Block_Array_Interface));

   -----------------------------
   -- Block_Device_Events_Cap --
   -----------------------------

   overriding function Block_Device_Events_Cap
     (Item : in out Events_Object)
      return Rose.Capabilities.Capability
   is (Events_Server.Cap_Of (Context, Item));

   -----------------------
   -- Block_Devices_Cap --
   -----------------------

   overriding function Block_Devices_Cap
     (Item : in out Devices_Object)
      return Rose.Capabilities.Capability
   is (Devices_Server.Cap_Of (Context, Item));

   -------------------
   -- Check_Request --
   -------------------

   function Check_Request
     (Item   : Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Length : System.Storage_Elements.Storage_Count)
      return Stick_Index
   is
      use type System.Storage_Elements.Storage_Count;
   begin
      if Item.Index not in Stick_Index
        or else not Sticks (Item.Index).Served
      then
         raise Constraint_Error with "usb-storage: the stick has gone";
      end if;

      declare
         Stick : Stick_State renames Sticks (Item.Index);
      begin
         if Start > Stick.Block_Count
           or else Block_Address (Count) > Stick.Block_Count - Start
         then
            raise Constraint_Error with "usb-storage: past the last block";
         end if;

         if System.Storage_Elements.Storage_Count (Count)
           > Length / System.Storage_Elements.Storage_Count
                        (Stick.Block_Bytes)
         then
            raise Constraint_Error with "usb-storage: the buffer is short";
         end if;
      end;

      return Item.Index;
   end Check_Request;

   ----------------
   -- Clear_Halt --
   ----------------

   procedure Clear_Halt
     (Index    : Stick_Index;
      Endpoint : Natural)
   is
   begin
      Clients (Index).Control_Out (16#02#, 1, 0, Endpoint, No_Data);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Reset_Recovery (Index);
         raise Transport_Error with "usb-storage: an endpoint stays halted";
   end Clear_Halt;

   --------------------
   -- Command_Failed --
   --------------------

   procedure Command_Failed
     (Index : Stick_Index;
      What  : String)
   is
      Sense_Key : Natural := 0;
      Code      : Natural := 0;
   begin
      begin
         Request_Sense (Index, Sense_Key, Code);
      exception
         when Transport_Error | Rose.Interfaces.Objects.Invocation_Error =>
            null;
      end;

      Put_Line ("usb-storage: " & Name (Index) & ": " & What
                & " failed: sense key " & Hex (Sense_Key, 1)
                & ", code " & Hex (Code, 4));
      raise Transport_Error with "usb-storage: " & What & " failed";
   end Command_Failed;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server is
   begin
      Has_Console := Open_Console;
      Rose.System_Calls.Use_Buffer
        (Invoke_Buffer'Address, Invoke_Buffer'Length);
      Tracing := Has_Argument ("self-tests");

      for I in Arrays'Range loop
         Arrays (I).Index := I;
      end loop;

      Work_Signal := Rose.System_Calls.Create_Signal_Cap (Work_Bit);
      Offers_Signal := Rose.System_Calls.Create_Signal_Cap (Offers_Bit);
      Rose.Server.Set_Signal_Handler (Context, Work_Bit, On_Work'Access);
      Rose.Server.Set_Signal_Handler
        (Context, Offers_Bit, On_Offers'Access);

      Rose.Interfaces.Processes.Restorable.Server.Attach
        (Context, The_Restorable'Access);
      Devices_Server.Publish (Context, The_Devices'Access);

      Rose.Interfaces.Devices.Usb_Registry.Client.Open
        (Registry, USB_Registry_Cap);

      --  The handler is registered when the work signal comes, once the
      --  install has taken the published interface, so that usb's lines
      --  on the console come after the install's.

      Raise_Signal (Work_Signal);
   end Create_Server;

   -------------------
   -- Find_Endpoint --
   -------------------

   function Find_Endpoint
     (Configuration : Stream_Element_Array;
      Number        : Natural;
      Is_In         : Boolean)
      return Natural
   is
      Interface_Type : constant := 4;
      Endpoint_Type  : constant := 5;
      Bulk           : constant := 2;
      P              : Stream_Element_Offset := Configuration'First;
      In_Ours        : Boolean := False;
   begin
      while P + 3 <= Configuration'Last loop
         declare
            Length  : constant Stream_Element := Configuration (P);
            Kind_Of : constant Stream_Element := Configuration (P + 1);
         begin
            exit when Length < 4;

            if Kind_Of = Interface_Type then
               In_Ours := Natural (Configuration (P + 2)) = Number
                 and then Configuration (P + 3) = 0;
            elsif Kind_Of = Endpoint_Type and then In_Ours
              and then Configuration (P + 3) mod 4 = Bulk
              and then (Configuration (P + 2) >= 128) = Is_In
            then
               return Natural (Configuration (P + 2));
            end if;

            P := P + Stream_Element_Offset (Length);
         end;
      end loop;

      return 0;
   end Find_Endpoint;

   -----------
   -- Flush --
   -----------

   overriding procedure Flush (Item : in out Array_Object) is
      Index    : constant Stick_Index :=
                   Check_Request (Item, 0, 0, 0);
      Received : Stream_Element_Offset;
      Passed   : Boolean;
      Command  : constant Stream_Element_Array (1 .. 10) :=
                   (16#35#, others => 0);
      --  SYNCHRONIZE CACHE (10), of every block
   begin
      Run_Command (Index, Command, No_Stage, 0, Received, Passed);

      --  A stick that refuses it says that it has no cache to write,
      --  which leaves nothing to flush.

      if not Passed then
         declare
            Sense_Key : Natural;
            Code      : Natural;
         begin
            Request_Sense (Index, Sense_Key, Code);
         end;
      end if;
   end Flush;

   ------------
   -- Forget --
   ------------

   procedure Forget
     (Index          : Stick_Index;
      Detach_Array   : Boolean;
      Release_Device : Boolean)
   is
      Stick : Stick_State renames Sticks (Index);
   begin
      if Stick.Served then
         if Detach_Array then
            Array_Server.Detach (Context, Arrays (Index)'Access);
         end if;
         Queue_Event
           (Rose.Interfaces.Storage.Block_Device_Events.Gone, Stick.Number);
      end if;

      if Release_Device then
         begin
            Clients (Index).Release;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               null;
         end;
      end if;

      Device_Client.Close (Clients (Index));
      Stick := (others => <>);
   end Forget;

   ------------
   -- Get_32 --
   ------------

   function Get_32
     (Bytes : Stream_Element_Array;
      First : Stream_Element_Offset)
      return Rose.Words.Word_32
   is
      Result : Rose.Words.Word_32 := 0;
   begin
      for I in First .. First + 3 loop
         Result := Result * 256 + Rose.Words.Word_32 (Bytes (I));
      end loop;
      return Result;
   end Get_32;

   ---------------------
   -- Get_Block_Array --
   ---------------------

   overriding function Get_Block_Array
     (Item   : in out Events_Object;
      Number : Rose.Words.Word_32)
      return Rose.Interfaces.Storage.Removable_Block_Array
        .Removable_Block_Array_Object'Class
   is
      pragma Unreferenced (Item);
   begin
      for I in Sticks'Range loop
         if Sticks (I).Served and then Sticks (I).Number = Number then
            return Rose.Interfaces.Storage.Removable_Block_Array.Client
              .From_Cap (Array_Server.Cap_Of (Context, Arrays (I)));
         end if;
      end loop;

      raise Constraint_Error with "usb-storage: no such block array";
   end Get_Block_Array;

   --------------------
   -- Get_Parameters --
   --------------------

   overriding procedure Get_Parameters
     (Item        : in out Array_Object;
      Block_Count : out Block_Address;
      Block_Size  : out Block_Size_Type)
   is
      Index : constant Stick_Index := Check_Request (Item, 0, 0, 0);
   begin
      Block_Count := Sticks (Index).Block_Count;
      Block_Size := Block_Size_Type (Sticks (Index).Block_Bytes);
   end Get_Parameters;

   ------------------
   -- Has_Argument --
   ------------------

   function Has_Argument (Name : String) return Boolean is
      use System.Storage_Elements;

      Header_Size : constant := 8;
      --  A tag starts with its type and its size, each four bytes. The
      --  command line's text follows, ending with a zero byte.

      Tag    : Storage_Array (1 .. 512) := (others => 0);
      Params : aliased Rose.Invocation.Invocation_Record;
      Size   : Storage_Count;
      Start  : Storage_Offset;
   begin
      Rose.System_Calls.Initialize_Send (Params, Command_Line_Cap);
      Rose.System_Calls.Send_Buffer
        (Params, Tag'Length, Tag'Address, Writable => True);
      Rose.System_Calls.Receive_Words (Params, 1);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Words)
        or else Params.Data (0) <= Header_Size
      then
         return False;
      end if;

      Size :=
        Storage_Count'Min (Tag'Length, Storage_Count (Params.Data (0)));

      Start := Tag'First + Header_Size;
      while Start <= Size loop
         declare
            Finish : Storage_Offset := Start;
         begin
            while Finish <= Size
              and then Tag (Finish) /= 0
              and then Tag (Finish) /= Character'Pos (' ')
            loop
               Finish := Finish + 1;
            end loop;

            if Natural (Finish - Start) = Name'Length then
               declare
                  Same : Boolean := True;
               begin
                  for I in Name'Range loop
                     if Tag (Start + Storage_Offset (I - Name'First))
                       /= Character'Pos (Name (I))
                     then
                        Same := False;
                     end if;
                  end loop;
                  if Same then
                     return True;
                  end if;
               end;
            end if;

            exit when Finish > Size or else Tag (Finish) = 0;
            Start := Finish + 1;
         end;
      end loop;

      return False;
   end Has_Argument;

   ---------
   -- Hex --
   ---------

   function Hex (Value : Natural; Width : Positive) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. Width);
      V         : Natural := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digits_Of (V mod 16 + 1);
         V := V / 16;
      end loop;
      return Result;
   end Hex;

   -----------
   -- Image --
   -----------

   function Image (Value : Rose.Words.Word_64) return String is
      S : constant String := Rose.Words.Word_64'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   ---------------
   -- Is_Status --
   ---------------

   function Is_Status
     (Bytes : Stream_Element_Array;
      Tag   : Rose.Words.Word_32)
      return Boolean
   is
      First : constant Stream_Element_Offset := Bytes'First;
      T     : Rose.Words.Word_32 := Tag;
   begin
      if Bytes'Length /= 13
        or else Bytes (First .. First + 3) /= (16#55#, 16#53#, 16#42#, 16#53#)
      then
         return False;
      end if;

      --  The tag is little-endian, as the wrapper's numbers are.

      for I in First + 4 .. First + 7 loop
         if Bytes (I) /= Stream_Element (T mod 256) then
            return False;
         end if;
         T := T / 256;
      end loop;

      return True;
   end Is_Status;

   ----------
   -- Name --
   ----------

   function Name (Index : Stick_Index) return String is
   begin
      return "stick " & Hex (Sticks (Index).Vendor, 4)
        & ":" & Hex (Sticks (Index).Product, 4);
   end Name;

   ----------------
   -- Next_Event --
   ----------------

   overriding procedure Next_Event
     (Item   : in out Events_Object;
      Kind   : out Natural;
      Number : out Rose.Words.Word_32)
   is
      Queue : Event_Queue renames Queues (Item.Index);
   begin
      if Queue.Count = 0 then
         Kind := Rose.Interfaces.Storage.Block_Device_Events.No_Event;
         Number := 0;
      else
         Kind := Queue.Events (Queue.First).Kind;
         Number := Queue.Events (Queue.First).Number;
         Queue.First := Queue.First mod Max_Events + 1;
         Queue.Count := Queue.Count - 1;
      end if;
   end Next_Event;

   ---------------
   -- On_Offers --
   ---------------

   procedure On_Offers is
      use Rose.Interfaces.Devices.Usb_Offers;
      Kind     : Natural;
      Key      : Rose.Words.Word_32;
      Class    : Natural;
      Subclass : Natural;
      Protocol : Natural;
      Vendor   : Natural;
      Product  : Natural;
   begin
      for H in 1 .. Handler_Total loop
         begin
            loop
               Handlers (H).Next_Event
                 (Kind, Key, Class, Subclass, Protocol, Vendor, Product);
               exit when Kind = No_Event;
               if Kind = Offered then
                  begin
                     Accept_Offer
                       (H, Key, Class, Subclass, Protocol, Vendor, Product);
                  exception
                     when Rose.Interfaces.Objects.Invocation_Error =>

                        --  It went while it was on offer: its removal
                        --  comes next, and finds nothing to forget.

                        null;
                  end;
               elsif Kind = Gone then
                  for I in Sticks'Range loop
                     if Sticks (I).Used and then Sticks (I).Handler = H
                       and then Sticks (I).Key = Key
                     then
                        Put_Line ("usb-storage: " & Name (I) & ": gone"
                                  & (if Sticks (I).Served
                                    then ": block array "
                                    & Image (Rose.Words.Word_64
                                      (Sticks (I).Number))
                                    & " rescinded"
                                    else ""));
                        Forget
                          (I, Detach_Array => True, Release_Device => False);
                     end if;
                  end loop;
               end if;
            end loop;
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Put_Line ("usb-storage: a call to usb failed");
         end;
      end loop;
   end On_Offers;

   -------------
   -- On_Work --
   -------------

   procedure On_Work is
   begin
      if not Registered then
         Registered := True;
         Register_Handler (16#50#);
      end if;

      if Restored_Count > 0 then
         if Tracing then
            Put_Line ("usb-storage: restored: block arrays rescinded: "
                      & Image (Rose.Words.Word_64 (Restored_Count)));
         end if;
         Restored_Count := 0;
      end if;

      for I in Sticks'Range loop
         if Sticks (I).Used and then Sticks (I).Fresh then
            Sticks (I).Fresh := False;
            Set_Up (I);
         end if;
      end loop;
   end On_Work;

   ------------------
   -- Open_Console --
   ------------------

   function Open_Console return Boolean is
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

   ----------
   -- Push --
   ----------

   procedure Push
     (Index  : Registration_Index;
      Kind   : Natural;
      Number : Rose.Words.Word_32)
   is
      use Rose.Interfaces.Storage.Block_Device_Events;
      Queue : Event_Queue renames Queues (Index);

      function Slot (Offset : Natural) return Positive
      is ((Queue.First - 1 + Offset) mod Max_Events + 1);
      --  The slot of the event Offset after the oldest

   begin
      if Kind = Gone then
         for K in 0 .. Queue.Count - 1 loop
            if Queue.Events (Slot (K)).Kind = Added
              and then Queue.Events (Slot (K)).Number = Number
            then
               for J in K .. Queue.Count - 2 loop
                  Queue.Events (Slot (J)) := Queue.Events (Slot (J + 1));
               end loop;
               Queue.Count := Queue.Count - 1;
               return;
            end if;
         end loop;
      end if;

      if Queue.Count = Max_Events then
         Put_Line ("usb-storage: registration "
                   & Image (Rose.Words.Word_64 (Index))
                   & " has too many events to take: one is lost");
         return;
      end if;

      Queue.Events (Slot (Queue.Count)) := (Kind, Number);
      Queue.Count := Queue.Count + 1;
      Raise_Signal (Signals (Index));
   end Push;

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

   -----------------
   -- Queue_Event --
   -----------------

   procedure Queue_Event
     (Kind   : Natural;
      Number : Rose.Words.Word_32)
   is
   begin
      for I in 1 .. Registration_Total loop
         Push (I, Kind, Number);
      end loop;
   end Queue_Event;

   ------------------
   -- Raise_Signal --
   ------------------

   procedure Raise_Signal (Signal : Rose.Capabilities.Capability) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Signal /= Rose.Capabilities.Null_Capability then
         Rose.System_Calls.Initialize_Send (Params, Signal);
         Rose.System_Calls.Invoke_Capability (Params);
      end if;
   end Raise_Signal;

   -----------------
   -- Read_Blocks --
   -----------------

   overriding procedure Read_Blocks
     (Item   : in out Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Blocks : out System.Storage_Elements.Storage_Array)
   is
      use System.Storage_Elements;
      Index    : constant Stick_Index :=
                   Check_Request (Item, Start, Count, Blocks'Length);
      Size     : constant Natural := Sticks (Index).Block_Bytes;
      Per      : constant Natural := Max_Command_Bytes / Size;
      Done     : Natural := 0;
      Next     : Storage_Offset := Blocks'First;
      Received : Stream_Element_Offset;
      Passed   : Boolean;
   begin
      while Done < Count loop
         declare
            N       : constant Natural := Natural'Min (Per, Count - Done);
            Bytes   : constant Stream_Element_Offset :=
                        Stream_Element_Offset (N * Size);
            Address : constant Rose.Words.Word_32 :=
                        Rose.Words.Word_32 (Start + Block_Address (Done));
            Command : constant Stream_Element_Array (1 .. 10) :=
                        (16#28#, 0,
                         Stream_Element (Address / 2 ** 24),
                         Stream_Element (Address / 2 ** 16 mod 256),
                         Stream_Element (Address / 2 ** 8 mod 256),
                         Stream_Element (Address mod 256),
                         0,
                         Stream_Element (N / 256),
                         Stream_Element (N mod 256),
                         0);
            --  READ (10)
         begin
            Run_Command (Index, Command, Data_In, Bytes, Received, Passed);
            if not Passed or else Received /= Bytes then
               Command_Failed (Index, "READ (10)");
            end if;

            for I in 1 .. Bytes loop
               Blocks (Next + Storage_Offset (I - 1)) :=
                 Storage_Element (Data (I));
            end loop;

            Next := Next + Storage_Offset (Bytes);
            Done := Done + N;
         end;
      end loop;
   end Read_Blocks;

   --------------
   -- Register --
   --------------

   overriding function Register
     (Item   : in out Devices_Object;
      Signal : Rose.Capabilities.Capability)
      return Rose.Interfaces.Storage.Block_Device_Events
        .Block_Device_Events_Object'Class
   is
      pragma Unreferenced (Item);
      Index : Registration_Index;
   begin
      if Registration_Total = Max_Registrations then
         raise Constraint_Error with "usb-storage: too many registrations";
      end if;

      Registration_Total := Registration_Total + 1;
      Index := Registration_Total;
      Signals (Index) := Signal;
      Registrations (Index).Index := Index;
      Events_Server.Attach (Context, Registrations (Index)'Access);

      --  Pushing the sticks there already only signals: the process that
      --  registers is waiting for this call, and takes them once it has
      --  returned.

      for I in Sticks'Range loop
         if Sticks (I).Served then
            Push (Index, Rose.Interfaces.Storage.Block_Device_Events.Added,
                  Sticks (I).Number);
         end if;
      end loop;

      Put_Line ("usb-storage: registration "
                & Image (Rose.Words.Word_64 (Index)) & " added");

      return Rose.Interfaces.Storage.Block_Device_Events.Client.From_Cap
        (Events_Server.Cap_Of (Context, Registrations (Index)));
   end Register;

   ----------------------
   -- Register_Handler --
   ----------------------

   procedure Register_Handler (Protocol : Natural) is
   begin
      if Handler_Total = Max_Handlers then
         return;
      end if;

      declare
         Offers : Rose.Interfaces.Devices.Usb_Offers.Usb_Offers_Object'Class
           := Registry.Add_Class_Handler (Offers_Signal, 8, 6, Protocol);
      begin
         Handler_Total := Handler_Total + 1;
         Offers_Client.Open
           (Handlers (Handler_Total), Offers.Usb_Offers_Cap);
      end;
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         Put_Line ("usb-storage: usb refused the handler");
   end Register_Handler;

   -------------
   -- Release --
   -------------

   overriding procedure Release (Item : in out Array_Object) is
   begin
      if Item.Index in Stick_Index and then Sticks (Item.Index).Served then
         Put_Line ("usb-storage: " & Name (Item.Index)
                   & ": ejected: block array "
                   & Image (Rose.Words.Word_64 (Sticks (Item.Index).Number))
                   & " released");
         Forget (Item.Index, Detach_Array => False, Release_Device => True);
      end if;
   end Release;

   -------------------------------
   -- Removable_Block_Array_Cap --
   -------------------------------

   overriding function Removable_Block_Array_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability
   is (Array_Server.Cap_Of (Context, Item));

   -------------------
   -- Request_Sense --
   -------------------

   procedure Request_Sense
     (Index     : Stick_Index;
      Sense_Key : out Natural;
      Code      : out Natural)
   is
      Command  : constant Stream_Element_Array (1 .. 6) :=
                   (16#03#, 0, 0, 0, 18, 0);
      Received : Stream_Element_Offset;
      Passed   : Boolean;
   begin
      Run_Command (Index, Command, Data_In, 18, Received, Passed);
      if Passed and then Received >= 14 then
         Sense_Key := Natural (Data (3) and 16#0F#);
         Code := Natural (Data (13)) * 256 + Natural (Data (14));
      else
         Sense_Key := 0;
         Code := 0;
      end if;
   end Request_Sense;

   --------------------
   -- Reset_Recovery --
   --------------------

   procedure Reset_Recovery (Index : Stick_Index) is
      Stick : Stick_State renames Sticks (Index);
   begin
      Clients (Index).Control_Out
        (16#21#, 16#FF#, 0, Stick.Interface_Number, No_Data);
      Clients (Index).Control_Out (16#02#, 1, 0, Stick.Bulk_In, No_Data);
      Clients (Index).Control_Out (16#02#, 1, 0, Stick.Bulk_Out, No_Data);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Reset_Recovery;

   ------------------
   -- Resource_Cap --
   ------------------

   overriding function Resource_Cap
     (Item : in out Array_Object)
      return Rose.Capabilities.Capability
   is (Array_Server.Cap_Of
         (Context, Item,
          Rose.Interfaces.Storage.Removable_Block_Array.Resource_Interface));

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

      --  The sticks have been reset, and may have been changed while
      --  the machine was off: a holder of a block array must not read
      --  another stick's blocks through it (ADR 0070, section 5). usb
      --  says that each has gone, and offers them again, each to be
      --  served as a new block array, with a new number.
      --
      --  The console hears only of sticks that weren't there at the
      --  checkpoint (#2056); usb-uhci says which have gone. With
      --  self-tests, what was rescinded and served again is said, for
      --  test-boot.

      Returning := (others => <>);
      for I in Sticks'Range loop
         if Sticks (I).Used then
            if Sticks (I).Served then
               Restored_Count := Restored_Count + 1;
               Returning (I) := (Used        => True,
                                 Vendor      => Sticks (I).Vendor,
                                 Product     => Sticks (I).Product,
                                 Block_Count => Sticks (I).Block_Count,
                                 Block_Bytes => Sticks (I).Block_Bytes,
                                 Read_Only   => Sticks (I).Read_Only);
            end if;
            Forget (I, Detach_Array => True, Release_Device => False);
         end if;
      end loop;

      --  usb's signal may have been raised before the checkpoint and not
      --  received, and the work signal says what was rescinded.

      Raise_Signal (Offers_Signal);
      Raise_Signal (Work_Signal);
   end Restored;

   -----------------
   -- Run_Command --
   -----------------

   procedure Run_Command
     (Index     : Stick_Index;
      Command   : Stream_Element_Array;
      Direction : Direction_Type;
      Length    : Stream_Element_Offset;
      Received  : out Stream_Element_Offset;
      Passed    : out Boolean)
   is
      Stick       : Stick_State renames Sticks (Index);
      Client      : Device_Client.Usb_Device_Client renames Clients (Index);
      Wrapper     : Stream_Element_Array (1 .. 31) := (others => 0);
      Status      : Stream_Element_Array (1 .. 13) := (others => 0);
      Status_Last : Stream_Element_Offset := 0;
      Has_Status  : Boolean := False;
      Tag         : Rose.Words.Word_32;

      procedure Put_32
        (Offset : Stream_Element_Offset;
         Value  : Rose.Words.Word_32);
      --  Put Value in Wrapper (Offset .. Offset + 3), little-endian

      ------------
      -- Put_32 --
      ------------

      procedure Put_32
        (Offset : Stream_Element_Offset;
         Value  : Rose.Words.Word_32)
      is
         V : Rose.Words.Word_32 := Value;
      begin
         for I in Offset .. Offset + 3 loop
            Wrapper (I) := Stream_Element (V mod 256);
            V := V / 256;
         end loop;
      end Put_32;

   begin
      Received := 0;
      Passed := False;
      Next_Tag := Next_Tag + 1;
      Tag := Next_Tag;

      --  The command block wrapper: "USBC", the tag, the bytes of the
      --  data stage, its direction, LUN 0, and the command.

      Wrapper (1 .. 4) := (16#55#, 16#53#, 16#42#, 16#43#);
      Put_32 (5, Tag);
      Put_32 (9, Rose.Words.Word_32 (Length));
      Wrapper (13) := (if Direction = Data_In then 16#80# else 0);
      Wrapper (15) := Stream_Element (Command'Length);
      Wrapper (16 .. 15 + Command'Length) := Command;

      begin
         Client.Bulk_Write (Stick.Bulk_Out, Wrapper);
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Reset_Recovery (Index);
            raise Transport_Error with "usb-storage: the command was refused";
      end;

      --  The data stage, in chunks of a bulk transfer each. A stick that
      --  stalls ends it, and its status says why.

      case Direction is
         when No_Stage =>
            null;

         when Data_In =>
            while Received < Length loop
               declare
                  Want  : constant Stream_Element_Offset :=
                            Stream_Element_Offset'Min
                              (Max_Transfer, Length - Received);
                  First : constant Stream_Element_Offset :=
                            Data'First + Received;
                  Last  : Stream_Element_Offset;
               begin
                  Client.Bulk_Read
                    (Stick.Bulk_In, Data (First .. First + Want - 1), Last);

                  --  A stick that has less to send than was asked for
                  --  may send its status instead of more data.

                  if Last - First + 1 = 13 and then Want > 13
                    and then Is_Status (Data (First .. Last), Tag)
                  then
                     Status := Data (First .. Last);
                     Status_Last := Status'Last;
                     Has_Status := True;
                     exit;
                  end if;

                  Received := Received + (Last - First + 1);
                  exit when Last - First + 1 < Want;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     Clear_Halt (Index, Stick.Bulk_In);
                     exit;
               end;
            end loop;

         when Data_Out =>
            while Received < Length loop
               declare
                  Want  : constant Stream_Element_Offset :=
                            Stream_Element_Offset'Min
                              (Max_Transfer, Length - Received);
                  First : constant Stream_Element_Offset :=
                            Data'First + Received;
               begin
                  Client.Bulk_Write
                    (Stick.Bulk_Out, Data (First .. First + Want - 1));
                  Received := Received + Want;
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     Clear_Halt (Index, Stick.Bulk_Out);
                     exit;
               end;
            end loop;
      end case;

      --  The command status wrapper. A stall here is cleared, and the
      --  status read again, once.

      if not Has_Status then
         begin
            Client.Bulk_Read (Stick.Bulk_In, Status, Status_Last);
         exception
            when Rose.Interfaces.Objects.Invocation_Error =>
               Clear_Halt (Index, Stick.Bulk_In);
               begin
                  Client.Bulk_Read (Stick.Bulk_In, Status, Status_Last);
               exception
                  when Rose.Interfaces.Objects.Invocation_Error =>
                     Reset_Recovery (Index);
                     raise Transport_Error
                       with "usb-storage: no status came";
               end;
         end;
      end if;

      --  A status that isn't the command's, or a phase error (2), means
      --  that the stick and usb-storage no longer agree where they are.

      if Status_Last /= Status'Last
        or else not Is_Status (Status, Tag)
        or else Status (13) > 1
      then
         Reset_Recovery (Index);
         raise Transport_Error with "usb-storage: a bad status";
      end if;

      Passed := Status (13) = 0;
   end Run_Command;

   ------------
   -- Set_Up --
   ------------

   procedure Set_Up (Index : Stick_Index) is
      Stick         : Stick_State renames Sticks (Index);
      Client        : Device_Client.Usb_Device_Client renames
                        Clients (Index);
      Configuration : Stream_Element_Array (1 .. 256);
      Last          : Stream_Element_Offset;
      Received      : Stream_Element_Offset;
      Passed        : Boolean;

      procedure Refuse (Why : String);
      --  Say why the stick isn't served, and give it up

      function Text (First, Last : Stream_Element_Offset) return String;
      --  Data (First .. Last) as characters, without trailing spaces

      ------------
      -- Refuse --
      ------------

      procedure Refuse (Why : String) is
      begin
         Put_Line ("usb-storage: " & Name (Index) & ": " & Why
                   & ": released");
         Forget (Index, Detach_Array => True, Release_Device => True);
      end Refuse;

      ----------
      -- Text --
      ----------

      function Text (First, Last : Stream_Element_Offset) return String is
         Result : String (1 .. Natural (Last - First + 1));
         Length : Natural := 0;
      begin
         for I in First .. Last loop
            Result (Natural (I - First + 1)) :=
              (if Data (I) in 32 .. 126
               then Character'Val (Data (I))
               else ' ');
            if Result (Natural (I - First + 1)) /= ' ' then
               Length := Natural (I - First + 1);
            end if;
         end loop;
         return Result (1 .. Length);
      end Text;

   begin
      Stick.Interface_Number := Client.Interface_Number;
      Client.Configuration (Configuration, Last);
      Stick.Bulk_In :=
        Find_Endpoint
          (Configuration (1 .. Last), Stick.Interface_Number, True);
      Stick.Bulk_Out :=
        Find_Endpoint
          (Configuration (1 .. Last), Stick.Interface_Number, False);
      if Stick.Bulk_In = 0 or else Stick.Bulk_Out = 0 then
         Refuse ("no bulk endpoints");
         return;
      end if;

      --  INQUIRY, for 36 bytes: the kind of device, and its vendor and
      --  product. Only a direct-access device (0) has blocks to serve.

      Run_Command
        (Index, (16#12#, 0, 0, 0, 36, 0), Data_In, 36, Received, Passed);
      if not Passed or else Received < 32 then
         Refuse ("INQUIRY failed");
         return;
      elsif (Data (1) and 16#1F#) /= 0 then
         Refuse ("device type " & Hex (Natural (Data (1) and 16#1F#), 2)
                 & ", not a direct-access device");
         return;
      end if;

      declare
         Description : constant String := Text (9, 16) & " " & Text (17, 32);
      begin
         if not Wait_Ready (Index) then
            Refuse ("never ready");
            return;
         end if;

         --  READ CAPACITY (10): the last block's address, and the size of
         --  a block. A stick of 2 TB or more says FFFFFFFF, and needs READ
         --  CAPACITY (16), which usb-storage doesn't send.

         Run_Command
           (Index, (16#25#, 0, 0, 0, 0, 0, 0, 0, 0, 0), Data_In, 8,
            Received, Passed);
         if not Passed or else Received < 8 then
            Refuse ("READ CAPACITY (10) failed");
            return;
         end if;

         declare
            Last_Block : constant Rose.Words.Word_32 := Get_32 (Data, 1);
            Size       : constant Rose.Words.Word_32 := Get_32 (Data, 5);
         begin
            if Last_Block = Rose.Words.Word_32'Last then
               Refuse ("2 TB or more, which needs READ CAPACITY (16)");
               return;
            elsif Size = 0 or else Size > Max_Command_Bytes
              or else Max_Command_Bytes mod Size /= 0
            then
               Refuse ("blocks of "
                       & Image (Rose.Words.Word_64 (Size)) & " bytes");
               return;
            end if;

            Stick.Block_Count := Block_Address (Last_Block) + 1;
            Stick.Block_Bytes := Natural (Size);
         end;

         --  MODE SENSE (6) of every page, for the header, whose WP bit
         --  says whether the medium is write-protected. A stick that
         --  refuses it is taken to be writable: a write to it fails if it
         --  isn't.

         begin
            Run_Command
              (Index, (16#1A#, 0, 16#3F#, 0, 192, 0), Data_In, 192,
               Received, Passed);
            Stick.Read_Only :=
              Passed and then Received >= 3
              and then (Data (3) and 16#80#) /= 0;
         exception
            when Transport_Error =>
               Stick.Read_Only := False;
         end;

         Next_Number := Next_Number + 1;
         Stick.Number := Next_Number;
         Array_Server.Attach (Context, Arrays (Index)'Access);
         Stick.Served := True;

         declare
            Again : Boolean := False;
         begin
            for Known of Returning loop
               if Known.Used and then Known.Vendor = Stick.Vendor
                 and then Known.Product = Stick.Product
                 and then Known.Block_Count = Stick.Block_Count
                 and then Known.Block_Bytes = Stick.Block_Bytes
                 and then Known.Read_Only = Stick.Read_Only
               then
                  Known.Used := False;
                  Again := True;
                  exit;
               end if;
            end loop;

            if not Again then
               Put_Line
                 ("usb-storage: " & Name (Index) & ": " & Description
                  & ", " & Image (Rose.Words.Word_64 (Stick.Block_Count))
                  & " blocks of "
                  & Image (Rose.Words.Word_64 (Stick.Block_Bytes))
                  & " bytes"
                  & (if Stick.Read_Only then ", write-protected" else "")
                  & ": block array "
                  & Image (Rose.Words.Word_64 (Stick.Number)) & ": ok");
            elsif Tracing then
               Put_Line
                 ("usb-storage: " & Name (Index)
                  & ": served again after the restore: block array "
                  & Image (Rose.Words.Word_64 (Stick.Number)) & ": ok");
            end if;
         end;

         Queue_Event
           (Rose.Interfaces.Storage.Block_Device_Events.Added, Stick.Number);
      end;
   exception
      when Transport_Error | Rose.Interfaces.Objects.Invocation_Error =>
         Refuse ("could not set it up");
   end Set_Up;

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      Rose.Server.Start_Server (Context);
   end Start_Server;

   ----------------
   -- Wait_Ready --
   ----------------

   function Wait_Ready (Index : Stick_Index) return Boolean is
      Received  : Stream_Element_Offset;
      Passed    : Boolean;
      Sense_Key : Natural;
      Code      : Natural;
   begin
      for Attempt in 1 .. 20 loop
         Run_Command
           (Index, (0, 0, 0, 0, 0, 0), No_Stage, 0, Received, Passed);
         if Passed then
            return True;
         end if;

         --  A stick that has just been reset says so once, as a unit
         --  attention, which REQUEST SENSE clears.

         Request_Sense (Index, Sense_Key, Code);
      end loop;

      return False;
   end Wait_Ready;

   ------------------
   -- Write_Blocks --
   ------------------

   overriding procedure Write_Blocks
     (Item   : in out Array_Object;
      Start  : Block_Address;
      Count  : Natural;
      Blocks : System.Storage_Elements.Storage_Array)
   is
      use System.Storage_Elements;
      Index    : constant Stick_Index :=
                   Check_Request (Item, Start, Count, Blocks'Length);
      Size     : constant Natural := Sticks (Index).Block_Bytes;
      Per      : constant Natural := Max_Command_Bytes / Size;
      Done     : Natural := 0;
      Next     : Storage_Offset := Blocks'First;
      Received : Stream_Element_Offset;
      Passed   : Boolean;
   begin
      if Sticks (Index).Read_Only then
         raise Constraint_Error with "usb-storage: write-protected";
      end if;

      while Done < Count loop
         declare
            N       : constant Natural := Natural'Min (Per, Count - Done);
            Bytes   : constant Stream_Element_Offset :=
                        Stream_Element_Offset (N * Size);
            Address : constant Rose.Words.Word_32 :=
                        Rose.Words.Word_32 (Start + Block_Address (Done));
            Command : constant Stream_Element_Array (1 .. 10) :=
                        (16#2A#, 0,
                         Stream_Element (Address / 2 ** 24),
                         Stream_Element (Address / 2 ** 16 mod 256),
                         Stream_Element (Address / 2 ** 8 mod 256),
                         Stream_Element (Address mod 256),
                         0,
                         Stream_Element (N / 256),
                         Stream_Element (N mod 256),
                         0);
            --  WRITE (10)
         begin
            for I in 1 .. Bytes loop
               Data (I) :=
                 Stream_Element (Blocks (Next + Storage_Offset (I - 1)));
            end loop;

            Run_Command (Index, Command, Data_Out, Bytes, Received, Passed);
            if not Passed or else Received /= Bytes then
               Command_Failed (Index, "WRITE (10)");
            end if;

            Next := Next + Storage_Offset (Bytes);
            Done := Done + N;
         end;
      end loop;
   end Write_Blocks;

end USB_Storage.Server;
