with Interfaces;
with System.Storage_Elements;

with Rose.Clock;
with Rose.Invocation;
with Rose.Kernel_Command_Line;
with Rose.Objects;
with Rose.Random;
with Rose.Server;
with Rose.System_Calls;
with Rose.Words;

with Rose.Interfaces.Caps.Cap;
with Rose.Interfaces.Caps.Constructor.Server;
with Rose.Interfaces.Entropy.Random.Server;
with Rose.Interfaces.Entropy.Sink.Server;
with Rose.Interfaces.Entropy.Source.Server;
with Rose.Interfaces.Entropy.Timings.Client;
with Rose.Interfaces.Objects;
with Rose.Interfaces.Processes.Restorable.Server;
with Rose.Interfaces.Streams.Writer.Client;
with Rose.Interfaces.Time.Timer.Client;

with Random.Engines;

package body Random.Server is

   use Ada.Streams;
   use Interfaces;
   use System.Storage_Elements;
   use Random.Engines;

   package Random_Server renames Rose.Interfaces.Entropy.Random.Server;
   package Sink_Server renames Rose.Interfaces.Entropy.Sink.Server;
   package Source_Server renames Rose.Interfaces.Entropy.Source.Server;
   package Constructor_Server renames
     Rose.Interfaces.Caps.Constructor.Server;
   package Restorable_Server renames
     Rose.Interfaces.Processes.Restorable.Server;

   --  The engine is the package's, so that a checkpoint holds it with the
   --  process's memory, and a restore brings it back, to be made
   --  unseeded and rekeyed by Restored before any call reaches it.

   The_Engine : Engine;

   --  Entropy.Random, and the restore notice (ADR 0004).

   type Random_Object is
     new Random_Server.Random_Interface
     and Restorable_Server.Restorable_Interface
     with null record;

   overriding function Reader_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability;

   overriding function Random_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability;

   overriding function Restorable_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Read
     (Item   : in out Random_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset);

   overriding function Is_Seeded
     (Item : in out Random_Object)
      return Boolean;

   overriding procedure Notify_Seeded
     (Item : in out Random_Object;
      Cap  : Rose.Capabilities.Capability);

   overriding procedure Restored (Item : in out Random_Object);

   --  Entropy.Sink, which anyone may hold.

   type Sink_Object is
     new Sink_Server.Sink_Interface with null record;

   overriding function Sink_Cap
     (Item : in out Sink_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Add
     (Item : in out Sink_Object;
      Data : Stream_Element_Array);

   --  An Entropy.Source for each feed, which the driver knows by the
   --  object that its cap names.

   type Source_Object is
     new Source_Server.Source_Interface with
      record
         Feed : Feed_Number := Feed_Number'First;
      end record;

   overriding function Sink_Cap
     (Item : in out Source_Object)
      return Rose.Capabilities.Capability;

   overriding function Source_Cap
     (Item : in out Source_Object)
      return Rose.Capabilities.Capability;

   overriding procedure Add
     (Item : in out Source_Object;
      Data : Stream_Element_Array);

   overriding procedure Add_Credited
     (Item : in out Source_Object;
      Data : Stream_Element_Array;
      Bits : Rose.Words.Word);

   --  The Caps.Constructor that makes the sources.

   type Constructor_Object is
     new Constructor_Server.Constructor_Interface with null record;

   overriding function Constructor_Cap
     (Item : in out Constructor_Object)
      return Rose.Capabilities.Capability;

   overriding function Create
     (Item : in out Constructor_Object)
      return Rose.Capabilities.Capability;

   Context         : aliased Rose.Server.Server_Context;
   The_Random      : aliased Random_Object;
   The_Sink        : aliased Sink_Object;
   The_Constructor : aliased Constructor_Object;

   type Source_Array is array (Feed_Number) of aliased Source_Object;

   Sources_Made : Source_Array;
   Feed_Count   : Source_Number := 0;

   Max_Waiting : constant := 32;

   type Waiting_Array is array (1 .. Max_Waiting)
     of Rose.Capabilities.Capability;

   Waiting       : Waiting_Array := (others => 0);
   Waiting_Count : Natural := 0;
   --  The caps given to Notify_Seeded while the generator was unseeded.
   --  A restore keeps them, since the processes that gave them may still
   --  be waiting.

   Timer            : Rose.Interfaces.Time.Timer.Client.Timer_Client;
   Timer_Signal_Bit : constant := 8;
   Timer_Signal     : Rose.Capabilities.Capability :=
                        Rose.Capabilities.Null_Capability;
   Armed            : Boolean := False;
   --  A reseed timer is set. A restore loses it.

   Disk_Feed : constant Feed_Number := Max_Sources;
   --  ata's timings, which the driver takes (ADR 0016, section 4, as
   --  amended by #1875). The sources that Create makes are the others.

   Disk     : Rose.Interfaces.Entropy.Timings.Client.Timings_Client;
   Has_Disk : Boolean := False;
   --  ata's Entropy.Timings, opened. A restored cap to it reaches each
   --  boot's ata (ADR 0080).

   Console     : Rose.Interfaces.Streams.Writer.Client.Writer_Client;
   Has_Console : Boolean := False;
   --  The boot console's Writer.

   Start_Ticks : Unsigned_64 := 0;
   Reported    : Boolean := True;
   --  The tick count when the driver started, or was restored, and
   --  whether it has said how long the first seed took since then.

   Distrust : Boolean := False;
   --  The kernel's command line has distrust-cpu-random: the processor's
   --  generator is mixed in, and not credited.

   Distrust_Word : constant String := "distrust-cpu-random";

   Invocation_Buffer : Storage_Array (1 .. 4096)
     with Alignment => 4096;
   --  For the calls with buffers that the handover makes.

   Format : constant Rose.Words.Word_32 := 1;
   --  The version of this server's part of the state (#1094).

   Taken_Over : Boolean := False;

   Random_Id      : Rose.Objects.Capability_Identifier := 0;
   Restorable_Id  : Rose.Objects.Capability_Identifier := 0;
   Sink_Id        : Rose.Objects.Capability_Identifier := 0;
   Constructor_Id : Rose.Objects.Capability_Identifier := 0;

   type Identifier_Array is array (Feed_Number)
     of Rose.Objects.Capability_Identifier;

   Source_Ids : Identifier_Array := (others => 0);
   --  The identifiers of the old version, which Create_Server attaches
   --  this version's objects with.

   procedure Add_Processor_Input;
   --  Mix 32 bytes from RDSEED, or RDRAND, if the processor has either,
   --  and credit them unless Distrust.

   procedure Arm_Timer;
   --  Set the timer: for the engine's interval while it is seeded, and
   --  for a second while it isn't, so that the disk's timings are taken
   --  each second until the first seed (#1875).

   procedure Check_Seeded (Seeded : Boolean);
   --  If Seeded, the engine has just been seeded: signal the waiting
   --  caps, and start the reseed schedule.

   procedure Open_Caps;
   --  Open ata's Entropy.Timings and the boot console, if init gave
   --  them.

   procedure Put_Line (Text : String);
   --  Write Text to the boot console, if there is one.

   procedure Start_Timing;
   --  The driver has started, or been restored: count the time to the
   --  first seed from now.

   procedure Take_Disk_Timings;
   --  Take ata's timings, and credit them as the disk's feed.

   function Fresh_Input return Storage_Array;
   --  Input that no checkpoint holds: the timestamp counter, the tick
   --  count, and the clock's two readings. None of it is credited.

   function Image (X : Natural) return String;
   --  X, with no leading space.

   procedure On_Timer_Signal;
   --  The timer has expired: take the disk's timings, and reseed if the
   --  engine was seeded.

   procedure Signal (Cap : Rose.Capabilities.Capability);
   --  Invoke Cap, which doesn't wait, and delete it.

   function Ticks return Unsigned_64;
   --  The kernel's tick count since this boot.

   function To_Storage
     (Data : Stream_Element_Array)
      return Storage_Array;

   function Word_Bytes (Value : Unsigned_64) return Storage_Array;

   ---------
   -- Add --
   ---------

   overriding procedure Add
     (Item : in out Sink_Object;
      Data : Stream_Element_Array)
   is
      pragma Unreferenced (Item);
   begin
      Add (The_Engine, 0, To_Storage (Data), Rose.Random.Timestamp);
   end Add;

   ---------
   -- Add --
   ---------

   overriding procedure Add
     (Item : in out Source_Object;
      Data : Stream_Element_Array)
   is
   begin
      Add (The_Engine, Item.Feed, To_Storage (Data), Rose.Random.Timestamp);
   end Add;

   ------------------
   -- Add_Credited --
   ------------------

   overriding procedure Add_Credited
     (Item : in out Source_Object;
      Data : Stream_Element_Array;
      Bits : Rose.Words.Word)
   is
      Seeded : Boolean;
   begin
      Add_Credited
        (Item   => The_Engine,
         Feed   => Item.Feed,
         Data   => To_Storage (Data),
         Bits   => Natural (Rose.Words.Word'Min (Bits, Full_Credit)),
         Stamp  => Rose.Random.Timestamp,
         Ticks  => Ticks,
         Seeded => Seeded);
      Check_Seeded (Seeded);
   end Add_Credited;

   -------------------------
   -- Add_Processor_Input --
   -------------------------

   procedure Add_Processor_Input is
      Use_Seed : constant Boolean := Rose.Random.Has_Seed_Instruction;
      Use_Rand : constant Boolean := Rose.Random.Has_Hardware;
      Data     : Storage_Array (1 .. 32) := (others => 0);
      Got      : Storage_Count := 0;
      Seeded   : Boolean;
   begin
      if not Use_Seed and then not Use_Rand then
         return;
      end if;

      for Word_Index in 1 .. 8 loop
         declare
            Value   : Unsigned_32 := 0;
            Success : Boolean := False;
         begin
            for Attempt in 1 .. 10 loop
               if Use_Seed then
                  Rose.Random.Seed_Word (Value, Success);
               end if;
               if not Success and then Use_Rand then
                  Rose.Random.Hardware_Word (Value, Success);
               end if;
               exit when Success;
            end loop;

            if Success then
               for Byte in 0 .. 3 loop
                  Got := Got + 1;
                  Data (Got) :=
                    Storage_Element
                      (Shift_Right (Value, 8 * Byte) and 16#FF#);
               end loop;
            end if;
         end;
      end loop;

      if Got > 0 then
         Add_Trusted
           (Item   => The_Engine,
            Data   => Data (1 .. Got),
            Bits   => (if Distrust then 0 else Natural (8 * Got)),
            Stamp  => Rose.Random.Timestamp,
            Seeded => Seeded);
         Check_Seeded (Seeded);
      end if;
   end Add_Processor_Input;

   ---------------
   -- Arm_Timer --
   ---------------

   procedure Arm_Timer is
      Delay_Time : constant Natural :=
                     (if Is_Seeded (The_Engine)
                      then Interval (The_Engine)
                      else First_Interval);
      Handle     : Rose.Interfaces.Caps.Cap.Cap_Object'Class :=
                     Timer.Set_Timer
                       (Rose.Words.Word (Delay_Time), Timer_Signal);
   begin

      --  The handle would only cancel the timer, and the driver lets its
      --  timers expire.

      Rose.System_Calls.Delete_Cap (Handle.Cap_Cap);
      Armed := True;
   end Arm_Timer;

   ------------------
   -- Check_Seeded --
   ------------------

   procedure Check_Seeded (Seeded : Boolean) is
   begin
      if Seeded then
         if not Reported then
            Reported := True;
            Put_Line
              ("random: seeded after "
               & Image (Natural (Ticks - Start_Ticks)
                        * (1000 / Ticks_Per_Second))
               & " ms");
         end if;

         for I in 1 .. Waiting_Count loop
            Signal (Waiting (I));
            Waiting (I) := Rose.Capabilities.Null_Capability;
         end loop;
         Waiting_Count := 0;

         if not Armed then
            Arm_Timer;
         end if;
      end if;
   end Check_Seeded;

   ---------------------
   -- Constructor_Cap --
   ---------------------

   overriding function Constructor_Cap
     (Item : in out Constructor_Object)
      return Rose.Capabilities.Capability
   is (Constructor_Server.Cap_Of (Context, Item));

   ------------
   -- Create --
   ------------

   overriding function Create
     (Item : in out Constructor_Object)
      return Rose.Capabilities.Capability
   is
      pragma Unreferenced (Item);
   begin
      if Feed_Count = Disk_Feed - 1 then
         raise Constraint_Error with "random: no room for another source";
      end if;

      Feed_Count := Feed_Count + 1;
      Sources_Made (Feed_Count).Feed := Feed_Count;
      Source_Server.Attach (Context, Sources_Made (Feed_Count)'Access);
      return Source_Server.Cap_Of (Context, Sources_Made (Feed_Count));
   end Create;

   -------------------
   -- Create_Server --
   -------------------

   procedure Create_Server
     (Cap_Set_Service : Rose.Capabilities.Capability;
      Clock           : Rose.Capabilities.Capability;
      Random          : out Rose.Capabilities.Capability;
      Sink            : out Rose.Capabilities.Capability;
      Sources         : out Rose.Capabilities.Capability;
      Control         : out Rose.Capabilities.Capability)
   is
      use type Rose.Capabilities.Capability;
   begin
      Rose.System_Calls.Use_Buffer
        (Invocation_Buffer'Address, Invocation_Buffer'Last);

      --  The command's roles are Cap_Set_Service and Clock_Service: its
      --  other caps are install caps, in the slots that random.driver
      --  puts them in, which an update keeps (#1094).

      Rose.System_Calls.Use_Capabilities
        (Create_Endpoint => Create_Endpoint_Cap,
         Create_Signal   => Create_Signal_Cap);

      if Clock /= Rose.Capabilities.Null_Capability then
         Rose.Clock.Open (Clock);
      end if;

      Rose.Interfaces.Time.Timer.Client.Open (Timer, Timer_Cap);
      Open_Caps;
      Timer_Signal := Rose.System_Calls.Create_Signal_Cap (Timer_Signal_Bit);
      Rose.Server.Set_Signal_Handler
        (Context, Timer_Signal_Bit, On_Timer_Signal'Access);

      if Taken_Over then
         Random_Server.Attach (Context, The_Random'Access, Random_Id);
         Restorable_Server.Attach
           (Context, The_Random'Access, Restorable_Id);
         Sink_Server.Attach (Context, The_Sink'Access, Sink_Id);
         Constructor_Server.Attach
           (Context, The_Constructor'Access, Constructor_Id);
         for Feed in 1 .. Feed_Count loop
            Sources_Made (Feed).Feed := Feed;
            Source_Server.Attach
              (Context, Sources_Made (Feed)'Access, Source_Ids (Feed));
         end loop;
      else
         Random_Server.Publish (Context, The_Random'Access);
         Restorable_Server.Attach (Context, The_Random'Access);
         Sink_Server.Publish (Context, The_Sink'Access);
         Constructor_Server.Publish (Context, The_Constructor'Access);
      end if;

      Rose.Replacement.Attach
        (Context'Access, Write_State'Access, Cap_Set_Service);

      Random := Random_Server.Cap_Of (Context, The_Random);
      Sink := Sink_Server.Cap_Of (Context, The_Sink);
      Sources := Constructor_Server.Cap_Of (Context, The_Constructor);
      Control := Rose.Replacement.Replaceable_Cap;
   end Create_Server;

   -----------------
   -- Fresh_Input --
   -----------------

   function Fresh_Input return Storage_Array is
      Mono : Unsigned_64 := 0;
      Real : Unsigned_64 := 0;
   begin
      if Rose.Clock.Is_Open then
         begin
            Mono := Unsigned_64 (Rose.Clock.Monotonic);
            Real := Unsigned_64 (Rose.Clock.Realtime);
         exception
            when Program_Error =>
               null;
         end;
      end if;

      return Word_Bytes (Rose.Random.Timestamp) & Word_Bytes (Ticks)
        & Word_Bytes (Mono) & Word_Bytes (Real);
   end Fresh_Input;

   -----------
   -- Image --
   -----------

   function Image (X : Natural) return String is
      Text : constant String := Natural'Image (X);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ---------------
   -- Is_Seeded --
   ---------------

   overriding function Is_Seeded
     (Item : in out Random_Object)
      return Boolean
   is
      pragma Unreferenced (Item);
   begin
      return Is_Seeded (The_Engine);
   end Is_Seeded;

   -------------------
   -- Notify_Seeded --
   -------------------

   overriding procedure Notify_Seeded
     (Item : in out Random_Object;
      Cap  : Rose.Capabilities.Capability)
   is
      pragma Unreferenced (Item);
   begin
      if Is_Seeded (The_Engine) then
         Signal (Cap);
      elsif Waiting_Count = Max_Waiting then
         Rose.System_Calls.Delete_Cap (Cap);
         raise Constraint_Error with "random: too many waiting";
      else
         Waiting_Count := Waiting_Count + 1;
         Waiting (Waiting_Count) := Cap;
      end if;
   end Notify_Seeded;

   ---------------------
   -- On_Timer_Signal --
   ---------------------

   procedure On_Timer_Signal is
      Was_Seeded : constant Boolean := Is_Seeded (The_Engine);
   begin
      Armed := False;
      Take_Disk_Timings;
      if Was_Seeded then
         Add (The_Engine, 0, Fresh_Input, Rose.Random.Timestamp);
         Add_Processor_Input;
         Reseed (The_Engine);
      end if;
      if not Armed then
         Arm_Timer;
      end if;
   end On_Timer_Signal;

   ---------------
   -- Open_Caps --
   ---------------

   procedure Open_Caps is
   begin

      --  A cap that init refused is an empty slot, which can't be
      --  opened.

      begin
         Rose.Interfaces.Entropy.Timings.Client.Open (Disk, Timings_Cap);
         Has_Disk := True;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Has_Disk := False;
      end;

      begin
         Rose.Interfaces.Streams.Writer.Client.Open (Console, Console_Cap);
         Has_Console := True;
      exception
         when Rose.Interfaces.Objects.Invocation_Error =>
            Has_Console := False;
      end;
   end Open_Caps;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
      Line : Stream_Element_Array (1 .. Text'Length + 1);
   begin
      if not Has_Console then
         return;
      end if;

      for I in Text'Range loop
         Line (Stream_Element_Offset (I - Text'First + 1)) :=
           Stream_Element (Character'Pos (Text (I)));
      end loop;
      Line (Line'Last) := 10;
      Rose.Interfaces.Streams.Writer.Client.Write (Console, Line);
   exception
      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Put_Line;

   -----------------
   -- Random_Cap --
   -----------------

   overriding function Random_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability
   is (Random_Server.Cap_Of (Context, Item));

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Item   : in out Random_Object;
      Buffer : out Stream_Element_Array;
      Last   : out Stream_Element_Offset)
   is
      pragma Unreferenced (Item);
      Count : constant Stream_Element_Offset :=
                Stream_Element_Offset'Min (Buffer'Length, Max_Read);
      Bytes : Storage_Array (1 .. Storage_Offset (Count));
   begin
      if not Is_Seeded (The_Engine) then
         raise Not_Seeded with "random: not seeded yet";
      end if;

      Read (The_Engine, Bytes);
      for I in 1 .. Count loop
         Buffer (Buffer'First + I - 1) :=
           Stream_Element (Bytes (Storage_Offset (I)));
      end loop;
      Last := Buffer'First + Count - 1;
   end Read;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Root_Stream_Type'Class;
      Named  : Rose.Replacement.Named_Caps)
   is
      use type Rose.Words.Word_32;
      Version : Rose.Words.Word_32;
   begin
      Rose.Words.Word_32'Read (Stream, Version);
      if Version /= Format then
         raise Rose.Replacement.Bad_State with "random: unknown format";
      end if;

      Rose.Objects.Capability_Identifier'Read (Stream, Random_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Restorable_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Sink_Id);
      Rose.Objects.Capability_Identifier'Read (Stream, Constructor_Id);
      Source_Number'Read (Stream, Feed_Count);
      for Feed in 1 .. Feed_Count loop
         Rose.Objects.Capability_Identifier'Read (Stream, Source_Ids (Feed));
      end loop;

      Engine'Read (Stream, The_Engine);
      Boolean'Read (Stream, Distrust);
      Natural'Read (Stream, Waiting_Count);
      if Waiting_Count > Max_Waiting then
         raise Rose.Replacement.Bad_State with "random: too many waiting";
      end if;
      for I in 1 .. Waiting_Count loop
         Waiting (I) := Named.Cap ("waiting-" & Image (I));
      end loop;

      Taken_Over := True;
   end Read_State;

   ----------------
   -- Reader_Cap --
   ----------------

   overriding function Reader_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability
   is (Random_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Entropy.Random.Reader_Interface));

   --------------------
   -- Restorable_Cap --
   --------------------

   overriding function Restorable_Cap
     (Item : in out Random_Object)
      return Rose.Capabilities.Capability
   is (Restorable_Server.Cap_Of (Context, Item));

   --------------
   -- Restored --
   --------------

   overriding procedure Restored (Item : in out Random_Object) is
      pragma Unreferenced (Item);
   begin

      --  Unseeded, with the next generation, and a key from the old one
      --  and input that the checkpoint doesn't hold (ADR 0016, section
      --  5). The clock's own restore has run before it answers, so its
      --  readings are the restored clock's. A restore loses the timer,
      --  which is set again, to take the disk's timings until the
      --  engine is seeded.

      Restored (The_Engine, Fresh_Input);
      Armed := False;
      Start_Timing;
      Distrust :=
        Rose.Kernel_Command_Line.Has_Argument
          (Command_Line_Cap, Distrust_Word);
      Add_Processor_Input;
      if not Armed then
         Arm_Timer;
      end if;
   end Restored;

   ------------
   -- Signal --
   ------------

   procedure Signal (Cap : Rose.Capabilities.Capability) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Invoke_Capability (Params);
      Rose.System_Calls.Delete_Cap (Cap);
   end Signal;

   --------------
   -- Sink_Cap --
   --------------

   overriding function Sink_Cap
     (Item : in out Sink_Object)
      return Rose.Capabilities.Capability
   is (Sink_Server.Cap_Of (Context, Item));

   --------------
   -- Sink_Cap --
   --------------

   overriding function Sink_Cap
     (Item : in out Source_Object)
      return Rose.Capabilities.Capability
   is (Source_Server.Cap_Of
         (Context, Item, Rose.Interfaces.Entropy.Source.Sink_Interface));

   ----------------
   -- Source_Cap --
   ----------------

   overriding function Source_Cap
     (Item : in out Source_Object)
      return Rose.Capabilities.Capability
   is (Source_Server.Cap_Of (Context, Item));

   ------------------
   -- Start_Server --
   ------------------

   procedure Start_Server is
   begin
      if Taken_Over then

         --  The state came through the handover's stream, so mix in what
         --  it didn't carry before serving anything.

         Mix (The_Engine, Fresh_Input);
      else
         Start_Timing;
         Distrust :=
           Rose.Kernel_Command_Line.Has_Argument
             (Command_Line_Cap, Distrust_Word);
         Add (The_Engine, 0, Fresh_Input, Rose.Random.Timestamp);
         Add_Processor_Input;
      end if;

      if not Armed then
         Arm_Timer;
      end if;

      Rose.Server.Start_Server (Context);
   end Start_Server;

   ------------------
   -- Start_Timing --
   ------------------

   procedure Start_Timing is
   begin
      Start_Ticks := Ticks;
      Reported := False;
   end Start_Timing;

   -----------------------
   -- Take_Disk_Timings --
   -----------------------

   procedure Take_Disk_Timings is
      Timings : Stream_Element_Array (1 .. 4 * 64);
      Last    : Stream_Element_Offset;
      Seeded  : Boolean;
   begin
      if not Has_Disk then
         return;
      end if;

      Rose.Interfaces.Entropy.Timings.Client.Take (Disk, Timings, Last);
      if Last >= Timings'First then

         --  One bit for each completion, which ata gives as four
         --  bytes, and at most 64 a second (ADR 0016, section 4).

         Add_Credited
           (Item   => The_Engine,
            Feed   => Disk_Feed,
            Data   => To_Storage (Timings (Timings'First .. Last)),
            Bits   => Natural (Last - Timings'First + 1) / 4,
            Stamp  => Rose.Random.Timestamp,
            Ticks  => Ticks,
            Seeded => Seeded);
         Check_Seeded (Seeded);
      end if;
   exception

      --  ata didn't answer: these timings are lost to the pool, and
      --  the next ones are taken at the next timer.

      when Rose.Interfaces.Objects.Invocation_Error =>
         null;
   end Take_Disk_Timings;

   -----------
   -- Ticks --
   -----------

   function Ticks return Unsigned_64 is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Rose.System_Calls.Initialize_Send (Params, Ticks_Cap);
      Rose.System_Calls.Receive_Words (Params, 2);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         raise Program_Error with "random: no tick count";
      end if;
      return Unsigned_64 (Params.Data (0))
        + Unsigned_64 (Params.Data (1)) * 2 ** 32;
   end Ticks;

   ----------------
   -- To_Storage --
   ----------------

   function To_Storage
     (Data : Stream_Element_Array)
      return Storage_Array
   is
      Result : Storage_Array (1 .. Storage_Offset (Data'Length));
   begin
      for I in Result'Range loop
         Result (I) :=
           Storage_Element (Data (Data'First + Stream_Element_Offset (I) - 1));
      end loop;
      return Result;
   end To_Storage;

   ----------------
   -- Word_Bytes --
   ----------------

   function Word_Bytes (Value : Unsigned_64) return Storage_Array is
      Result : Storage_Array (1 .. 8);
   begin
      for I in Result'Range loop
         Result (I) :=
           Storage_Element
             (Shift_Right (Value, 8 * Natural (I - 1)) and 16#FF#);
      end loop;
      return Result;
   end Word_Bytes;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Root_Stream_Type'Class;
      Named  : in out Rose.Replacement.Named_Caps)
   is
   begin
      Rose.Words.Word_32'Write (Stream, Format);

      Rose.Objects.Capability_Identifier'Write
        (Stream, Random_Server.Identifier_Of (Context, The_Random'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Restorable_Server.Identifier_Of (Context, The_Random'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream, Sink_Server.Identifier_Of (Context, The_Sink'Access));
      Rose.Objects.Capability_Identifier'Write
        (Stream,
         Constructor_Server.Identifier_Of (Context, The_Constructor'Access));
      Source_Number'Write (Stream, Feed_Count);
      for Feed in 1 .. Feed_Count loop
         Rose.Objects.Capability_Identifier'Write
           (Stream,
            Source_Server.Identifier_Of (Context, Sources_Made (Feed)'Access));
      end loop;

      Engine'Write (Stream, The_Engine);
      Boolean'Write (Stream, Distrust);
      Natural'Write (Stream, Waiting_Count);
      for I in 1 .. Waiting_Count loop
         Named.Add ("waiting-" & Image (I), Waiting (I));
      end loop;
   end Write_State;

end Random.Server;
