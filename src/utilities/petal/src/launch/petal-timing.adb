with Ada.Streams;
with Ada.Strings.Unbounded;
with System.Storage_Elements;

with Ada_Text_IO;

with Petal.Timing.Trees;

with Rose.Account_Readings;
with Rose.Clock;
with Rose.Endpoint_Names;
with Rose.Interfaces.Core.Timings;
with Rose.Interfaces.Core.Units;
with Rose.Interfaces.Streams.Writer;
with Rose.Invocation;
with Rose.Lists.Renderers;
with Rose.Lists.Typed;
with Rose.System_Calls;

package body Petal.Timing is

   use type Rose.Capabilities.Capability;
   use type Rose.Words.Word_64;

   package Timings renames Rose.Interfaces.Core.Timings;
   package Units renames Rose.Interfaces.Core.Units;

   Max_Stages : constant := 16;
   Max_Name   : constant := 32;

   --  An account's caps, in the order that Accounting_Service gives them
   --  (Rose.Account_Readings).

   Read_Index    : constant := 1;
   Release_Index : constant := 2;
   Charge_Index  : constant := 3;
   Stop_Index    : constant := 4;

   type Account_Caps is array (1 .. 4) of Rose.Capabilities.Capability;

   No_Caps : constant Account_Caps :=
     (others => Rose.Capabilities.Null_Capability);

   type Stage_Record is
      record
         Stage   : Natural := 0;
         Name    : String (1 .. Max_Name) := (others => ' ');
         Length  : Natural := 0;
         Started : Rose.Words.Word_64 := 0;
         Ended   : Rose.Words.Word_64 := 0;
         Caps    : Account_Caps := No_Caps;
      end record;
   --  A stage that has an account, launched at Started and ended at
   --  Ended, or 0 if it hasn't ended.

   Accounting_Cap : Rose.Capabilities.Capability :=
     Rose.Capabilities.Null_Capability;
   Timing         : Boolean := False;
   Stages         : array (1 .. Max_Stages) of Stage_Record;
   Stage_Count    : Natural := 0;
   Charged        : Natural := 0;
   --  The stage whose account petal is charged to, or 0.

   Tracing         : Boolean := False;
   Profile_Caps    : Account_Caps := No_Caps;
   Profile_Charged : Boolean := False;
   --  While profiling, the caps of the one account with a trace, and
   --  whether petal is charged to it; Stages holds each launch, in order.

   Reading : aliased Rose.Account_Readings.Account_Reading;

   Columns : constant String :=
     "stage,name,real,cpu,calls,read_faults,write_faults,execute_faults,"
     & "served";
   --  The table's columns: all but Served_By, which follows the table.

   --  Rose.Lists.Typed writes the records to a renderer through this.

   type Render_Writer
     (Target : not null access Rose.Lists.Renderers.Renderer)
   is limited new Rose.Interfaces.Streams.Writer.Writer_Object
     with null record;

   overriding function Writer_Cap
     (Item : in out Render_Writer)
      return Rose.Capabilities.Capability
   is (Rose.Capabilities.Null_Capability);

   overriding procedure Write
     (Item   : in out Render_Writer;
      Buffer : Ada.Streams.Stream_Element_Array);

   package Timing_Lists is
     new Rose.Lists.Typed
       (Element_Type   => Timings.Stage_Timing,
        Type_Id        => Timings.Stage_Timing_Type_Id,
        Fields         => Timings.Stage_Timing_Fields,
        Encoded_Length => Timings.Encoded_Length,
        Encode         => Timings.Encode,
        Decode         => Timings.Decode);

   function Count_Of (Value : Rose.Words.Word_64) return Natural;
   --  Value, or Natural'Last if it is more.

   function Invoke (Cap : Rose.Capabilities.Capability) return Boolean;
   --  Invoke Cap with nothing; True if it didn't fail.

   function Read_Account (Caps : Account_Caps) return Boolean;
   --  Read the account of Caps into Reading; True if it didn't fail.

   procedure Release (Item : in out Stage_Record);
   --  Release Item's account and delete its caps.

   function Timing_Of
     (Item : Stage_Record;
      Now  : Rose.Words.Word_64)
      return Timings.Stage_Timing;
   --  Item, whose account is in Reading.

   ------------
   -- Charge --
   ------------

   procedure Charge (Stage : Natural; Name : String) is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if not Timing
        or else (not Tracing and then Stage_Count = Max_Stages)
      then
         return;
      end if;

      Stop_Charging;

      --  A profile's launches are all charged to its one account, and
      --  each is kept for its name.

      if Tracing then
         if Stage_Count < Max_Stages then
            Stage_Count := Stage_Count + 1;
            declare
               Item : Stage_Record renames Stages (Stage_Count);
            begin
               Item := (Stage  => Stage,
                        Length => Natural'Min (Name'Length, Max_Name),
                        others => <>);
               Item.Name (1 .. Item.Length) :=
                 Name (Name'First .. Name'First + Item.Length - 1);
            end;
         end if;
         Profile_Charged := Invoke (Profile_Caps (Charge_Index));
         return;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Accounting_Cap);
      Rose.System_Calls.Receive_Caps (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error)
        or else not Params.Control.Flags (Rose.Invocation.Send_Caps)
      then

         --  The system has run out of accounts: the stage is timed with
         --  the rest, and has no line of its own.

         return;
      end if;

      Stage_Count := Stage_Count + 1;

      declare
         Item : Stage_Record renames Stages (Stage_Count);
      begin
         Item := (Stage  => Stage,
                  Length => Natural'Min (Name'Length, Max_Name),
                  others => <>);
         Item.Name (1 .. Item.Length) :=
           Name (Name'First .. Name'First + Item.Length - 1);
         for I in Item.Caps'Range loop
            Item.Caps (I) :=
              Params.Caps (Rose.Invocation.Capability_Index (I - 1));
         end loop;
         Item.Started := Rose.Clock.Monotonic;
         if Invoke (Item.Caps (Charge_Index)) then
            Charged := Stage_Count;
         end if;
      end;
   end Charge;

   --------------
   -- Count_Of --
   --------------

   function Count_Of (Value : Rose.Words.Word_64) return Natural is
   begin
      return Natural
        (Rose.Words.Word_64'Min (Value, Rose.Words.Word_64 (Natural'Last)));
   end Count_Of;

   --------------------
   -- Endpoint_Image --
   --------------------

   function Endpoint_Image (Endpoint : Rose.Words.Word_64) return String is
      Line       : constant String := Rose.Endpoint_Names.Name (Endpoint);
      Prefix     : constant String := "interface ";
      Is_Face    : constant Boolean :=
        Line'Length > Prefix'Length
        and then Line (Line'First .. Line'First + Prefix'Length - 1)
                   = Prefix;
      Name       : constant String :=
        (if Is_Face then Line (Line'First + Prefix'Length .. Line'Last)
         else Line);
      Hex_Digits : constant String := "0123456789abcdef";
      Hex        : String (1 .. 16);
      Value      : Rose.Words.Word_64 := Endpoint;
   begin

      --  A name is the endpoint's line in interfaces/endpoint-ids.txt:
      --  an operation with its parameters after it, or "interface" and
      --  the interface.

      if Is_Face then
         return Name & " interface";
      end if;

      for I in Name'Range loop
         if Name (I) = ' ' or else Name (I) = '(' then
            return Name (Name'First .. I - 1);
         end if;
      end loop;

      if Name /= "" then
         return Name;
      end if;

      for I in reverse Hex'Range loop
         Hex (I) := Hex_Digits (Natural (Value mod 16) + 1);
         Value := Value / 16;
      end loop;
      return "endpoint " & Hex;
   end Endpoint_Image;

   ------------
   -- Finish --
   ------------

   procedure Finish is
      use Ada.Strings.Unbounded;
      Now : Rose.Words.Word_64;
   begin
      if not Timing then
         return;
      end if;

      Stop_Charging;
      Timing := False;
      Now := Rose.Clock.Monotonic;

      if Tracing then
         declare
            Item : Stage_Record := (Caps => Profile_Caps, others => <>);
         begin
            Tracing := False;
            Trees.Report (Profile_Caps (Read_Index));
            Release (Item);
            Profile_Caps := No_Caps;
            Stage_Count := 0;
            return;
         end;
      end if;

      --  Stages are launched last first, and a pipeline's stages are
      --  shown in its order.

      for I in 2 .. Stage_Count loop
         declare
            Item : constant Stage_Record := Stages (I);
            J    : Natural := I - 1;
         begin
            while J > 0 and then Stages (J).Stage > Item.Stage loop
               Stages (J + 1) := Stages (J);
               J := J - 1;
            end loop;
            Stages (J + 1) := Item;
         end;
      end loop;

      declare
         Table   : aliased Rose.Lists.Renderers.Renderer;
         Forward : aliased Render_Writer (Table'Access);
         Output  : Timing_Lists.Writer (Forward'Access, 256);
         Served  : Unbounded_String;
         Read    : Boolean := False;
      begin
         Table.Start (Canonical => False, Defaults => Columns);
         for I in 1 .. Stage_Count loop
            if Read_Account (Stages (I).Caps) then
               declare
                  Item  : constant Timings.Stage_Timing :=
                    Timing_Of (Stages (I), Now);
                  Image : constant String := Natural'Image (Item.Stage);
               begin
                  Output.Put (Item);
                  Read := True;
                  if Length (Item.Served_By) > 0 then
                     Append (Served,
                             Image (Image'First + 1 .. Image'Last)
                             & " " & To_String (Item.Name) & ": "
                             & To_String (Item.Served_By)
                             & Character'Val (10));
                  end if;
               end;
            end if;
            Release (Stages (I));
         end loop;

         if Read then
            Output.Flush;
            Table.Finish;
            Ada_Text_IO.Put (Table.Take_Output);
            Ada_Text_IO.Put (To_String (Served));
         end if;
      end;

      Stage_Count := 0;
   end Finish;

   ------------
   -- Invoke --
   ------------

   function Invoke (Cap : Rose.Capabilities.Capability) return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Cap = Rose.Capabilities.Null_Capability then
         return False;
      end if;
      Rose.System_Calls.Initialize_Send (Params, Cap);
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error);
   end Invoke;

   ---------------
   -- Is_Timing --
   ---------------

   function Is_Timing return Boolean is
   begin
      return Timing;
   end Is_Timing;

   --------------------
   -- Launched_Count --
   --------------------

   function Launched_Count return Natural is
   begin
      return Stage_Count;
   end Launched_Count;

   -------------------
   -- Launched_Name --
   -------------------

   function Launched_Name (Index : Positive) return String is
   begin
      return Stages (Index).Name (1 .. Stages (Index).Length);
   end Launched_Name;

   --------------------
   -- Launched_Stage --
   --------------------

   function Launched_Stage (Index : Positive) return Natural is
   begin
      return Stages (Index).Stage;
   end Launched_Stage;

   ------------------------
   -- Milliseconds_Image --
   ------------------------

   function Milliseconds_Image
     (Nanoseconds : Rose.Words.Word_64)
      return String
   is
      Tenths : constant Rose.Words.Word_64 := (Nanoseconds + 50_000) / 100_000;
      Whole  : constant String := Rose.Words.Word_64'Image (Tenths / 10);
   begin
      return Whole (Whole'First + 1 .. Whole'Last) & "."
        & Character'Val (Character'Pos ('0') + Natural (Tenths mod 10))
        & " ms";
   end Milliseconds_Image;

   ------------------
   -- Read_Account --
   ------------------

   function Read_Account (Caps : Account_Caps) return Boolean is
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      if Caps (Read_Index) = Rose.Capabilities.Null_Capability then
         return False;
      end if;
      Rose.System_Calls.Initialize_Send (Params, Caps (Read_Index));
      Rose.System_Calls.Send_Buffer
        (Params, Rose.Account_Readings.Reading_Bytes,
         Reading'Address, Writable => True);
      Rose.System_Calls.Invoke_Capability (Params);
      return not Params.Control.Flags (Rose.Invocation.Error);
   end Read_Account;

   -------------
   -- Release --
   -------------

   procedure Release (Item : in out Stage_Record) is
   begin
      if Invoke (Item.Caps (Release_Index)) then
         null;
      end if;
      for Cap of Item.Caps loop
         if Cap /= Rose.Capabilities.Null_Capability then
            Rose.System_Calls.Delete_Cap (Cap);
         end if;
      end loop;
      Item.Caps := No_Caps;
   end Release;

   -----------------
   -- Stage_Ended --
   -----------------

   procedure Stage_Ended (Stage : Natural) is
   begin
      if not Timing then
         return;
      end if;

      for I in reverse 1 .. Stage_Count loop
         if Stages (I).Stage = Stage and then Stages (I).Ended = 0 then
            Stages (I).Ended := Rose.Clock.Monotonic;
            return;
         end if;
      end loop;
   end Stage_Ended;

   -----------
   -- Start --
   -----------

   procedure Start (Accounting : Rose.Capabilities.Capability) is
   begin
      Accounting_Cap := Accounting;
      Timing := Accounting /= Rose.Capabilities.Null_Capability;
      Stage_Count := 0;
      Charged := 0;
      Tracing := False;
      Profile_Charged := False;
   end Start;

   -------------------
   -- Start_Profile --
   -------------------

   function Start_Profile
     (Accounting : Rose.Capabilities.Capability)
      return Profile_Start
   is
      use type Rose.Invocation.Invocation_Error;
      Params : aliased Rose.Invocation.Invocation_Record;
   begin
      Start (Rose.Capabilities.Null_Capability);
      if Accounting = Rose.Capabilities.Null_Capability then
         return Refused;
      end if;

      Rose.System_Calls.Initialize_Send (Params, Accounting);
      Rose.System_Calls.Send_Word
        (Params, Rose.Words.Word (Rose.Account_Readings.Max_Trace_Pages));
      Rose.System_Calls.Receive_Caps (Params, 4);
      Rose.System_Calls.Invoke_Capability (Params);
      if Params.Control.Flags (Rose.Invocation.Error) then
         return (if Params.Control.Error = Rose.Invocation.Request_Would_Block
                 then Busy else Refused);
      elsif not Params.Control.Flags (Rose.Invocation.Send_Caps) then
         return Refused;
      end if;

      for I in Profile_Caps'Range loop
         Profile_Caps (I) :=
           Params.Caps (Rose.Invocation.Capability_Index (I - 1));
      end loop;
      Accounting_Cap := Accounting;
      Timing := True;
      Tracing := True;
      return Profiling;
   end Start_Profile;

   -------------------
   -- Stop_Charging --
   -------------------

   procedure Stop_Charging is
   begin
      if Profile_Charged then
         if Invoke (Profile_Caps (Stop_Index)) then
            null;
         end if;
         Profile_Charged := False;
      end if;

      if Charged > 0 then
         if Invoke (Stages (Charged).Caps (Stop_Index)) then
            null;
         end if;
         Charged := 0;
      end if;
   end Stop_Charging;

   ---------------
   -- Timing_Of --
   ---------------

   function Timing_Of
     (Item : Stage_Record;
      Now  : Rose.Words.Word_64)
      return Timings.Stage_Timing
   is
      use Ada.Strings.Unbounded;

      Served_Count  : constant Natural :=
        Natural (Rose.Words.Word_64'Min
                   (Reading.Served_Count,
                    Rose.Account_Readings.Max_Served));
      Served_Cycles : Rose.Words.Word_64 := Reading.Other_Served;
      Served_By     : Unbounded_String;
      Ended         : constant Rose.Words.Word_64 :=
        (if Item.Ended = 0 then Now else Item.Ended);

      function Nanoseconds
        (Cycles : Rose.Words.Word_64)
         return Rose.Words.Word_64
        renames Rose.Clock.Cycles_To_Nanoseconds;

      procedure Add (Name : String; Cycles : Rose.Words.Word_64);
      --  Add Name and the time of Cycles to Served_By.

      ---------
      -- Add --
      ---------

      procedure Add (Name : String; Cycles : Rose.Words.Word_64) is
      begin
         if Length (Served_By) > 0 then
            Append (Served_By, ", ");
         end if;
         Append (Served_By,
                 Name & " " & Milliseconds_Image (Nanoseconds (Cycles)));
      end Add;

   begin
      for I in 1 .. Served_Count loop
         Served_Cycles := Served_Cycles + Reading.Served (I).Cycles;
         Add (Endpoint_Image (Reading.Served (I).Endpoint),
              Reading.Served (I).Cycles);
      end loop;
      if Reading.Other_Served > 0 then
         Add ("other", Reading.Other_Served);
      end if;

      return (Stage          => Natural'Max (Item.Stage, 1),
              Name           => To_Unbounded_String
                                  (Item.Name (1 .. Item.Length)),
              Real           => Units.Duration (Ended - Item.Started),
              Cpu            => Units.Duration
                                  (Nanoseconds (Reading.Cycles)),
              Calls          => Count_Of (Reading.Calls),
              Read_Faults    => Count_Of (Reading.Read_Faults),
              Write_Faults   => Count_Of (Reading.Write_Faults),
              Execute_Faults => Count_Of (Reading.Execute_Faults),
              Served         => Units.Duration (Nanoseconds (Served_Cycles)),
              Served_By      => Served_By);
   end Timing_Of;

   -----------
   -- Write --
   -----------

   overriding procedure Write
     (Item   : in out Render_Writer;
      Buffer : Ada.Streams.Stream_Element_Array)
   is
      use System.Storage_Elements;
      Bytes : Storage_Array (1 .. Storage_Offset (Buffer'Length));
      Next  : Storage_Offset := 1;
   begin
      for Element of Buffer loop
         Bytes (Next) := Storage_Element (Element);
         Next := Next + 1;
      end loop;
      Item.Target.Write (Bytes);
   end Write;

end Petal.Timing;
