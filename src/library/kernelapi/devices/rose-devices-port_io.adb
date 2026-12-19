with Rose.Invocation;
with Rose.System_Calls.Client;

package body Rose.Devices.Port_IO is

   ---------------
   -- Port_In_8 --
   ---------------

   function Port_In_8
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8 := 0)
      return Rose.Words.Word_8
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               Recv_Words => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Control.Last_Recv_Word := 0;
      Params.Cap := Port;
      Params.Data (0) := Rose.Words.Word (Offset);
      Rose.System_Calls.Invoke_Capability (Params);
      return Rose.Words.Word_8 (Params.Data (0));
   end Port_In_8;

   ----------------
   -- Port_In_16 --
   ----------------

   function Port_In_16
     (Port  : Rose.Capabilities.Capability)
      return Rose.Words.Word_16
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Recv_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Recv_Word := 0;
      Params.Cap := Port;
      Rose.System_Calls.Invoke_Capability (Params);
      return Rose.Words.Word_16 (Params.Data (0));
   end Port_In_16;

   ----------------
   -- Port_In_16 --
   ----------------

   function Port_In_16
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8)
      return Rose.Words.Word_16
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               Recv_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Control.Last_Recv_Word := 0;
      Params.Data (0) := Rose.Words.Word (Offset);
      Rose.System_Calls.Invoke_Capability (Params);
      return Rose.Words.Word_16 (Params.Data (0));
   end Port_In_16;

   ----------------
   -- Port_In_16 --
   ----------------

   procedure Port_In_16
     (Port : Rose.Capabilities.Capability;
      Data : out Word_16_Array)
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
      First  : Positive := Data'First;
   begin
      while First <= Data'Last loop
         declare
            Last : constant Positive :=
                     Positive'Min (Data'Last,
                                   First + Max_Parameter_Words - 1);
         begin
            Params.Cap := Port;
            Params.Control.Flags := (Send       => True,
                                     Block      => True,
                                     Recv_Words => True,
                                     No_Trace   => True,
                                     others     => False);
            Params.Control.Last_Recv_Word :=
              Parameter_Word_Index (Last - First);
            Rose.System_Calls.Invoke_Capability (Params);
            for I in First .. Last loop
               Data (I) :=
                 Rose.Words.Word_16
                   (Params.Data (Parameter_Word_Index (I - First)));
            end loop;
            First := Last + 1;
         end;
      end loop;
   end Port_In_16;

   ----------------------
   -- Port_In_16_Block --
   ----------------------

   procedure Port_In_16_Block
     (Port   : Rose.Capabilities.Capability;
      Buffer : System.Address;
      Bytes  : System.Storage_Elements.Storage_Count)
   is
      use System.Storage_Elements;
      use Rose.Invocation;
      Params : aliased Invocation_Record;
      Done   : Storage_Count := 0;
   begin
      while Done < Bytes loop
         declare
            Length : constant Storage_Count :=
                       Storage_Count'Min (Bytes - Done, Max_Block_Bytes);
         begin
            Params.Cap := Port;
            Params.Control.Flags := (Send     => True,
                                     Block    => True,
                                     No_Trace => True,
                                     others   => False);
            Rose.System_Calls.Send_Buffer
              (Params, Length, Buffer + Done, Writable => True);
            Rose.System_Calls.Invoke_Capability (Params);
            Done := Done + Length;
         end;
      end loop;
   end Port_In_16_Block;

   ----------------
   -- Port_In_32 --
   ----------------

   function Port_In_32
     (Port  : Rose.Capabilities.Capability)
      return Rose.Words.Word_32
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send   => True,
                               Block  => True,
                               Recv_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Recv_Word := 0;
      Params.Cap := Port;
      Rose.System_Calls.Invoke_Capability (Params);
      return Rose.Words.Word_32 (Params.Data (0));
   end Port_In_32;

   ----------------
   -- Port_In_32 --
   ----------------

   function Port_In_32
     (Port   : Rose.Capabilities.Capability;
      Offset : Rose.Words.Word_8)
      return Rose.Words.Word_32
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               Recv_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Control.Last_Recv_Word := 0;
      Params.Data (0) := Rose.Words.Word (Offset);
      Rose.System_Calls.Invoke_Capability (Params);
      return Rose.Words.Word_32 (Params.Data (0));
   end Port_In_32;

   ----------------
   -- Port_Out_8 --
   ----------------

   procedure Port_Out_8
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_8)
   is
   begin
      Rose.System_Calls.Client.Send (Port, Rose.Words.Word (Value));
   end Port_Out_8;

   ----------------
   -- Port_Out_8 --
   ----------------

   procedure Port_Out_8
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_8)
   is
      use Rose.Words;
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Cap := Port;
      Params.Data (0) := Word (Offset) + 256 * Word (Value);
      Rose.System_Calls.Invoke_Capability (Params);
   end Port_Out_8;

   ----------------
   -- Port_Out_8 --
   ----------------

   procedure Port_Out_8
     (Port : Rose.Capabilities.Capability;
      Data : Word_8_Data_Array)
   is
      use Rose.Words;
      use Rose.Invocation;
      Params : aliased Invocation_Record;
      First  : Positive := Data'First;
   begin

      --  The writes go in order, in calls of at most
      --  Max_Parameter_Words: an ATA LBA48 command is twelve (#985).

      while First <= Data'Last loop
         declare
            Last : constant Positive :=
                     Positive'Min (Data'Last,
                                   First + Max_Parameter_Words - 1);
         begin
            Params.Cap := Port;
            Params.Control.Flags := (Send       => True,
                                     Block      => True,
                                     Send_Words => True,
                                     others     => False);
            Params.Control.Last_Sent_Word :=
              Parameter_Word_Index (Last - First);
            for I in First .. Last loop
               Params.Data (Parameter_Word_Index (I - First)) :=
                 Word (Data (I).Offset) + 256 * Word (Data (I).Data);
            end loop;
            Rose.System_Calls.Invoke_Capability (Params);
            First := Last + 1;
         end;
      end loop;
   end Port_Out_8;

   -----------------
   -- Port_Out_16 --
   -----------------

   procedure Port_Out_16
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_16)
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Cap := Port;
      Params.Data (0) := Rose.Words.Word (Value);
      Rose.System_Calls.Invoke_Capability (Params);
   end Port_Out_16;

   -----------------
   -- Port_Out_16 --
   -----------------

   procedure Port_Out_16
     (Port : Rose.Capabilities.Capability;
      Data : Word_16_Array)
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
      First  : Positive := Data'First;
   begin
      while First <= Data'Last loop
         declare
            Last : constant Positive :=
                     Positive'Min (Data'Last,
                                   First + Max_Parameter_Words - 1);
         begin
            Params.Cap := Port;
            Params.Control.Flags := (Send       => True,
                                     Block      => True,
                                     Send_Words => True,
                                     No_Trace   => True,
                                     others     => False);
            Params.Control.Last_Sent_Word :=
              Parameter_Word_Index (Last - First);
            for I in First .. Last loop
               Params.Data (Parameter_Word_Index (I - First)) :=
                 Rose.Words.Word (Data (I));
            end loop;
            Rose.System_Calls.Invoke_Capability (Params);
            First := Last + 1;
         end;
      end loop;
   end Port_Out_16;

   -----------------
   -- Port_Out_16 --
   -----------------

   procedure Port_Out_16
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_16)
   is
      use Rose.Invocation;
      use type Rose.Words.Word;
      Params : aliased Invocation_Record;
   begin

      --  A range of 16-bit ports takes the offset in the low byte of the
      --  word, and the value above it, as a range of 8-bit ports does
      --  (#295).

      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Data (0) :=
        Rose.Words.Word (Offset) + 256 * Rose.Words.Word (Value);
      Rose.System_Calls.Invoke_Capability (Params);
   end Port_Out_16;

   -----------------------
   -- Port_Out_16_Block --
   -----------------------

   procedure Port_Out_16_Block
     (Port   : Rose.Capabilities.Capability;
      Buffer : System.Address;
      Bytes  : System.Storage_Elements.Storage_Count)
   is
      use System.Storage_Elements;
      use Rose.Invocation;
      Params : aliased Invocation_Record;
      Done   : Storage_Count := 0;
   begin
      while Done < Bytes loop
         declare
            Length : constant Storage_Count :=
                       Storage_Count'Min (Bytes - Done, Max_Block_Bytes);
         begin
            Params.Cap := Port;
            Params.Control.Flags := (Send     => True,
                                     Block    => True,
                                     No_Trace => True,
                                     others   => False);
            Rose.System_Calls.Send_Buffer
              (Params, Length, Buffer + Done, Writable => False);
            Rose.System_Calls.Invoke_Capability (Params);
            Done := Done + Length;
         end;
      end loop;
   end Port_Out_16_Block;

   -----------------
   -- Port_Out_32 --
   -----------------

   procedure Port_Out_32
     (Port  : Rose.Capabilities.Capability;
      Value : Rose.Words.Word_32)
   is
      use Rose.Invocation;
      Params : aliased Invocation_Record;
   begin
      Params.Cap := Port;
      Params.Control.Flags := (Send   => True,
                               Block  => True,
                               Send_Words => True,
                               others => False);
      Params.Control.Last_Sent_Word := 0;
      Params.Cap := Port;
      Params.Data (0) := Rose.Words.Word (Value);
      Rose.System_Calls.Invoke_Capability (Params);
   end Port_Out_32;

   -----------------
   -- Port_Out_32 --
   -----------------

   procedure Port_Out_32
     (Port    : Rose.Capabilities.Capability;
      Offset  : Rose.Words.Word_8;
      Value   : Rose.Words.Word_32)
   is
      use Rose.Invocation;
      use type Rose.Words.Word;
      Params : aliased Invocation_Record;
   begin

      --  A range of 32-bit ports takes a word of four offsets, a byte
      --  each, and then the four values (#985). Offset 255 writes
      --  nothing, so only the first value is written (#295).

      Params.Cap := Port;
      Params.Control.Flags := (Send       => True,
                               Block      => True,
                               Send_Words => True,
                               No_Trace   => True,
                               others     => False);
      Params.Control.Last_Sent_Word := 4;
      Params.Data (0) := Rose.Words.Word (Offset) + 16#FFFF_FF00#;
      Params.Data (1) := Rose.Words.Word (Value);
      Params.Data (2) := 0;
      Params.Data (3) := 0;
      Params.Data (4) := 0;
      Rose.System_Calls.Invoke_Capability (Params);
   end Port_Out_32;

end Rose.Devices.Port_IO;
