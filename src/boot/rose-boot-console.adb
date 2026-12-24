with Rose.Arch;
with Rose.Multiboot;
with Rose.Build;

with Rose.Devices.Console;              use Rose.Devices.Console;
with Rose.Kernel.Clock;

package body Rose.Boot.Console is

   Status_Background            : constant := 16#7000#;
   Status_Foreground            : constant := 16#0800#;

   Checkpoint_Foreground        : constant := 16#0600#;

   COM1                         : constant := 16#03F8#;
   COM2                         : constant := 16#02F8#;
   Serial_Port                  : constant := COM1;
   --  The kernel's log. COM2 has the console's copy, with serial-console
   --  (#904). It's set up here too, because a 16550 starts with 5 data
   --  bits, and the console only has its data and line status ports
   --  (#917).

   Current_Colour               : constant Word_16 := 16#700#;
   Status_Chars                 : String (1 .. 80);
   Base_Status_Chars            : constant String :=
                                    "Rose                "
                                    & "                    "
                                    & "                    "
                                    & "                    ";
   Status_Colours               : array (1 .. 80) of Word_16 :=
                                    (others => 16#0700#);
   Status_Memory                : array (1 .. 80) of Word_16;
   for Status_Memory'Address use System'To_Address (Screen_Start);
   pragma Import (Ada, Status_Memory);

   Enabled             : Boolean := True;
   Serial_Port_Enabled : constant Boolean := True;
   Display_Enabled     : Boolean := True;
   Status_Enabled      : Boolean := True;
   --  Whether the status line is drawn. With a graphics framebuffer it
   --  isn't, and nor is anything else on the VGA text page (#654).

   Active_Checkpoint   : Boolean := False;

   --  use the known boot virtual address that points to the console
   Console_Memory : Console_Memory_Array;
   for Console_Memory'Address use
      System.Storage_Elements.To_Address
        (System.Storage_Elements.Integer_Address
           (Console_Start));

   Serial_Start_Of_Line : Boolean := True;

   procedure Put_Serial_Port (Ch : Character);
   procedure Put_Serial_Time_Stamp;

   --  Current_Offset: current index into Console_Memory
   function Current_Offset return Natural;

   --  Update then cursor position based on the given offset
   --  into the console memory
   procedure Update_Cursor_Position (Offset : Natural);

   --  Scroll the cursor position onto screen if necessary
   procedure Scroll;

   procedure Update_Cursor;

   function Hex_Digit (N : Word_32) return Character;

   procedure Put_String (Text   : String;
                         Update : Boolean);

   procedure Enable_Serial_Port (Base : Word_16);
   --  Set the 16550 at Base to 115200 8N1, with its FIFO and no
   --  interrupts

   -----------------------
   -- Checkpoint_Status --
   -----------------------

   procedure Checkpoint_Status (On : Boolean) is
   begin
      if Active_Checkpoint then
         Active_Checkpoint := On;
      elsif On then
         Active_Checkpoint := True;
      else
         Active_Checkpoint := False;
      end if;

      if On then
         Status_Memory (12) :=
           Status_Background + Checkpoint_Foreground
             + Character'Pos ('@');
      else
         Status_Memory (12) :=
           Status_Background + 16#0400#
             + Character'Pos ('@');
      end if;
   end Checkpoint_Status;

   -----------
   -- Clear --
   -----------

   procedure Clear is
   begin
      Console_Memory := (others => 16#0720#);
      Terminal_Line := 0;
      Terminal_Column := 0;
      Update_Cursor;
   end Clear;

   --------------------
   -- Current_Offset --
   --------------------

   function Current_Offset return Natural is
   begin
      return Terminal_Line * Num_Columns + Terminal_Column;
   end Current_Offset;

   ------------
   -- Detach --
   ------------

   procedure Detach is
   begin
      Put_Line ("boot-console: detaching");
      Enabled := False;
   end Detach;

   ---------------------
   -- Disable_Console --
   ---------------------

   procedure Disable_Console is
   begin
      null;    --  Enabled := False;
   end Disable_Console;

   ---------------------
   -- Disable_Display --
   ---------------------

   procedure Disable_Display is
   begin
      Display_Enabled := False;
   end Disable_Display;

   --------------------
   -- Enable_Display --
   --------------------

   procedure Enable_Display is
   begin
      Display_Enabled := True;
   end Enable_Display;

   ------------------------
   -- Enable_Serial_Port --
   ------------------------

   procedure Enable_Serial_Port (Base : Word_16) is
   begin
      Rose.Arch.Outb (Base + 1, 16#00#);  --  no interrupts
      Rose.Arch.Outb (Base + 3, 16#80#);  --  divisor latch on
      Rose.Arch.Outb (Base + 0, 16#01#);  --  divisor 1: 115200
      Rose.Arch.Outb (Base + 1, 16#00#);
      Rose.Arch.Outb (Base + 3, 16#03#);  --  8N1, divisor latch off
      Rose.Arch.Outb (Base + 2, 16#C7#);  --  FIFO on and cleared
      Rose.Arch.Outb (Base + 1, 16#00#);
   end Enable_Serial_Port;

   ---------------------
   -- Handle_Keyboard --
   ---------------------

   procedure Handle_Keyboard
     (Scan_Code : Rose.Words.Word_32)
   is
   begin
      Put (Character'Val (Scan_Code + 32));
   end Handle_Keyboard;

   ---------------
   -- Hex_Digit --
   ---------------

   function Hex_Digit (N : Word_32) return Character is
   begin
      if N < 10 then
         return Character'Val (N + 48);
      else
         return Character'Val (N + 55);
      end if;
   end Hex_Digit;

   ------------------------
   -- Initialise_Console --
   ------------------------

   procedure Init_Boot_Console is
   begin
      if Rose.Multiboot.Has_Graphics_Framebuffer then
         Display_Enabled := False;
         Status_Enabled := False;
      end if;

      Terminal_Line := 0;
      Terminal_Column := 0;
      Clear;
      Console.Put_Line (Rose.Build.Full_Name);
      Status_Chars :=
        "Rose -'-,-{@        "
        & "                    "
        & "                    "
        & "                    ";
      Status_Colours :=
        (1 .. 4 => 16#0500# + Status_Background,
         6 .. 11 => 16#0200# + Status_Background,
         12 => 16#0400# + Status_Background,
         others => Status_Foreground + Status_Background);

      Status_Line ("starting ...", 0, 0, 0, 0, 0, 0, 0, 0);

   end Init_Boot_Console;

   -----------------------
   -- Init_Serial_Ports --
   -----------------------

   procedure Init_Serial_Ports is
   begin
      Enable_Serial_Port (COM1);
      Enable_Serial_Port (COM2);
   end Init_Serial_Ports;

   -------------
   -- Move_To --
   -------------

   procedure Move_To (Row, Column : Positive) is
   begin
      Terminal_Line := Row - 1;
      Terminal_Column := Column - 1;
      Update_Cursor;
   end Move_To;

   --------------
   -- New_Line --
   --------------

   procedure New_Line is
   begin
      if Enabled then
         if Serial_Port_Enabled then
            Put_Serial_Port (Character'Val (10));
         end if;
         if Display_Enabled then
            Terminal_Line := Terminal_Line + 1;
            Terminal_Column := 0;
            Scroll;
         end if;
      end if;
   end New_Line;

   ---------
   -- Put --
   ---------

   procedure Put (Text : String) is
   begin
      Put_String (Text, True);
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Ch : Character) is
      Offset : constant Natural := Current_Offset;
   begin
      if Enabled then
         if Serial_Port_Enabled then
            if Character'Pos (Ch) in 32 .. 127 then
               Put_Serial_Port (Ch);
            else
               Put_Serial_Port ('[');
               Put_Serial_Port
                 (Hex_Digit (Character'Pos (Ch) / 256 mod 256));
               Put_Serial_Port
                 (Hex_Digit (Character'Pos (Ch) mod 256));
               Put_Serial_Port (']');
            end if;
         end if;
         if Display_Enabled then
            Console_Memory (Offset) := Current_Colour + Character'Pos (Ch);
            Update_Cursor_Position (Offset + 1);
         end if;
      end if;
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (X : Natural) is
      Buffer : String (1 .. 16);
      Start  : Natural := Buffer'Last + 1;
      It     : Natural := X;
   begin
      if It = 0 then
         Put ('0');
      else
         while It > 0 loop
            exit when Start = 1;
            Start := Start - 1;
            Buffer (Start) := Character'Val (It mod 10 + 48);
            It := It / 10;
         end loop;
         Put (Buffer (Start .. Buffer'Last));
      end if;
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (X : Word_8) is
   begin
      Put (Hex_Digit (Word_32 (X / 16)));
      Put (Hex_Digit (Word_32 (X mod 16)));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Item : Word_16) is
   begin
      Put (Word_8 (Item / 256));
      Put (Word_8 (Item mod 256));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Item : Word) is
   begin
      if Word'Size > 32 then
         Put (Word_64 (Item));
      else
         Put (Word_32 (Item));
      end if;
   end Put;

   procedure Put (Item : Word_32) is
      N : Word_32 := Item;
      T : Word_32;
      Buffer : String (1 .. 9);
   begin
      for I in reverse 1 .. 9 loop
         if I = 5 then
            Buffer (I) := '_';
         else
            T := N mod 16;
            N := N / 16;
            if T > 9 then
               Buffer (I) := Character'Val (T - 10 + 65);
            else
               Buffer (I) := Character'Val (48 + T);
            end if;
         end if;
      end loop;
      Put (Buffer);
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Item : Word_64) is
   begin
      Put (Word_32 (Item / 2 ** 32));
      Put ("_");
      Put (Word_32 (Item mod 2 ** 32));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Cap : Rose.Capabilities.Capability) is
   begin
      Put ("cap-");
      Put (Rose.Words.Word_8 (Cap));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Object : Rose.Objects.Object_Id) is
      use Rose.Objects;
   begin
      Put (Word_32 (Object / 2 ** 32));
      Put ("_");
      Put (Word_32 (Object mod 2 ** 32));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Endpoint : Rose.Objects.Endpoint_Id) is
   begin
      Put (Rose.Objects.Object_Id (Endpoint));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Addr : System.Address) is
   begin
      Put (Word (System.Storage_Elements.To_Integer (Addr)));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Addr : Physical_Address) is
   begin
      Put (Word (Addr));
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Addr : Virtual_Address) is
      N1, N2, N3 : Word_32;
      Buffer : String (1 .. 12);
   begin
      N3 := Word_32 (Addr mod 4096);
      N2 := Word_32 (Addr / 4096 mod 1024);
      N1 := Word_32 (Addr / 4096 / 1024);

      Buffer (1) := Hex_Digit (N1 / 256);
      Buffer (2) := Hex_Digit (N1 / 16 mod 16);
      Buffer (3) := Hex_Digit (N1 mod 16);

      Buffer (4) := ':';

      Buffer (5) := Hex_Digit (N2 / 256);
      Buffer (6) := Hex_Digit (N2 / 16 mod 16);
      Buffer (7) := Hex_Digit (N2 mod 16);

      Buffer (8) := ':';

      Buffer (9)  := Hex_Digit (N3 / 4096);
      Buffer (10) := Hex_Digit (N3 mod 4096 / 256);
      Buffer (11) := Hex_Digit (N3 mod 256 / 16);
      Buffer (12) := Hex_Digit (N3 mod 16);

      Put (Buffer);
   end Put;

   ---------
   -- Put --
   ---------

   procedure Put (Item : System.Storage_Elements.Storage_Array) is
      Offset : Word_16 := 0;
   begin
      for X of Item loop
         if Offset mod 16 = 0 then
            Put (Offset);
            Put (":");
         end if;
         Put (" ");
         Put (Word_8 (X));
         Offset := Offset + 1;
         if Offset mod 16 = 0 then
            New_Line;
         end if;
      end loop;

      if Offset mod 16 /= 0 then
         New_Line;
      end if;
   end Put;

   --------------
   -- Put_Flag --
   --------------

   procedure Put_Flag (Name   : String;
                       Value  : Boolean)
   is
   begin
      Put (Name);
      Put (": ");
      Put (if Value then "yes" else "no");
      New_Line;
   end Put_Flag;

   --------------
   -- Put_Line --
   --------------

   procedure Put_Line (Text : String) is
   begin
      Put_String (Text, False);
      New_Line;
   end Put_Line;

   ---------------------
   -- Put_Serial_Port --
   ---------------------

   procedure Put_Serial_Port (Ch : Character) is
      Flag : Word_8;
   begin
      if Serial_Start_Of_Line then
         Serial_Start_Of_Line := False;
         Put_Serial_Time_Stamp;
      end if;

      loop
         Flag := Rose.Arch.Inb (Serial_Port + 5);
         exit when (Flag and 16#20#) /= 0;
      end loop;
      Rose.Arch.Outb (Serial_Port, Character'Pos (Ch));

      Serial_Start_Of_Line := Ch = Character'Val (10);

   end Put_Serial_Port;

   ---------------------------
   -- Put_Serial_Time_Stamp --
   ---------------------------

   procedure Put_Serial_Time_Stamp is
      S : String (1 .. 10);
      X : Word := Rose.Kernel.Clock.Current_Ticks;
   begin
      for Ch of reverse S loop
         Ch := Character'Val (X mod 10 + 48);
         X := X / 10;
      end loop;
      Put_Serial_Port ('[');
      for Ch of S loop
         Put_Serial_Port (Ch);
      end loop;
      Put_Serial_Port (']');
      Put_Serial_Port (' ');
   end Put_Serial_Time_Stamp;

   ----------------
   -- Put_String --
   ----------------

   procedure Put_String (Text   : String;
                         Update : Boolean)
   is
      Offset : Natural := Current_Offset;
   begin
      if Enabled then
         if Serial_Port_Enabled then
            for Ch of Text loop
               Put_Serial_Port (Ch);
            end loop;
         end if;
         if Display_Enabled then
            for I in Text'Range loop
               Console_Memory (Offset) :=
                 Current_Colour + Character'Pos (Text (I));
               Offset := Offset + 1;
            end loop;
            if Update then
               Update_Cursor_Position (Offset);
            end if;
         end if;
      end if;
   end Put_String;

   ------------
   -- Scroll --
   ------------

   procedure Scroll is
   begin
      if Enabled and then Display_Enabled then
         while Terminal_Line >= Num_Lines loop
            Console_Memory (0 .. (Num_Lines - 1) * Num_Columns - 1) :=
              Console_Memory (Num_Columns .. Num_Lines * Num_Columns - 1);
            Console_Memory ((Num_Lines - 1) * Num_Columns ..
                              Num_Lines * Num_Columns - 1) :=
                (others => 16#0720#);

            Terminal_Line := Terminal_Line - 1;
         end loop;
         Update_Cursor;
      end if;
   end Scroll;

   ----------------
   -- Show_Stack --
   ----------------

   procedure Show_Stack (EIP, CS, PSW, ESP, SS : Word_32) is
   begin
      Put ("EIP   ");
      Put (EIP);
      New_Line;
      Put ("CS    ");
      Put (CS);
      New_Line;
      Put ("PSW   ");
      Put (PSW);
      New_Line;
      Put ("ESP   ");
      Put (ESP);
      New_Line;
      Put ("SS    ");
      Put (SS);
      New_Line;
      if False then
         declare
            Addr : constant System.Address :=
                     System'To_Address (EIP);
            Code : System.Storage_Elements.Storage_Array (1 .. 16);
            for Code'Address use Addr;
            pragma Import (Ada, Code);
         begin
            Put ("Code:");
            for Element of Code loop
               Put (" ");
               Put (Rose.Words.Word_8 (Element));
            end loop;
            New_Line;
         end;
      end if;
   end Show_Stack;

   -----------------
   -- Status_Line --
   -----------------

   procedure Status_Line
     (Current_Process : String;
      Current_Ticks   : Rose.Words.Word;
      Page_Faults     : Natural;
      Store_Reads     : Natural;
      Dirty_Pages     : Natural;
      Mem_Allocated   : Rose.Addresses.Physical_Bytes;
      Mem_Available   : Rose.Addresses.Physical_Bytes;
      Heap_Allocated  : Rose.Addresses.Physical_Bytes;
      Heap_Available  : Rose.Addresses.Physical_Bytes)
   is

      Last : Positive := 6;

      Acc         : Word_32 := Word_32 (Current_Ticks / 100);
      Time_Image  : String (1 .. 8);

      procedure Put_Status (Ch : Character);

      procedure Put_Status (S : String; Width : Positive := 1);
      procedure Put_Status (X : Natural);
      procedure Put_Status (X : Rose.Addresses.Physical_Bytes);

      ----------------
      -- Put_Status --
      ----------------

      procedure Put_Status (Ch : Character) is
      begin
         if Last <= Status_Chars'Last then
            Status_Chars (Last) := Ch;
            Last := Last + 1;
         end if;
      end Put_Status;

      ----------------
      -- Put_Status --
      ----------------

      procedure Put_Status (S : String; Width : Positive := 1) is
      begin
         for Ch of S loop
            Put_Status (Ch);
         end loop;

         for I in 1 .. Width - S'Length loop
            Put_Status (' ');
         end loop;
      end Put_Status;

      ----------------
      -- Put_Status --
      ----------------

      procedure Put_Status (X : Natural) is
         Image : String (1 .. 10);
         Start : Natural := Image'Last + 1;
         It    : Natural := X;
         Scale : Character := ' ';
      begin

         if X = 0 then
            Put_Status ('0');
            return;
         end if;

         if It > 2 ** 26 then
            It := It / 2 ** 20;
            Scale := 'M';
         elsif It > 2 ** 16 then
            It := It / 2 ** 10;
            Scale := 'K';
         end if;

         while It > 0 loop
            Start := Start - 1;
            Image (Start) := Character'Val (It mod 10 + 48);
            It := It / 10;
         end loop;

         Put_Status (Image (Start .. Image'Last));
         if Scale /= ' ' then
            Put_Status (Scale);
         end if;

      end Put_Status;

      ----------------
      -- Put_Status --
      ----------------

      procedure Put_Status (X : Rose.Addresses.Physical_Bytes) is
      begin
         Put_Status (Natural (X));
      end Put_Status;

   begin

      Status_Chars := Base_Status_Chars;

      Time_Image (8) := Character'Val (Acc mod 10 + 48);
      Acc := Acc / 10;
      Time_Image (7) := Character'Val (Acc mod 6 + 48);
      Acc := Acc / 6;
      Time_Image (6) := ':';
      Time_Image (5) := Character'Val (Acc mod 10 + 48);
      Acc := Acc / 10;
      Time_Image (4) := Character'Val (Acc mod 6 + 48);
      Acc := Acc / 6;
      Time_Image (3) := ':';
      Time_Image (2) := Character'Val (Acc mod 10 + 48);
      Acc := Acc / 10;
      Time_Image (1) := Character'Val (Acc mod 10 + 48);

      Put_Status ("kmem: ");
      Put_Status (Natural (Heap_Allocated));
      Put_Status ("/");
      Put_Status (Heap_Allocated + Heap_Available);

      Put_Status (" mem: ");
      Put_Status (Mem_Allocated);
      Put_Status ("/");
      Put_Status (Mem_Allocated + Mem_Available);

      Put_Status (" ");
      Put_Status (Current_Process, 12);

      Put_Status (Page_Faults);
      Put_Status (" ");
      Put_Status (Store_Reads);
      Put_Status (" ");
      Put_Status (Dirty_Pages);

      Status_Chars (Status_Chars'Last - Time_Image'Length
                    .. Status_Chars'Last - 1)
        := Time_Image;

      if Status_Enabled then
         for I in Status_Chars'Range loop
            Status_Memory (I) :=
              Status_Colours (I) + Character'Pos (Status_Chars (I));
         end loop;
      end if;

   end Status_Line;

   -------------------
   -- Update_Cursor --
   -------------------

   procedure Update_Cursor is
      Position    : constant Natural :=
        (Terminal_Line + 1) * Num_Columns + Terminal_Column;
   begin
      Rose.Arch.Outb (16#03D4#, 16#0E#);
      Rose.Arch.Outb (16#03D5#, Word_8 (Position / 256 mod 256));
      Rose.Arch.Outb (16#03D4#, 16#0F#);
      Rose.Arch.Outb (16#03D5#, Word_8 (Position mod 256));
   end Update_Cursor;

   ----------------------------
   -- Update_Cursor_Position --
   ----------------------------

   procedure Update_Cursor_Position (Offset : Natural) is
   begin
      Terminal_Line := Offset / Num_Columns;
      Terminal_Column := Offset mod Num_Columns;
      Scroll;
   end Update_Cursor_Position;

end Rose.Boot.Console;
