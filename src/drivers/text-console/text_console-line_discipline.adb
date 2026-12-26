with System.Storage_Elements;

with Rose.Trace;
with Rose.Unsaved_Memory;

with Rose.UTF_8;

package body Text_Console.Line_Discipline is

   use System.Storage_Elements;
   use type Rose.Keys.Key_Code;

   EOT : constant Storage_Element := 4;
   ETX : constant Storage_Element := 3;
   BS  : constant Storage_Element := 8;
   HT  : constant Storage_Element := 9;
   LF  : constant Storage_Element := 10;
   NAK : constant Storage_Element := 21;
   ETB : constant Storage_Element := 23;
   DEL : constant Storage_Element := 127;

   Line_Editing : Boolean := True;

   Input_Size : constant := 4096;

   Max_Keys : constant := 256;

   type Key_Press is
      record
         Key       : Rose.Keys.Key_Code := 0;
         Modifiers : Rose.Keys.Modifier_Set := 0;
      end record;

   type Key_Index is mod Max_Keys;

   type Key_Array is array (Key_Index) of Key_Press;

   type Typed_Input is
      record
         Buffer : Storage_Array (1 .. Input_Size);
         Keys   : Key_Array;
      end record;
   --  What has been typed and not read. It is in memory that checkpoints
   --  don't save (#1132): the console is persistent, and a checkpoint
   --  can come while a password is being typed. Restore drops what was
   --  typed anyway (#523).

   Typed : Typed_Input
     with Import,
          Address =>
            Rose.Unsaved_Memory.Allocate
              (Typed_Input'Max_Size_In_Storage_Elements);
   --  Imported, so that it isn't initialized: unsaved memory starts as
   --  zeros, which are its default values.

   Input_Buffer : Storage_Array renames Typed.Buffer;
   Input_Last   : Storage_Count := 0;
   Line_Start   : Storage_Count := 0;
   --  Input_Buffer (1 .. Line_Start) are the lines that are complete and
   --  haven't been read, and Input_Buffer (Line_Start + 1 .. Input_Last)
   --  is the line being typed.

   End_Of_File  : Boolean := False;
   --  An end of file that hasn't been read yet (ADR 0011, section 3).

   Echo_Input   : Boolean := True;

   Keys       : Key_Array renames Typed.Keys;
   First_Key  : Key_Index := 0;
   Key_Count  : Natural range 0 .. Max_Keys := 0;
   --  The keys typed with line editing off that haven't been read, from
   --  Keys (First_Key). A key that is typed when it is full is dropped.

   function Is_ASCII (Key : Rose.Keys.Key_Code) return Boolean
   is (Key < 128);

   function Is_Text (Key : Rose.Keys.Key_Code) return Boolean
   is (Key >= 16#A0# and then Rose.UTF_8.Is_Character (Natural (Key)));
   --  Key is a character beyond ASCII that can be typed: not a C1
   --  control, a surrogate, or a named key (#742).

   function Is_Character (Key : Rose.Keys.Key_Code) return Boolean
   is (Is_ASCII (Key) or else Is_Text (Key));
   --  Key is a character, which a Read gives in UTF-8.

   function Is_Continuation (Element : Storage_Element) return Boolean
   is (Element in 16#80# .. 16#BF#);
   --  Element continues a character of more than one byte in UTF-8.

   procedure Append (Element : Storage_Element);
   --  Add Element to the line being typed, and echo it.

   procedure Append_Text (Key : Rose.Keys.Key_Code)
     with Pre => Is_Text (Key);
   --  Add the character Key to the line being typed, in UTF-8, and echo
   --  it, if all of its bytes fit.

   procedure Truncate (Last : Storage_Count);
   --  Drop the input after Input_Buffer (Last), and clear it, so that
   --  nothing past Input_Last is ever kept (#1059).

   procedure Forget_First_Key;
   --  Drop the first key typed with line editing off, and clear it.

   procedure Echo (Text : String);

   procedure Edit_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set);
   --  Take in Key with line editing on: add it to the line being typed,
   --  and echo it, or act on it if it is a control character.

   procedure Rub_Out;
   --  Remove the last character of the line being typed, all of its
   --  bytes, and erase it from the screen.

   procedure Drop_Input;
   --  Clear what was typed and not read: the lines, the line being typed,
   --  an end of file, and the keys.

   ------------
   -- Append --
   ------------

   procedure Append (Element : Storage_Element) is
   begin
      if Input_Last < Input_Buffer'Last then
         Input_Last := Input_Last + 1;
         Input_Buffer (Input_Last) := Element;
         Echo ((1 => Character'Val (Element)));
      end if;

      if Element = LF or else Input_Last = Input_Buffer'Last then
         Line_Start := Input_Last;
      end if;
   end Append;

   -----------------
   -- Append_Text --
   -----------------

   procedure Append_Text (Key : Rose.Keys.Key_Code) is
      Text : constant String :=
        Rose.UTF_8.Encode (Rose.UTF_8.Code_Point (Key));
   begin
      if Input_Last + Text'Length <= Input_Buffer'Last then
         for Ch of Text loop
            Append (Character'Pos (Ch));
         end loop;
      end if;
   end Append_Text;

   -------------------
   -- Discard_Input --
   -------------------

   procedure Discard_Input is
      Typed_Bytes : Storage_Array
        (1 .. Typed_Input'Max_Size_In_Storage_Elements)
        with Import, Address => Typed'Address;
   begin
      --  After a restore, unsaved memory is zeros again. Anything else
      --  was saved by a checkpoint, which is what #1132 stops.

      if (for some Byte of Typed_Bytes => Byte /= 0) then
         Rose.Trace.Event ("console: typed input was saved");
      end if;

      Drop_Input;
   end Discard_Input;

   ----------------
   -- Drop_Input --
   ----------------

   procedure Drop_Input is
   begin
      Input_Buffer (1 .. Input_Last) := (others => 0);
      Input_Last := 0;
      Line_Start := 0;
      End_Of_File := False;

      Keys := (others => <>);
      First_Key := 0;
      Key_Count := 0;
   end Drop_Input;

   ----------
   -- Echo --
   ----------

   procedure Echo (Text : String) is
   begin
      if Echo_Input then
         Put (Text);
      end if;
   end Echo;

   -------------
   -- Echoing --
   -------------

   function Echoing return Boolean is (Echo_Input);

   --------------
   -- Edit_Key --
   --------------

   procedure Edit_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set)
   is
   begin
      --  Line editing builds lines of UTF-8 from characters (#742).
      --  Named keys and keys typed with Alt are ignored.

      if not Is_Character (Key)
        or else (Modifiers and Rose.Keys.Alt) /= 0
      then
         return;
      end if;

      if Is_Text (Key) then
         Append_Text (Key);
         return;
      end if;

      declare
         Element : constant Storage_Element := Storage_Element (Key);
      begin
         case Element is
            when LF | HT | 32 .. 126 =>
               Append (Element);

            when BS | DEL =>
               Rub_Out;

            when NAK =>
               while Input_Last > Line_Start loop
                  Rub_Out;
               end loop;

            when ETB =>
               while Input_Last > Line_Start
                 and then Input_Buffer (Input_Last) = Character'Pos (' ')
               loop
                  Rub_Out;
               end loop;
               while Input_Last > Line_Start
                 and then Input_Buffer (Input_Last) /= Character'Pos (' ')
               loop
                  Rub_Out;
               end loop;

            when ETX =>

               --  Discard the line, and send Interrupt to the job that
               --  reads (ADR 0006, #1076).

               Truncate (Line_Start);
               Echo ("^C" & Character'Val (10));
               if Interrupt then
                  null;
               end if;

            when EOT =>

               --  End of file (ADR 0011, section 2). A line that is
               --  partly typed is returned without a line break, and a
               --  second Ctrl-D then ends the input.

               if Input_Last = Line_Start then
                  End_Of_File := True;
               end if;
               Line_Start := Input_Last;

            when others =>

               --  Other control characters, including Escape, and Ctrl-Z
               --  until ADR 0006 gives it Stop, are ignored.

               null;
         end case;
      end;
   end Edit_Key;

   -------------
   -- Editing --
   -------------

   function Editing return Boolean is (Line_Editing);

   ---------------
   -- End_Input --
   ---------------

   procedure End_Input is
   begin
      Drop_Input;
      if Line_Editing then
         End_Of_File := True;
      else
         Keys (First_Key) := (Rose.Keys.Key_Code (EOT), 0);
         Key_Count := 1;
      end if;
   end End_Input;

   ----------------------
   -- Forget_First_Key --
   ----------------------

   procedure Forget_First_Key is
   begin
      Keys (First_Key) := (others => <>);
      First_Key := First_Key + 1;
      Key_Count := Key_Count - 1;
   end Forget_First_Key;

   ---------------
   -- Key_Ready --
   ---------------

   function Key_Ready return Boolean is
   begin
      return not Line_Editing and then Key_Count > 0;
   end Key_Ready;

   ------------
   -- On_Key --
   ------------

   procedure On_Key
     (Key       : Rose.Keys.Key_Code;
      Modifiers : Rose.Keys.Modifier_Set)
   is
   begin
      if not Line_Editing then

         --  Ctrl-C is a key only for a program that ignores Interrupt,
         --  such as kilo, or when no one is to be sent it, as when the
         --  terminal front end reads a line: otherwise it interrupts the
         --  program that has the terminal (#1579).

         if Key = Rose.Keys.Key_Code (ETX) and then Interrupt then
            return;
         end if;

         if Key_Count < Max_Keys then
            Keys (First_Key + Key_Index (Key_Count)) := (Key, Modifiers);
            Key_Count := Key_Count + 1;
         end if;
         return;
      end if;

      Edit_Key (Key, Modifiers);
   end On_Key;

   ----------------
   -- Read_State --
   ----------------

   procedure Read_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Boolean'Read (Stream, Line_Editing);
      Boolean'Read (Stream, Echo_Input);
   end Read_State;

   -----------
   -- Ready --
   -----------

   function Ready return Boolean is
   begin
      if Line_Editing then
         return Line_Start > 0 or else End_Of_File;
      else
         for I in 0 .. Key_Count - 1 loop
            if Is_Character (Keys (First_Key + Key_Index (I)).Key) then
               return True;
            end if;
         end loop;
         return False;
      end if;
   end Ready;

   -------------
   -- Rub_Out --
   -------------

   procedure Rub_Out is
      First : Storage_Count := Input_Last;
      --  The first byte of the last character.
   begin
      if Input_Last > Line_Start then
         while First > Line_Start + 1
           and then Is_Continuation (Input_Buffer (First))
         loop
            First := First - 1;
         end loop;
         Truncate (First - 1);
         Echo ((Character'Val (BS), ' ', Character'Val (BS)));
      end if;
   end Rub_Out;

   --------------
   -- Set_Echo --
   --------------

   procedure Set_Echo (Enabled : Boolean) is
   begin
      Echo_Input := Enabled;
   end Set_Echo;

   -----------------
   -- Set_Editing --
   -----------------

   procedure Set_Editing (Enabled : Boolean) is

      Decoder : Rose.UTF_8.Decoder;

      procedure Queue (Element : Storage_Element);
      --  Add the character that Element ends to the keys, as the key
      --  that typed it. What was typed is UTF-8 (#742).

      procedure Queue_Key (Code : Rose.UTF_8.Code_Point);

      -----------
      -- Queue --
      -----------

      procedure Queue (Element : Storage_Element) is
         First, Second : Rose.UTF_8.Code_Point;
         Count         : Rose.UTF_8.Output_Count;
      begin
         Rose.UTF_8.Feed
           (Decoder, Character'Val (Element), First, Second, Count);
         if Count >= 1 then
            Queue_Key (First);
         end if;
         if Count = 2 then
            Queue_Key (Second);
         end if;
      end Queue;

      ---------------
      -- Queue_Key --
      ---------------

      procedure Queue_Key (Code : Rose.UTF_8.Code_Point) is
      begin
         if Key_Count < Max_Keys then
            Keys (First_Key + Key_Index (Key_Count)) :=
              (Rose.Keys.Key_Code (Code), 0);
            Key_Count := Key_Count + 1;
         end if;
      end Queue_Key;

   begin
      if Enabled and then not Line_Editing then

         --  What was typed with line editing off and not read becomes
         --  the line being typed, in order, as if it were typed now
         --  (#2284). A front end's line editor turns line editing on for
         --  the command it runs as soon as it has read a line, and what
         --  was typed after that line is the start of the next. A Ctrl-C
         --  was kept as a key only because it reached no one (#1579):
         --  sent now, it would interrupt the command that is starting,
         --  so it is dropped.

         while Key_Count > 0 loop
            declare
               Press : constant Key_Press := Keys (First_Key);
            begin
               Forget_First_Key;
               if Press.Key /= Rose.Keys.Key_Code (ETX) then
                  Edit_Key (Press.Key, Press.Modifiers);
               end if;
            end;
         end loop;

      elsif not Enabled and then Line_Editing then

         --  What was typed ahead, while a command ran with line editing
         --  on, becomes keys for the program that turns it off, such as
         --  a front end's line editor, in the order it was typed (#1576).
         --  The line being typed is erased from the screen, because that
         --  program echoes its keys itself. Lines that are complete stay
         --  on the screen, and are echoed again when they are read.

         for Index in 1 .. Line_Start loop
            Queue (Input_Buffer (Index));
         end loop;
         if End_Of_File then
            Queue (EOT);
            End_Of_File := False;
         end if;
         for Index in Line_Start + 1 .. Input_Last loop
            Queue (Input_Buffer (Index));
         end loop;

         while Input_Last > Line_Start loop
            Rub_Out;
         end loop;
         Truncate (0);
         Line_Start := 0;
      end if;
      Line_Editing := Enabled;
   end Set_Editing;

   ----------
   -- Take --
   ----------

   procedure Take
     (Buffer : out Ada.Streams.Stream_Element_Array;
      Last   : out Ada.Streams.Stream_Element_Offset)
   is
      use type Ada.Streams.Stream_Element_Offset;
   begin
      Last := Buffer'First - 1;

      if not Line_Editing then
         while Key_Count > 0 and then Last < Buffer'Last loop
            declare
               Key : constant Rose.Keys.Key_Code := Keys (First_Key).Key;
            begin
               if Is_Character (Key) then
                  declare
                     Text : constant String :=
                       Rose.UTF_8.Encode (Rose.UTF_8.Code_Point (Key));
                  begin
                     exit when Last + Text'Length > Buffer'Last;
                     for Ch of Text loop
                        Last := Last + 1;
                        Buffer (Last) :=
                          Ada.Streams.Stream_Element (Character'Pos (Ch));
                     end loop;
                  end;
               end if;
               Forget_First_Key;
            end;
         end loop;
      elsif Line_Start > 0 then
         declare
            Count  : constant Storage_Count :=
                       Storage_Count'Min (Buffer'Length, Line_Start);
            Target : Storage_Array (1 .. Count)
              with Import, Address => Buffer'Address;
            --  The start of Buffer, as the line is kept.
         begin
            Last :=
              Buffer'First + Ada.Streams.Stream_Element_Offset (Count) - 1;
            Target := Input_Buffer (1 .. Count);
            Input_Buffer (1 .. Input_Last - Count) :=
              Input_Buffer (Count + 1 .. Input_Last);
            Line_Start := Line_Start - Count;
            Truncate (Input_Last - Count);
         end;
      else

         --  A Read that returns nothing is the end of the stream.

         End_Of_File := False;
      end if;
   end Take;

   --------------
   -- Take_Key --
   --------------

   procedure Take_Key
     (Key       : out Rose.Keys.Key_Code;
      Modifiers : out Rose.Keys.Modifier_Set)
   is
   begin
      Key := Keys (First_Key).Key;
      Modifiers := Keys (First_Key).Modifiers;
      Forget_First_Key;
   end Take_Key;

   --------------
   -- Truncate --
   --------------

   procedure Truncate (Last : Storage_Count) is
   begin
      Input_Buffer (Last + 1 .. Input_Last) := (others => 0);
      Input_Last := Last;
   end Truncate;

   -----------------
   -- Write_State --
   -----------------

   procedure Write_State
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class)
   is
   begin
      Boolean'Write (Stream, Line_Editing);
      Boolean'Write (Stream, Echo_Input);
   end Write_State;

end Text_Console.Line_Discipline;
