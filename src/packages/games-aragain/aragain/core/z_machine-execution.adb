with Ada.Exceptions;

with Z_Machine.Dictionary;
with Z_Machine.Objects;
with Z_Machine.Text;

package body Z_Machine.Execution is

   use Z_Machine.Memory;
   use Z_Machine.Objects;

   type Operand_Array is array (1 .. 4) of Word;
   subtype Operand_Count is Natural range 0 .. 4;

   type Operand_Kind is range 0 .. 3;
   Large_Constant : constant Operand_Kind := 0;
   Small_Constant : constant Operand_Kind := 1;
   Variable       : constant Operand_Kind := 2;
   --  Operand types (standard, section 4.2). 3 is "omitted".

   Type_Divisors : constant array (1 .. 4) of Byte := (64, 16, 4, 1);
   --  Where each operand's type is in a byte of types, the first in the
   --  top two bits. This is a table, not 4 ** (4 - I), because the
   --  userland run-time system has no exponentiation of modular types.

   procedure Branch
     (M         : in out Machine;
      Condition : Boolean);
   --  Read the branch data after an instruction, and branch if Condition
   --  is what it asks for (standard, section 4.7).

   procedure Call
     (M              : in out Machine;
      Operands       : Operand_Array;
      Count          : Operand_Count;
      Store_Variable : Byte);
   --  Call the routine at the packed address Operands (1), with the rest
   --  as its arguments. Its result goes to Store_Variable.

   procedure Execute_One_Op
     (M       : in out Machine;
      Screen  : in out Z_Machine.IO.Screen'Class;
      Number  : Natural;
      Operand : Word);

   procedure Execute_Two_Op
     (M        : in out Machine;
      Screen   : in out Z_Machine.IO.Screen'Class;
      Number   : Natural;
      Operands : Operand_Array;
      Count    : Operand_Count);

   procedure Execute_Var_Op
     (M        : in out Machine;
      Screen   : in out Z_Machine.IO.Screen'Class;
      Number   : Natural;
      Operands : Operand_Array;
      Count    : Operand_Count);

   procedure Execute_Zero_Op
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Number : Natural);

   function Fetch_Byte (M : in out Machine) return Byte;
   --  The byte at the PC, which moves on past it.

   function Fetch_Word (M : in out Machine) return Word;
   --  The word at the PC, which moves on past it.

   procedure Fetch_Operand
     (M     : in out Machine;
      Kind  : Operand_Kind;
      Value : out Word)
     with Pre => Kind < 3;
   --  The next operand, which is of type Kind.

   function Get_Global
     (M      : Machine;
      Number : Natural)
      return Word;
   --  Global variable Number, from 0.

   function Get_Variable
     (M        : in out Machine;
      Variable : Byte)
      return Word;
   --  Variable 0 pops the stack (standard, section 6.3).

   procedure Illegal
     (Form   : String;
      Number : Natural)
     with No_Return;
   --  Raise Machine_Error for an opcode that version 3 doesn't have.

   function Object (Value : Word) return Object_Number;
   function Attribute (Value : Word) return Attribute_Number;
   function Property
     (Value        : Word;
      Zero_Allowed : Boolean := False)
      return Property_Number;
   --  Value as an object, attribute or property number. Each raises
   --  Machine_Error if Value is out of range. Property 0 is only allowed
   --  where Zero_Allowed says so: get_next_prop asks for the first
   --  property with it.

   function Peek_Variable
     (M        : Machine;
      Variable : Byte)
      return Word;
   --  Read Variable as the opcodes that name a variable by number do:
   --  variable 0 is the top of the stack, which isn't popped (standard,
   --  section 6.3.4).

   procedure Poke_Variable
     (M        : in out Machine;
      Variable : Byte;
      Value    : Word);
   --  Write Variable as the opcodes that name a variable by number do:
   --  variable 0 replaces the top of the stack.

   procedure Print_Number
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Value  : Integer);

   procedure Print_String
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Start  : Address;
      Next   : out Address);
   --  Print the string at Start. Next is the address after it.

   procedure Put
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Code   : ZSCII);
   --  Write Code to the current output stream: the newest memory table if
   --  there is one, or else the screen if stream 1 is on.

   procedure Read_Command
     (M            : in out Machine;
      Screen       : in out Z_Machine.IO.Screen'Class;
      Text_Buffer  : Address;
      Parse_Buffer : Address);
   --  The read opcode (sread): show the status line, read a line into
   --  Text_Buffer in lower case, and tokenise it into Parse_Buffer.

   procedure Reset_Machine (M : in out Machine);
   --  Empty the stacks, start at the first instruction, and set the
   --  header bits the interpreter owns.

   procedure Restart (M : in out Machine);
   --  The restart opcode.

   procedure Return_From
     (M     : in out Machine;
      Value : Word);
   --  Return Value from the current routine.

   procedure Set_Variable
     (M        : in out Machine;
      Variable : Byte;
      Value    : Word);
   --  Variable 0 pushes onto the stack.

   procedure Show_Status
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class);

   procedure Step
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class);
   --  Decode and run one instruction (standard, section 4).

   procedure Store
     (M     : in out Machine;
      Value : Word);
   --  Read the store variable after an instruction and write Value to it.

   ---------------
   -- Attribute --
   ---------------

   function Attribute (Value : Word) return Attribute_Number is
   begin
      if Value > Word (Attribute_Number'Last) then
         raise Machine_Error with "attribute" & Word'Image (Value);
      end if;
      return Attribute_Number (Value);
   end Attribute;

   ------------
   -- Branch --
   ------------

   procedure Branch
     (M         : in out Machine;
      Condition : Boolean)
   is
      First   : constant Byte := Fetch_Byte (M);
      On_True : constant Boolean := (First and 16#80#) /= 0;
      Offset  : Integer := Integer (First and 16#3F#);
   begin
      if (First and 16#40#) = 0 then
         Offset := Offset * 256 + Integer (Fetch_Byte (M));
         if Offset >= 2 ** 13 then
            Offset := Offset - 2 ** 14;
         end if;
      end if;

      if Condition = On_True then
         if Offset = 0 then
            Return_From (M, 0);
         elsif Offset = 1 then
            Return_From (M, 1);
         else
            M.PC := Address (Integer (M.PC) + Offset - 2);
         end if;
      end if;
   end Branch;

   ----------
   -- Call --
   ----------

   procedure Call
     (M              : in out Machine;
      Operands       : Operand_Array;
      Count          : Operand_Count;
      Store_Variable : Byte)
   is
      Routine : constant Address := 2 * Address (Operands (1));
      Item    : Z_Machine.Stacks.Frame;
   begin
      if Routine = 0 then
         Set_Variable (M, Store_Variable, 0);
         return;
      end if;

      declare
         Locals : constant Byte := Get_Byte (M.Story, Routine);
      begin
         if Locals > 15 then
            raise Machine_Error with
              "a routine at " & Hex (Natural (Routine))
              & " with" & Byte'Image (Locals) & " locals";
         end if;
         Item.Local_Count := Z_Machine.Stacks.Local_Number (Locals);
      end;

      Item.Return_PC := M.PC;
      Item.Store_Variable := Store_Variable;
      for I in 1 .. Item.Local_Count loop
         Item.Locals (I) :=
           Get_Word (M.Story, Routine + 1 + 2 * Address (I - 1));
      end loop;
      for I in 2 .. Count loop
         if I - 1 <= Item.Local_Count then
            Item.Locals (I - 1) := Operands (I);
         end if;
      end loop;

      Z_Machine.Stacks.Push_Frame (M.Stack, Item);
      M.PC := Routine + 1 + 2 * Address (Item.Local_Count);
   end Call;

   --------------------
   -- Execute_One_Op --
   --------------------

   procedure Execute_One_Op
     (M       : in out Machine;
      Screen  : in out Z_Machine.IO.Screen'Class;
      Number  : Natural;
      Operand : Word)
   is
      Next : Address;
   begin
      case Number is
         when 0 =>
            Branch (M, Operand = 0);
         when 1 =>
            declare
               Result : constant Object_Number :=
                          Sibling (M.Story, Object (Operand));
            begin
               Store (M, Word (Result));
               Branch (M, Result /= 0);
            end;
         when 2 =>
            declare
               Result : constant Object_Number :=
                          Child (M.Story, Object (Operand));
            begin
               Store (M, Word (Result));
               Branch (M, Result /= 0);
            end;
         when 3 =>
            Store (M, Word (Parent (M.Story, Object (Operand))));
         when 4 =>
            Store (M, Word (Property_Length (M.Story, Address (Operand))));
         when 5 =>
            Poke_Variable
              (M, Byte (Operand mod 256),
               Peek_Variable (M, Byte (Operand mod 256)) + 1);
         when 6 =>
            Poke_Variable
              (M, Byte (Operand mod 256),
               Peek_Variable (M, Byte (Operand mod 256)) - 1);
         when 7 =>
            Print_String (M, Screen, Address (Operand), Next);
         when 9 =>
            Remove (M.Story, Object (Operand));
         when 10 =>
            declare
               Name : constant Address :=
                        Name_Address (M.Story, Object (Operand));
            begin
               if Name /= 0 then
                  Print_String (M, Screen, Name, Next);
               end if;
            end;
         when 11 =>
            Return_From (M, Operand);
         when 12 =>
            M.PC := Address (Integer (M.PC) + To_Integer (Operand) - 2);
         when 13 =>
            Print_String (M, Screen, 2 * Address (Operand), Next);
         when 14 =>
            Store (M, Peek_Variable (M, Byte (Operand mod 256)));
         when 15 =>
            Store (M, not Operand);
         when others =>
            Illegal ("1OP", Number);
      end case;
   end Execute_One_Op;

   --------------------
   -- Execute_Two_Op --
   --------------------

   procedure Execute_Two_Op
     (M        : in out Machine;
      Screen   : in out Z_Machine.IO.Screen'Class;
      Number   : Natural;
      Operands : Operand_Array;
      Count    : Operand_Count)
   is
      pragma Unreferenced (Screen);
      A : constant Word := Operands (1);
      B : constant Word := Operands (2);
   begin
      case Number is
         when 1 =>
            declare
               Equal : Boolean := False;
            begin
               for I in 2 .. Count loop
                  Equal := Equal or else Operands (I) = A;
               end loop;
               Branch (M, Equal);
            end;
         when 2 =>
            Branch (M, To_Integer (A) < To_Integer (B));
         when 3 =>
            Branch (M, To_Integer (A) > To_Integer (B));
         when 4 =>
            declare
               Value : constant Word :=
                         Peek_Variable (M, Byte (A mod 256)) - 1;
            begin
               Poke_Variable (M, Byte (A mod 256), Value);
               Branch (M, To_Integer (Value) < To_Integer (B));
            end;
         when 5 =>
            declare
               Value : constant Word :=
                         Peek_Variable (M, Byte (A mod 256)) + 1;
            begin
               Poke_Variable (M, Byte (A mod 256), Value);
               Branch (M, To_Integer (Value) > To_Integer (B));
            end;
         when 6 =>
            Branch (M, Word (Parent (M.Story, Object (A))) = B);
         when 7 =>
            Branch (M, (A and B) = B);
         when 8 =>
            Store (M, A or B);
         when 9 =>
            Store (M, A and B);
         when 10 =>
            Branch (M, Has_Attribute (M.Story, Object (A), Attribute (B)));
         when 11 =>
            Set_Attribute (M.Story, Object (A), Attribute (B), True);
         when 12 =>
            Set_Attribute (M.Story, Object (A), Attribute (B), False);
         when 13 =>
            Poke_Variable (M, Byte (A mod 256), B);
         when 14 =>
            Insert (M.Story, Object (A), Object (B));
         when 15 =>
            Store (M, Get_Word (M.Story, Address (A + 2 * B)));
         when 16 =>
            Store (M, Word (Get_Byte (M.Story, Address (A + B))));
         when 17 =>
            Store (M, Get_Property (M.Story, Object (A), Property (B)));
         when 18 =>
            Store (M, Word (Property_Address (M.Story, Object (A),
                                              Property (B))));
         when 19 =>
            Store (M, Word (Next_Property (M.Story, Object (A),
                                           Property (B, True))));
         when 20 =>
            Store (M, A + B);
         when 21 =>
            Store (M, A - B);
         when 22 =>
            Store (M, A * B);
         when 23 | 24 =>
            if B = 0 then
               raise Machine_Error with "division by zero";
            end if;
            Store (M, To_Word
                   (if Number = 23
                    then To_Integer (A) / To_Integer (B)
                    else To_Integer (A) rem To_Integer (B)));
         when others =>
            Illegal ("2OP", Number);
      end case;
   end Execute_Two_Op;

   --------------------
   -- Execute_Var_Op --
   --------------------

   procedure Execute_Var_Op
     (M        : in out Machine;
      Screen   : in out Z_Machine.IO.Screen'Class;
      Number   : Natural;
      Operands : Operand_Array;
      Count    : Operand_Count)
   is
      A : constant Word := Operands (1);
      B : constant Word := Operands (2);
      C : constant Word := Operands (3);
   begin
      case Number is
         when 0 =>
            declare
               Store_Variable : constant Byte := Fetch_Byte (M);
            begin
               Call (M, Operands, Count, Store_Variable);
            end;
         when 1 =>
            Set_Word (M.Story, Address (A + 2 * B), C);
         when 2 =>
            Set_Byte (M.Story, Address (A + B), Byte (C mod 256));
         when 3 =>
            Put_Property (M.Story, Object (A), Property (B), C);
         when 4 =>
            Read_Command (M, Screen, Address (A), Address (B));
         when 5 =>
            Put (M, Screen, ZSCII (A mod 1024));
         when 6 =>
            Print_Number (M, Screen, To_Integer (A));
         when 7 =>
            declare
               Limit : constant Integer := To_Integer (A);
               Value : Positive;
            begin
               if Limit > 0 then
                  Z_Machine.Random.Next (M.Generator, Limit, Value);
                  Store (M, Word (Value));
               else
                  if Limit < 0 then
                     Z_Machine.Random.Make_Predictable
                       (M.Generator, -Limit);
                  else
                     Z_Machine.Random.Make_Random (M.Generator);
                  end if;
                  Store (M, 0);
               end if;
            end;
         when 8 =>
            Z_Machine.Stacks.Push (M.Stack, A);
         when 9 =>
            declare
               Value : Word;
            begin
               Z_Machine.Stacks.Pop (M.Stack, Value);
               Poke_Variable (M, Byte (A mod 256), Value);
            end;
         when 10 =>
            Screen.Split_Window (Natural (A));
         when 11 =>
            Screen.Set_Window (if A = 0 then 0 else 1);
         when 19 =>
            case To_Integer (A) is
               when 1 =>
                  M.Screen_On := True;
               when -1 =>
                  M.Screen_On := False;
               when 3 =>
                  if M.Table_Count = Max_Tables then
                     raise Machine_Error with
                       "output stream 3 is nested too deeply";
                  end if;
                  M.Table_Count := M.Table_Count + 1;
                  M.Tables (M.Table_Count) := Address (B);
                  Set_Word (M.Story, Address (B), 0);
               when -3 =>
                  if M.Table_Count > 0 then
                     M.Table_Count := M.Table_Count - 1;
                  end if;
               when others =>
                  --  Stream 2, the transcript, and stream 4, the
                  --  commands, aren't kept.
                  null;
            end case;
         when 20 =>
            --  Only the keyboard is an input stream.
            null;
         when 21 =>
            Screen.Sound_Effect (Natural (A));
         when others =>
            Illegal ("VAR", Number);
      end case;
   end Execute_Var_Op;

   ---------------------
   -- Execute_Zero_Op --
   ---------------------

   procedure Execute_Zero_Op
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Number : Natural)
   is
      Next  : Address;
      Value : Word;
   begin
      case Number is
         when 0 =>
            Return_From (M, 1);
         when 1 =>
            Return_From (M, 0);
         when 2 =>
            Print_String (M, Screen, M.PC, Next);
            M.PC := Next;
         when 3 =>
            Print_String (M, Screen, M.PC, Next);
            M.PC := Next;
            Put (M, Screen, 13);
            Return_From (M, 1);
         when 4 =>
            null;
         when 5 =>
            --  The snapshot's PC is at save's branch data, so that
            --  restore can carry on from there, as a save that
            --  succeeded.
            Z_Machine.Snapshots.Take (M.Saved, M.Story, M.Stack, M.PC);
            Branch (M, True);
         when 6 =>
            if Z_Machine.Snapshots.Is_Taken (M.Saved) then
               declare
                  Kept : constant Byte :=
                           Get_Byte (M.Story, Header_Flags_2 + 1) and 3;
               begin
                  Z_Machine.Snapshots.Restore
                    (M.Saved, M.Story, M.Stack, M.PC);
                  Set_Byte (M.Story, Header_Flags_2 + 1,
                            (Get_Byte (M.Story, Header_Flags_2 + 1)
                             and not 3) or Kept);
               end;
               Branch (M, True);
            else
               Branch (M, False);
            end if;
         when 7 =>
            Restart (M);
         when 8 =>
            Z_Machine.Stacks.Pop (M.Stack, Value);
            Return_From (M, Value);
         when 9 =>
            Z_Machine.Stacks.Pop (M.Stack, Value);
         when 10 =>
            M.Running := False;
         when 11 =>
            Put (M, Screen, 13);
         when 12 =>
            Show_Status (M, Screen);
         when 13 =>
            Branch (M, Checksum (M.Story)
                    = Get_Word (M.Story, Header_Checksum));
         when 15 =>
            --  piracy: this copy is genuine.
            Branch (M, True);
         when others =>
            Illegal ("0OP", Number);
      end case;
   end Execute_Zero_Op;

   ----------------
   -- Fetch_Byte --
   ----------------

   function Fetch_Byte (M : in out Machine) return Byte is
      Result : constant Byte := Get_Byte (M.Story, M.PC);
   begin
      M.PC := M.PC + 1;
      return Result;
   end Fetch_Byte;

   -------------------
   -- Fetch_Operand --
   -------------------

   procedure Fetch_Operand
     (M     : in out Machine;
      Kind  : Operand_Kind;
      Value : out Word)
   is
   begin
      if Kind = Large_Constant then
         Value := Fetch_Word (M);
      elsif Kind = Small_Constant then
         Value := Word (Fetch_Byte (M));
      else
         declare
            Number : constant Byte := Fetch_Byte (M);
         begin
            Value := Get_Variable (M, Number);
         end;
      end if;
   end Fetch_Operand;

   ----------------
   -- Fetch_Word --
   ----------------

   function Fetch_Word (M : in out Machine) return Word is
      Result : constant Word := Get_Word (M.Story, M.PC);
   begin
      M.PC := M.PC + 2;
      return Result;
   end Fetch_Word;

   ----------------
   -- Get_Global --
   ----------------

   function Get_Global
     (M      : Machine;
      Number : Natural)
      return Word
   is (Get_Word (M.Story,
                 Address (Get_Word (M.Story, Header_Globals))
                 + 2 * Address (Number)));

   ------------------
   -- Get_Variable --
   ------------------

   function Get_Variable
     (M        : in out Machine;
      Variable : Byte)
      return Word
   is
      Result : Word;
   begin
      if Variable = 0 then
         Z_Machine.Stacks.Pop (M.Stack, Result);
         return Result;
      else
         return Peek_Variable (M, Variable);
      end if;
   end Get_Variable;

   -------------
   -- Illegal --
   -------------

   procedure Illegal
     (Form   : String;
      Number : Natural)
   is
   begin
      raise Machine_Error with
        "opcode " & Form & Natural'Image (Number)
        & ", which version 3 hasn't got";
   end Illegal;

   ------------
   -- Object --
   ------------

   function Object (Value : Word) return Object_Number is
   begin
      if Value > Word (Object_Number'Last) then
         raise Machine_Error with "object" & Word'Image (Value);
      end if;
      return Object_Number (Value);
   end Object;

   -------------------
   -- Peek_Variable --
   -------------------

   function Peek_Variable
     (M        : Machine;
      Variable : Byte)
      return Word
   is
   begin
      if Variable = 0 then
         return Z_Machine.Stacks.Top (M.Stack);
      elsif Variable < 16 then
         return Z_Machine.Stacks.Local (M.Stack, Natural (Variable));
      else
         return Get_Global (M, Natural (Variable) - 16);
      end if;
   end Peek_Variable;

   -------------------
   -- Poke_Variable --
   -------------------

   procedure Poke_Variable
     (M        : in out Machine;
      Variable : Byte;
      Value    : Word)
   is
   begin
      if Variable = 0 then
         Z_Machine.Stacks.Replace_Top (M.Stack, Value);
      elsif Variable < 16 then
         Z_Machine.Stacks.Set_Local (M.Stack, Natural (Variable), Value);
      else
         Set_Word (M.Story,
                   Address (Get_Word (M.Story, Header_Globals))
                   + 2 * Address (Variable - 16),
                   Value);
      end if;
   end Poke_Variable;

   ------------------
   -- Print_Number --
   ------------------

   procedure Print_Number
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Value  : Integer)
   is
      Image : constant String := Integer'Image (Value);
      First : constant Positive :=
                (if Image (Image'First) = ' ' then Image'First + 1
                 else Image'First);
   begin
      for Ch of Image (First .. Image'Last) loop
         Put (M, Screen, Character'Pos (Ch));
      end loop;
   end Print_Number;

   ------------------
   -- Print_String --
   ------------------

   procedure Print_String
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Start  : Address;
      Next   : out Address)
   is
      procedure Emit (Code : ZSCII);

      ----------
      -- Emit --
      ----------

      procedure Emit (Code : ZSCII) is
      begin
         Put (M, Screen, Code);
      end Emit;

   begin
      Z_Machine.Text.Decode (M.Story, Start, Emit'Access, Next);
   end Print_String;

   --------------
   -- Property --
   --------------

   function Property
     (Value        : Word;
      Zero_Allowed : Boolean := False)
      return Property_Number
   is
   begin
      if (Value = 0 and then not Zero_Allowed)
        or else Value > Word (Property_Number'Last)
      then
         raise Machine_Error with "property" & Word'Image (Value);
      end if;
      return Property_Number (Value);
   end Property;

   ---------
   -- Put --
   ---------

   procedure Put
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class;
      Code   : ZSCII)
   is
   begin
      if M.Table_Count > 0 then
         declare
            Table : constant Address := M.Tables (M.Table_Count);
            Count : constant Word := Get_Word (M.Story, Table);
         begin
            Set_Byte (M.Story, Table + 2 + Address (Count),
                      Byte (Code mod 256));
            Set_Word (M.Story, Table, Count + 1);
         end;
      elsif M.Screen_On then
         Screen.Put_Character (Code);
      end if;
   end Put;

   ------------------
   -- Read_Command --
   ------------------

   procedure Read_Command
     (M            : in out Machine;
      Screen       : in out Z_Machine.IO.Screen'Class;
      Text_Buffer  : Address;
      Parse_Buffer : Address)
   is
      Size : constant Natural := Natural (Get_Byte (M.Story, Text_Buffer));
      Line : String (1 .. Natural'Max (Size, 1) - 1);
      Last : Natural;
   begin
      Show_Status (M, Screen);
      Screen.Read_Line (Line, Last);

      for I in 1 .. Last loop
         declare
            Ch : constant Character := Line (I);
         begin
            Set_Byte (M.Story, Text_Buffer + Address (I),
                      Byte (if Ch in 'A' .. 'Z'
                            then Character'Pos (Ch) + 32
                            else Character'Pos (Ch)));
         end;
      end loop;
      Set_Byte (M.Story, Text_Buffer + Address (Last) + 1, 0);

      Z_Machine.Dictionary.Tokenise (M.Story, Text_Buffer, Parse_Buffer);
   end Read_Command;

   -------------------
   -- Reset_Machine --
   -------------------

   procedure Reset_Machine (M : in out Machine) is
   begin
      Z_Machine.Stacks.Clear (M.Stack);
      M.PC := Address (Get_Word (M.Story, Header_Initial_PC));
      M.Table_Count := 0;
      M.Screen_On := True;
      M.Running := True;

      --  Flags 1, for version 3: the status line is available (bit 4
      --  clear), and so is splitting the screen (bit 5), and the font
      --  is fixed-pitch (bit 6 clear).
      Set_Byte (M.Story, Header_Flags_1,
                (Get_Byte (M.Story, Header_Flags_1) and not 16#70#)
                or 16#20#);
   end Reset_Machine;

   -------------
   -- Restart --
   -------------

   procedure Restart (M : in out Machine) is
      Kept : constant Byte := Get_Byte (M.Story, Header_Flags_2 + 1) and 3;
   begin
      Reset_Dynamic (M.Story);
      Set_Byte (M.Story, Header_Flags_2 + 1,
                (Get_Byte (M.Story, Header_Flags_2 + 1) and not 3) or Kept);
      Reset_Machine (M);
   end Restart;

   -----------------
   -- Return_From --
   -----------------

   procedure Return_From
     (M     : in out Machine;
      Value : Word)
   is
      Item : Z_Machine.Stacks.Frame;
   begin
      if Z_Machine.Stacks.Depth (M.Stack) = 0 then
         raise Machine_Error with "a return from the main routine";
      end if;
      Z_Machine.Stacks.Pop_Frame (M.Stack, Item);
      M.PC := Item.Return_PC;
      Set_Variable (M, Item.Store_Variable, Value);
   end Return_From;

   ---------
   -- Run --
   ---------

   procedure Run
     (Item   : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class)
   is
   begin
      while Item.Running loop
         Step (Item, Screen);
      end loop;
   exception
      when E : Machine_Error | Constraint_Error =>
         raise Machine_Error with
           Ada.Exceptions.Exception_Message (E)
           & " (at " & Hex (Natural (Item.Start_PC)) & ")";
   end Run;

   ------------------
   -- Set_Variable --
   ------------------

   procedure Set_Variable
     (M        : in out Machine;
      Variable : Byte;
      Value    : Word)
   is
   begin
      if Variable = 0 then
         Z_Machine.Stacks.Push (M.Stack, Value);
      else
         Poke_Variable (M, Variable, Value);
      end if;
   end Set_Variable;

   -----------------
   -- Show_Status --
   -----------------

   procedure Show_Status
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class)
   is
      Location : constant Word := Get_Global (M, 0);
      Name     : String (1 .. 80);
      Length   : Natural := 0;
      Next     : Address;

      procedure Add (Code : ZSCII);

      ---------
      -- Add --
      ---------

      procedure Add (Code : ZSCII) is
      begin
         if Length < Name'Last then
            Length := Length + 1;
            Name (Length) :=
              (if Code in 32 .. 126 | 160 .. 255 then Character'Val (Code)
               else '?');
         end if;
      end Add;

   begin
      if Location in 1 .. Word (Object_Number'Last)
        and then Name_Address (M.Story, Object (Location)) /= 0
      then
         Z_Machine.Text.Decode
           (M.Story, Name_Address (M.Story, Object (Location)),
            Add'Access, Next);
      end if;

      Screen.Show_Status
        (Location => Name (1 .. Length),
         Kind     =>
           (if (Get_Byte (M.Story, Header_Flags_1) and 2) /= 0
            then Z_Machine.IO.Hours_And_Minutes
            else Z_Machine.IO.Score_And_Moves),
         First    => To_Integer (Get_Global (M, 1)),
         Second   => To_Integer (Get_Global (M, 2)));
   end Show_Status;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item  : in out Machine;
      Story : Byte_Array;
      Seed  : Positive)
   is
   begin
      Load (Item.Story, Story);
      Z_Machine.Random.Reset (Item.Generator, Seed);
      Reset_Machine (Item);
   end Start;

   ----------
   -- Step --
   ----------

   procedure Step
     (M      : in out Machine;
      Screen : in out Z_Machine.IO.Screen'Class)
   is
      Operands : Operand_Array := (others => 0);
      Count    : Operand_Count := 0;
      Number   : Natural;
      First    : Byte;
   begin
      M.Start_PC := M.PC;
      First := Fetch_Byte (M);

      if First < 16#80# then
         --  Long form: always two operands, small constants or
         --  variables.
         Number := Natural (First mod 32);
         Fetch_Operand
           (M, (if (First and 16#40#) = 0 then Small_Constant else Variable),
            Operands (1));
         Fetch_Operand
           (M, (if (First and 16#20#) = 0 then Small_Constant else Variable),
            Operands (2));
         Execute_Two_Op (M, Screen, Number, Operands, 2);

      elsif First < 16#C0# then
         --  Short form: one operand, or none.
         Number := Natural (First mod 16);
         if First / 16 mod 4 = 3 then
            Execute_Zero_Op (M, Screen, Number);
         else
            Fetch_Operand
              (M, Operand_Kind (First / 16 mod 4), Operands (1));
            Execute_One_Op (M, Screen, Number, Operands (1));
         end if;

      else
         --  Variable form: a byte of operand types, then up to four
         --  operands.
         Number := Natural (First mod 32);
         declare
            Types : constant Byte := Fetch_Byte (M);
            Kind  : Operand_Kind;
         begin
            for I in Operand_Array'Range loop
               Kind := Operand_Kind (Types / Type_Divisors (I) mod 4);
               exit when Kind = 3;
               Fetch_Operand (M, Kind, Operands (I));
               Count := I;
            end loop;
         end;

         if (First and 16#20#) = 0 then
            Execute_Two_Op (M, Screen, Number, Operands, Count);
         else
            Execute_Var_Op (M, Screen, Number, Operands, Count);
         end if;
      end if;
   end Step;

   -----------
   -- Store --
   -----------

   procedure Store
     (M     : in out Machine;
      Value : Word)
   is
      Variable : constant Byte := Fetch_Byte (M);
   begin
      Set_Variable (M, Variable, Value);
   end Store;

end Z_Machine.Execution;
