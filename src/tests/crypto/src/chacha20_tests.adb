with Ada.Text_IO;

with Interfaces;
with System.Storage_Elements;

with Rose.Crypto.ChaCha20;

with Vector_Files;

procedure ChaCha20_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use Interfaces;
   use System.Storage_Elements;
   use Rose.Crypto.ChaCha20;
   use Vector_Files;

   File    : Ada.Text_IO.File_Type;
   Vectors : Natural := 0;

   procedure Check
     (Name   : String;
      Passed : Boolean);

   procedure Check_Vector
     (Name    : String;
      K       : Key;
      N       : Nonce;
      Counter : Block_Counter;
      Plain   : Storage_Array;
      Cipher  : Storage_Array);

   -----------
   -- Check --
   -----------

   procedure Check
     (Name   : String;
      Passed : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS chacha20-" & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL chacha20-" & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   ------------------
   -- Check_Vector --
   ------------------

   procedure Check_Vector
     (Name    : String;
      K       : Key;
      N       : Nonce;
      Counter : Block_Counter;
      Plain   : Storage_Array;
      Cipher  : Storage_Array)
   is
      Stream : Storage_Array (Plain'Range);
   begin
      for I in Plain'Range loop
         Stream (I) := Plain (I) xor Cipher (I);
      end loop;

      declare
         Data : Storage_Array := Plain;
      begin
         Xor_Keystream (K, Counter, N, Data);
         Check (Name & "-encrypt", Data = Cipher);
         Xor_Keystream (K, Counter, N, Data);
         Check (Name & "-decrypt", Data = Plain);
      end;

      declare
         Result : Storage_Array (1 .. Plain'Length);
      begin
         Keystream (K, Counter, N, Result);
         Check (Name & "-keystream", Result = Stream);
      end;

      if Plain'Length = Block_Length then
         declare
            Result : Block;
         begin
            Block_Function (K, Counter, N, Result);
            Check (Name & "-block", Result = Stream);
         end;
      end if;

      --  In two calls, split at a block: the second starts at an index
      --  that isn't 1, with the next counter.

      if Plain'Length > Block_Length then
         declare
            Data  : Storage_Array := Plain;
            Split : constant Storage_Offset := Data'First + Block_Length;
         begin
            Xor_Keystream (K, Counter, N, Data (Data'First .. Split - 1));
            Xor_Keystream (K, Counter + 1, N, Data (Split .. Data'Last));
            Check (Name & "-split", Data = Cipher);
         end;
      end if;
   end Check_Vector;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Field_Array;
         Count  : Natural;

         function Text (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

      begin
         if Line'Length = 0 or else Line (Line'First) = '#' then
            Count := 0;
         else
            Split (Line, Fields, Count);
         end if;

         if Count = 0 then
            null;
         elsif Text (1) /= "chacha20" or else Count /= 7 then
            raise Constraint_Error with "line: " & Line;
         else
            Check_Vector
              (Name    => Text (2),
               K       => From_Hex (Text (3)),
               N       => From_Hex (Text (4)),
               Counter => Block_Counter'Value (Text (5)),
               Plain   => From_Hex (Text (6)),
               Cipher  => From_Hex (Text (7)));
            Vectors := Vectors + 1;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   Check ("vectors", Vectors = 10);

   Check ("fits",
          Fits (0, 0)
          and then Fits (Block_Counter'Last, Block_Length)
          and then not Fits (Block_Counter'Last, Block_Length + 1)
          and then Fits (Block_Counter'Last - 1, 2 * Block_Length)
          and then not Fits (Block_Counter'Last - 1, 2 * Block_Length + 1));
end ChaCha20_Tests;
