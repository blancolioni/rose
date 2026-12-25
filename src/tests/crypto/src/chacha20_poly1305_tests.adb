with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.ChaCha20_Poly1305;
with Rose.Crypto.Poly1305;

with Vector_Files;

procedure ChaCha20_Poly1305_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Vector_Files;

   package AEAD renames Rose.Crypto.ChaCha20_Poly1305;
   package Poly1305 renames Rose.Crypto.Poly1305;

   type Kind is (MAC, Valid_AEAD, Invalid_AEAD);

   File    : Ada.Text_IO.File_Type;
   Checked : array (Kind) of Natural := (others => 0);
   Wrong   : Natural := 0;

   procedure Check_AEAD
     (Name   : String;
      K      : AEAD.Key;
      N      : AEAD.Nonce;
      AAD    : Storage_Array;
      Plain  : Storage_Array;
      Cipher : Storage_Array;
      Tag    : AEAD.Tag_Type;
      Valid  : Boolean);

   procedure Check_MAC
     (Name    : String;
      K       : Poly1305.Key;
      Message : Storage_Array;
      Tag     : Poly1305.Tag_Type);

   procedure Fail (Name : String);

   function Flip (Data : Storage_Array) return Storage_Array;
   --  Data with the low bit of its last byte changed.

   ----------------
   -- Check_AEAD --
   ----------------

   procedure Check_AEAD
     (Name   : String;
      K      : AEAD.Key;
      N      : AEAD.Nonce;
      AAD    : Storage_Array;
      Plain  : Storage_Array;
      Cipher : Storage_Array;
      Tag    : AEAD.Tag_Type;
      Valid  : Boolean)
   is

      procedure Refused
        (What      : String;
         Their_AAD : Storage_Array;
         Data      : Storage_Array;
         Their_Tag : AEAD.Tag_Type);
      --  Opening Data with Their_AAD and Their_Tag must fail, and leave
      --  Data as it was.

      -------------
      -- Refused --
      -------------

      procedure Refused
        (What      : String;
         Their_AAD : Storage_Array;
         Data      : Storage_Array;
         Their_Tag : AEAD.Tag_Type)
      is
         Copy   : Storage_Array := Data;
         Opened : Boolean;
      begin
         AEAD.Open (K, N, Their_AAD, Copy, Their_Tag, Opened);
         if Opened then
            Fail (Name & ": opened with " & What);
         elsif Copy /= Data then
            Fail (Name & ": data changed with " & What);
         end if;
      end Refused;

   begin
      if not Valid then
         Refused ("an invalid tag", AAD, Cipher, Tag);
         return;
      end if;

      declare
         Data   : Storage_Array := Plain;
         Result : AEAD.Tag_Type;
      begin
         AEAD.Seal (K, N, AAD, Data, Result);
         if Data /= Cipher then
            Fail (Name & ": ciphertext");
         end if;
         if Result /= Tag then
            Fail (Name & ": tag");
         end if;
      end;

      declare
         Data   : Storage_Array := Cipher;
         Opened : Boolean;
      begin
         AEAD.Open (K, N, AAD, Data, Tag, Opened);
         if not Opened then
            Fail (Name & ": not opened");
         elsif Data /= Plain then
            Fail (Name & ": plaintext");
         end if;
      end;

      Refused ("a changed tag", AAD, Cipher, Flip (Tag));
      if Cipher'Length > 0 then
         Refused ("a changed ciphertext", AAD, Flip (Cipher), Tag);
      end if;
      if AAD'Length > 0 then
         Refused ("a changed AAD", Flip (AAD), Cipher, Tag);
      end if;
      Refused ("more AAD", AAD & (1 => 0), Cipher, Tag);
   end Check_AEAD;

   ---------------
   -- Check_MAC --
   ---------------

   procedure Check_MAC
     (Name    : String;
      K       : Poly1305.Key;
      Message : Storage_Array;
      Tag     : Poly1305.Tag_Type)
   is
   begin
      if Poly1305.Authenticate (K, Message) /= Tag then
         Fail (Name);
      end if;

      for Piece in Storage_Count range 1 .. Poly1305.Block_Length + 1 loop
         declare
            Item   : Poly1305.Context;
            Result : Poly1305.Tag_Type;
            Next   : Storage_Offset := Message'First;
            Last   : Storage_Offset;
         begin
            Poly1305.Initialize (Item, K);
            while Next <= Message'Last loop
               Last := Storage_Offset'Min (Next + Piece - 1, Message'Last);
               Poly1305.Update (Item, Message (Next .. Last));
               Next := Last + 1;
            end loop;
            Poly1305.Finish (Item, Result);
            if Result /= Tag then
               Fail (Name & ": in pieces of" & Piece'Image);
            end if;
         end;
      end loop;
   end Check_MAC;

   ----------
   -- Fail --
   ----------

   procedure Fail (Name : String) is
   begin
      Ada.Text_IO.Put_Line ("FAIL " & Name);
      Wrong := Wrong + 1;
   end Fail;

   ----------
   -- Flip --
   ----------

   function Flip (Data : Storage_Array) return Storage_Array is
      Result : Storage_Array := Data;
   begin
      Result (Result'Last) := Result (Result'Last) xor 1;
      return Result;
   end Flip;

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
         elsif Text (1) = "poly1305" and then Count = 5 then
            Check_MAC
              (Name    => Text (2),
               K       => From_Hex (Text (3)),
               Message => From_Hex (Text (4)),
               Tag     => From_Hex (Text (5)));
            Checked (MAC) := Checked (MAC) + 1;
         elsif (Text (1) = "aead" or else Text (1) = "aead-invalid")
           and then Count = 8
         then
            declare
               Valid : constant Boolean := Text (1) = "aead";
            begin
               Check_AEAD
                 (Name   => Text (2),
                  K      => From_Hex (Text (3)),
                  N      => From_Hex (Text (4)),
                  AAD    => From_Hex (Text (5)),
                  Plain  => From_Hex (Text (6)),
                  Cipher => From_Hex (Text (7)),
                  Tag    => From_Hex (Text (8)),
                  Valid  => Valid);
               if Valid then
                  Checked (Valid_AEAD) := Checked (Valid_AEAD) + 1;
               else
                  Checked (Invalid_AEAD) := Checked (Invalid_AEAD) + 1;
               end if;
            end;
         else
            raise Constraint_Error with "line: " & Line;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   if Checked (Valid_AEAD) = 0 then
      Fail ("chacha20-poly1305: no AEAD vectors in " & Path);
   end if;

   if Wrong = 0 then
      for K in Kind loop
         if Checked (K) > 0 then
            declare
               Image : constant String := Natural'Image (Checked (K));
            begin
               Ada.Text_IO.Put_Line
                 ("PASS "
                  & (case K is
                        when MAC          => "poly1305",
                        when Valid_AEAD   => "chacha20-poly1305",
                        when Invalid_AEAD => "chacha20-poly1305-invalid")
                  & " (" & Image (Image'First + 1 .. Image'Last)
                  & " vectors in " & Path & ")");
            end;
         end if;
      end loop;
   end if;
   Failures := Failures + Wrong;
end ChaCha20_Poly1305_Tests;
