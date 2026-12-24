with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.RSA;

procedure RSA_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Rose.Crypto.RSA;

   Max_Fields : constant := 8;

   type Field is
      record
         First : Positive;
         Last  : Natural;
      end record;

   type Field_Array is array (1 .. Max_Fields) of Field;

   type Bytes_Access is access Storage_Array;

   function From_Hex (Text : String) return Storage_Array;
   --  The bytes that Text spells in hex, or none if Text is "-".

   procedure Check_Key_Rules
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array);
   --  Given a valid SHA-256 PKCS #1 v1.5 signature, check that keys and
   --  signatures that break RSA's rules are rejected: Wycheproof's keys
   --  all have the exponent 65537.

   function Hash_Of (Text : String) return Hash_Algorithm;

   procedure Split
     (Line   : String;
      Fields : out Field_Array;
      Count  : out Natural);
   --  The fields of Line, separated by spaces.

   ---------------------
   -- Check_Key_Rules --
   ---------------------

   procedure Check_Key_Rules
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array)
   is
      procedure Check
        (Name   : String;
         Passed : Boolean);

      -----------
      -- Check --
      -----------

      procedure Check
        (Name   : String;
         Passed : Boolean)
      is
      begin
         if Passed then
            Ada.Text_IO.Put_Line ("PASS rsa-key-" & Name);
         else
            Ada.Text_IO.Put_Line ("FAIL rsa-key-" & Name);
            Failures := Failures + 1;
         end if;
      end Check;

      function Verify
        (Modulus   : Storage_Array;
         Exponent  : Storage_Array;
         Signature : Storage_Array)
         return Boolean
      is (Verify_PKCS1 (Modulus, Exponent, SHA_256, Digest, Signature));

      First : Storage_Offset := Modulus'First;
   begin
      while Modulus (First) = 0 loop
         First := First + 1;
      end loop;

      declare
         N        : constant Storage_Array := Modulus (First .. Modulus'Last);
         K        : constant Storage_Count := N'Length;
         Even     : Storage_Array := N;
         Prefix   : constant Storage_Array :=
                      (16#30#, 16#31#, 16#30#, 16#0D#, 16#06#, 16#09#,
                       16#60#, 16#86#, 16#48#, 16#01#, 16#65#, 16#03#,
                       16#04#, 16#02#, 16#01#, 16#05#, 16#00#, 16#04#,
                       16#20#);
         Encoding : constant Storage_Array :=
                      (16#00#, 16#01#)
                      & Storage_Array'(1 .. K - Prefix'Length - 35 => 16#FF#)
                      & Storage_Array'(1 => 16#00#)
                      & Prefix & Digest;
      begin
         Even (Even'Last) := Even (Even'Last) - 1;
         Check ("valid", Verify (Modulus, Exponent, Signature));
         Check ("leading-zeros",
                Verify ((0, 0, 0) & N, (0, 0) & Exponent, Signature));
         Check ("even-exponent",
                not Verify (N, (16#01#, 16#00#, 16#00#), Signature));
         Check ("exponent-1", not Verify (N, (1 => 1), Encoding));
         Check ("exponent-0", not Verify (N, (1 => 0), Signature));
         Check ("exponent-n", not Verify (N, N, Signature));
         Check ("exponent-empty",
                not Verify (N, (1 .. 0 => 0), Signature));
         Check ("even-modulus", not Verify (Even, Exponent, Signature));
         Check ("short-modulus",
                not Verify
                  (N (N'First + 1 .. N'Last), Exponent,
                   Signature (Signature'First + 1 .. Signature'Last)));
         Check ("long-signature",
                not Verify (N, Exponent, (0, 0) & Signature));
         Check ("short-signature",
                not Verify (N, Exponent,
                            Signature (Signature'First + 1
                                         .. Signature'Last)));
         Check ("signature-n", not Verify (N, Exponent, N));
         Check ("empty-modulus",
                not Verify ((1 .. 0 => 0), Exponent, Signature));
      end;
   end Check_Key_Rules;

   --------------
   -- From_Hex --
   --------------

   function From_Hex (Text : String) return Storage_Array is

      function Digit (Item : Character) return Storage_Element
      is (case Item is
             when '0' .. '9' => Character'Pos (Item) - Character'Pos ('0'),
             when 'a' .. 'f' =>
                Character'Pos (Item) - Character'Pos ('a') + 10,
             when 'A' .. 'F' =>
                Character'Pos (Item) - Character'Pos ('A') + 10,
             when others     => raise Constraint_Error with
                                  "not hex: " & Item);

      Result : Storage_Array (1 .. Text'Length / 2);
   begin
      if Text = "-" then
         return (1 .. 0 => 0);
      end if;
      for I in Result'Range loop
         declare
            Next : constant Positive :=
                     Text'First + 2 * Natural (I - 1);
         begin
            Result (I) := 16 * Digit (Text (Next)) + Digit (Text (Next + 1));
         end;
      end loop;
      return Result;
   end From_Hex;

   -------------
   -- Hash_Of --
   -------------

   function Hash_Of (Text : String) return Hash_Algorithm is
   begin
      if Text = "sha256" then
         return SHA_256;
      elsif Text = "sha384" then
         return SHA_384;
      elsif Text = "sha512" then
         return SHA_512;
      else
         raise Constraint_Error with "unknown hash: " & Text;
      end if;
   end Hash_Of;

   -----------
   -- Split --
   -----------

   procedure Split
     (Line   : String;
      Fields : out Field_Array;
      Count  : out Natural)
   is
      Start : Natural := 0;
   begin
      Count := 0;
      for I in Line'First .. Line'Last + 1 loop
         if I > Line'Last or else Line (I) = ' ' then
            if Start > 0 then
               Count := Count + 1;
               Fields (Count) := (Start, I - 1);
               Start := 0;
            end if;
         elsif Start = 0 then
            Start := I;
         end if;
      end loop;
   end Split;

   File     : Ada.Text_IO.File_Type;
   Modulus  : Bytes_Access;
   Exponent : Bytes_Access;
   Checked  : array (Boolean) of Natural := (others => 0);
   --  The number of PKCS #1 v1.5 and of PSS vectors checked.
   Wrong    : Natural := 0;
   Keys_Checked : Boolean := False;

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
         elsif Text (1) = "key" then
            Modulus := new Storage_Array'(From_Hex (Text (2)));
            Exponent := new Storage_Array'(From_Hex (Text (3)));
         else
            declare
               PSS    : constant Boolean := Text (1) = "pss";
               Base   : constant Positive := (if PSS then 4 else 3);
               Hash   : constant Hash_Algorithm := Hash_Of (Text (2));
               Name   : constant String := Text (Base);
               Digest : constant Storage_Array := From_Hex (Text (Base + 1));
               Sig    : constant Storage_Array := From_Hex (Text (Base + 2));
               Result : constant String := Text (Base + 3);
               Valid  : constant Boolean :=
                          (if PSS
                           then Verify_PSS
                                  (Modulus.all, Exponent.all, Hash,
                                   Digest, Sig)
                           else Verify_PKCS1
                                  (Modulus.all, Exponent.all, Hash,
                                   Digest, Sig));
            begin
               if PSS and then Text (3) /= "32" then
                  raise Constraint_Error with "salt length: " & Text (3);
               end if;
               if Valid /= (Result = "valid") then
                  Ada.Text_IO.Put_Line
                    ("FAIL rsa " & Name & ": " & Result & " but "
                     & (if Valid then "verified" else "rejected"));
                  Wrong := Wrong + 1;
               end if;
               Checked (PSS) := Checked (PSS) + 1;
               if not Keys_Checked and then not PSS
                 and then Hash = SHA_256 and then Result = "valid"
               then
                  Check_Key_Rules (Modulus.all, Exponent.all, Digest, Sig);
                  Keys_Checked := True;
               end if;
            end;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   for PSS in Boolean loop
      if Checked (PSS) = 0 then
         Ada.Text_IO.Put_Line
           ("FAIL rsa: no " & (if PSS then "PSS" else "PKCS #1 v1.5")
            & " vectors in " & Path);
         Wrong := Wrong + 1;
      end if;
   end loop;

   if Wrong = 0 then
      for PSS in Boolean loop
         declare
            Image : constant String := Natural'Image (Checked (PSS));
         begin
            Ada.Text_IO.Put_Line
              ("PASS rsa-" & (if PSS then "pss" else "pkcs1") & " ("
               & Image (Image'First + 1 .. Image'Last) & " vectors)");
         end;
      end loop;
   end if;
   Failures := Failures + Wrong;
end RSA_Tests;
