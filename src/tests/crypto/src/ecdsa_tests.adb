with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.Big_Numbers;
with Rose.Crypto.ECDSA;

with Vector_Files;

procedure ECDSA_Tests
  (Path     : String;
   Failures : in out Natural)
is

   use System.Storage_Elements;
   use Rose.Crypto.ECDSA;
   use Vector_Files;

   type Bytes_Access is access Storage_Array;

   P_256_Prime : constant String :=
                   "ffffffff00000001000000000000000000000000"
                   & "ffffffffffffffffffffffff";
   P_256_Order : constant String :=
                   "ffffffff00000000ffffffffffffffffbce6faad"
                   & "a7179e84f3b9cac2fc632551";
   P_256_G     : constant String :=
                   "6b17d1f2e12c4247f8bce6e563a440f277037d81"
                   & "2deb33a0f4a13945d898c296"
                   & "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce3357"
                   & "6b315ececbb6406837bf51f5";

   procedure Check
     (Name   : String;
      Passed : Boolean);

   procedure Check_DER_Rules
     (Key       : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array);
   --  Given a valid DER signature on P-256, check that encodings that are
   --  not DER are rejected.

   procedure Check_Key_Rules
     (Key       : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array);
   --  Given a valid P1363 signature on P-256, check that keys and
   --  signatures that break ECDSA's rules are rejected, beyond those that
   --  Wycheproof's vectors try, and that a long digest is cut.

   function Curve_Of (Text : String) return Curve;

   -----------
   -- Check --
   -----------

   procedure Check
     (Name   : String;
      Passed : Boolean)
   is
   begin
      if Passed then
         Ada.Text_IO.Put_Line ("PASS ecdsa-" & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL ecdsa-" & Name);
         Failures := Failures + 1;
      end if;
   end Check;

   ---------------------
   -- Check_DER_Rules --
   ---------------------

   procedure Check_DER_Rules
     (Key       : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array)
   is
      function Verify (Item : Storage_Array) return Boolean
      is (Verify_DER (P_256, Key, Digest, Item));

      Body_First : constant Storage_Offset := Signature'First + 2;
   begin
      Check ("der-valid", Verify (Signature));
      Check ("der-trailing-byte", not Verify (Signature & (1 => 0)));
      Check ("der-truncated",
             not Verify (Signature (Signature'First .. Signature'Last - 1)));
      Check ("der-long-length",
             not Verify ((16#30#, 16#81#, Signature (Signature'First + 1))
                         & Signature (Body_First .. Signature'Last)));
      Check ("der-empty", not Verify ((1 .. 0 => 0)));
      Check ("der-wrong-curve",
             not Verify_DER (P_384, Key, Digest, Signature));
   end Check_DER_Rules;

   ---------------------
   -- Check_Key_Rules --
   ---------------------

   procedure Check_Key_Rules
     (Key       : Storage_Array;
      Digest    : Storage_Array;
      Signature : Storage_Array)
   is
      package Big renames Rose.Crypto.Big_Numbers;

      function Verify
        (Item : Storage_Array;
         Sig  : Storage_Array := Signature)
         return Boolean
      is (Rose.Crypto.ECDSA.Verify (P_256, Item, Digest, Sig));

      Prime   : constant Storage_Array := From_Hex (P_256_Prime);
      Order   : constant Storage_Array := From_Hex (P_256_Order);
      X       : constant Storage_Array :=
                  Key (Key'First + 1 .. Key'First + 32);
      Y       : constant Storage_Array :=
                  Key (Key'First + 33 .. Key'Last);
      R       : constant Storage_Array :=
                  Signature (Signature'First .. Signature'First + 31);
      S       : constant Storage_Array :=
                  Signature (Signature'First + 32 .. Signature'Last);
      Zeros   : constant Storage_Array (1 .. 32) := (others => 0);
      Odd_Y   : constant Boolean := Y (Y'Last) mod 2 = 1;
      Other_Y : Storage_Array := Y;
      Minus_Y : Storage_Array (1 .. 32);
   begin
      Other_Y (Other_Y'Last) := Other_Y (Other_Y'Last) xor 1;

      declare
         P_Number : Big.Number (8);
         Y_Number : Big.Number (8);
         Fits     : Boolean;
      begin
         Big.From_Bytes (Prime, P_Number, Fits);
         pragma Assert (Fits);
         Big.From_Bytes (Y, Y_Number, Fits);
         pragma Assert (Fits);
         Minus_Y :=
           Big.To_Bytes
             (Big.Subtract (Big.Zero (8), Y_Number,
                            Big.To_Modulus (P_Number)),
              32);
      end;

      Check ("key-valid", Verify (Key));
      Check ("key-compressed",
             not Verify ((1 => (if Odd_Y then 3 else 2)) & X));
      Check ("key-infinity", not Verify ((1 => 0)));
      Check ("key-short", not Verify (Key (Key'First .. Key'Last - 1)));
      Check ("key-long", not Verify (Key & (1 => 0)));
      Check ("key-hybrid",
             not Verify ((1 => (if Odd_Y then 7 else 6)) & X & Y));
      Check ("key-off-curve", not Verify ((1 => 4) & X & Other_Y));
      Check ("key-x-is-p", not Verify ((1 => 4) & Prime & Y));
      Check ("key-y-plus-p", not Verify ((1 => 4) & X & Prime));
      Check ("key-negated", not Verify ((1 => 4) & X & Minus_Y));
      Check ("signature-r-zero", not Verify (Key, Zeros & S));
      Check ("signature-s-zero", not Verify (Key, R & Zeros));
      Check ("signature-r-n", not Verify (Key, Order & S));
      Check ("signature-s-n", not Verify (Key, R & Order));
      Check ("signature-swapped", not Verify (Key, S & R));
      Check ("signature-short",
             not Verify (Key, Signature (Signature'First
                                           .. Signature'Last - 1)));
      Check ("wrong-curve",
             not Rose.Crypto.ECDSA.Verify (P_384, Key, Digest, Signature));
      Check ("long-digest",
             Rose.Crypto.ECDSA.Verify
               (P_256, Key, Digest & (1 .. 32 => 16#AB#), Signature));
      --  With a zero digest and s = r, u1 is 0 and u2 is 1, so the sum
      --  is the key's point itself, and r = s = its x verifies: a true
      --  signature for G, and a forgery for (1, 1) if the curve were not
      --  checked.

      declare
         G     : constant Storage_Array := From_Hex (P_256_G);
         G_X   : constant Storage_Array := G (G'First .. G'First + 31);
         One_C : constant Storage_Array := Zeros (1 .. 31) & (1 => 1);
      begin
         Check ("zero-digest-g",
                Rose.Crypto.ECDSA.Verify
                  (P_256, (1 => 4) & G, Zeros, G_X & G_X));
         Check ("off-curve-forgery",
                not Rose.Crypto.ECDSA.Verify
                  (P_256, (1 => 4) & One_C & One_C, Zeros, One_C & One_C));
      end;
      Check ("other-digest",
             not Rose.Crypto.ECDSA.Verify
               (P_256, Key, (1 => 16#AB#) & Digest, Signature));
   end Check_Key_Rules;

   --------------
   -- Curve_Of --
   --------------

   function Curve_Of (Text : String) return Curve is
   begin
      if Text = "p256" then
         return P_256;
      elsif Text = "p384" then
         return P_384;
      else
         raise Constraint_Error with "unknown curve: " & Text;
      end if;
   end Curve_Of;

   File        : Ada.Text_IO.File_Type;
   Key         : Bytes_Access;
   On          : Curve := P_256;
   Checked     : array (Boolean) of Natural := (others => 0);
   --  The number of P1363 and of DER vectors checked.
   Wrong       : Natural := 0;
   Keys_Done   : Boolean := False;
   DER_Done    : Boolean := False;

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
         elsif Text (1) = "eckey" then
            On := Curve_Of (Text (2));
            Key := new Storage_Array'(From_Hex (Text (3)));
         else
            declare
               DER    : constant Boolean := Text (2) = "der";
               Name   : constant String := Text (3);
               Digest : constant Storage_Array := From_Hex (Text (4));
               Sig    : constant Storage_Array := From_Hex (Text (5));
               Result : constant String := Text (6);
               Valid  : constant Boolean :=
                          (if DER
                           then Verify_DER (On, Key.all, Digest, Sig)
                           else Verify (On, Key.all, Digest, Sig));
            begin
               if not DER and then Text (2) /= "p1363" then
                  raise Constraint_Error with "format: " & Text (2);
               end if;
               if Valid /= (Result = "valid") then
                  Ada.Text_IO.Put_Line
                    ("FAIL ecdsa " & Name & ": " & Result & " but "
                     & (if Valid then "verified" else "rejected"));
                  Wrong := Wrong + 1;
               end if;
               Checked (DER) := Checked (DER) + 1;

               if On = P_256 and then Result = "valid" then
                  if DER and then not DER_Done then
                     Check_DER_Rules (Key.all, Digest, Sig);
                     DER_Done := True;
                  elsif not DER and then not Keys_Done then
                     Check_Key_Rules (Key.all, Digest, Sig);
                     Keys_Done := True;
                  end if;
               end if;
            end;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   if not Keys_Done or else not DER_Done then
      Ada.Text_IO.Put_Line
        ("FAIL ecdsa: no valid P-256 vectors of both forms in " & Path);
      Wrong := Wrong + 1;
   end if;

   if Wrong = 0 then
      for DER in Boolean loop
         declare
            Image : constant String := Natural'Image (Checked (DER));
         begin
            Ada.Text_IO.Put_Line
              ("PASS ecdsa-" & (if DER then "der" else "p1363") & " ("
               & Image (Image'First + 1 .. Image'Last) & " vectors)");
         end;
      end loop;
   end if;
   Failures := Failures + Wrong;
end ECDSA_Tests;
