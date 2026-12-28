with Ada.Command_Line;
with Ada.Text_IO;

with System.Storage_Elements;

with AES_GCM_Tests;
with Big_Number_Tests;
with ChaCha20_Poly1305_Tests;
with ChaCha20_Tests;
with ECDSA_Tests;
with HKDF_Tests;
with RSA_Tests;
with X25519_Tests;

with Rose.Crypto.AES;
with Rose.Crypto.HKDF;
with Rose.Crypto.HMAC_SHA_256;
with Rose.Crypto.HMAC_SHA_384;
with Rose.Crypto.PBKDF2_HMAC_SHA_256;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;
with Rose.Crypto.SHA_512;

--  Check Rose.Crypto against published test vectors (#455): FIPS 180-4's
--  for SHA-256, SHA-384 and SHA-512 (#1855), RFC 4231's for HMAC-SHA-256
--  and HMAC-SHA-384, RFC 5869's for HKDF, and the usual ones for
--  PBKDF2-HMAC-SHA-256; FIPS 197's for AES (#1857); Wycheproof's for RSA
--  (#1859) and ECDSA (#1860) and HKDF, RFC 8439's for ChaCha20 (#1871),
--  RFC 8439's and Wycheproof's for Poly1305 and ChaCha20-Poly1305
--  (#1856), NIST's and Wycheproof's for AES-GCM (#1857), and RFC 7748's
--  and Wycheproof's for X25519 (#1858), and keys with long RSA
--  exponents (#2343), from rsa.txt, ecdsa.txt, hkdf.txt, chacha20.txt,
--  poly1305.txt, chacha20_poly1305.txt, aes_gcm.txt, x25519.txt and
--  rsa_exponents.txt in the directory that the argument names, vectors
--  by default. It runs on the host.

procedure Crypto_Test is

   use System.Storage_Elements;

   Failures : Natural := 0;

   function Bytes (Text : String) return Storage_Array;
   function Hex (Data : Storage_Array) return String;

   procedure Check
     (Name     : String;
      Result   : Storage_Array;
      Expected : String);

   -----------
   -- Bytes --
   -----------

   function Bytes (Text : String) return Storage_Array is
      Result : Storage_Array (1 .. Text'Length);
   begin
      for I in Text'Range loop
         Result (Storage_Offset (I - Text'First + 1)) :=
           Character'Pos (Text (I));
      end loop;
      return Result;
   end Bytes;

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Result   : Storage_Array;
      Expected : String)
   is
      Actual : constant String := Hex (Result);
   begin
      if Actual = Expected then
         Ada.Text_IO.Put_Line ("PASS " & Name);
      else
         Ada.Text_IO.Put_Line ("FAIL " & Name);
         Ada.Text_IO.Put_Line ("  expected " & Expected);
         Ada.Text_IO.Put_Line ("  actual   " & Actual);
         Failures := Failures + 1;
      end if;
   end Check;

   ---------
   -- Hex --
   ---------

   function Hex (Data : Storage_Array) return String is
      Digits_Of : constant String := "0123456789abcdef";
      Result    : String (1 .. 2 * Data'Length);
      Next      : Positive := 1;
   begin
      for Element of Data loop
         Result (Next) := Digits_Of (Natural (Element / 16) + 1);
         Result (Next + 1) := Digits_Of (Natural (Element mod 16) + 1);
         Next := Next + 2;
      end loop;
      return Result;
   end Hex;

   use Rose.Crypto;

begin
   Check ("sha-empty", SHA_256.Hash (Bytes ("")),
          "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
   Check ("sha-abc", SHA_256.Hash (Bytes ("abc")),
          "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
   Check ("sha-448",
          SHA_256.Hash
            (Bytes
               ("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")),
          "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1");

   declare
      Item   : SHA_256.Context;
      Result : SHA_256.Digest;
      Chunk  : constant Storage_Array (1 .. 1000) :=
                 (others => Character'Pos ('a'));
   begin
      SHA_256.Initialize (Item);
      for I in 1 .. 1000 loop
         SHA_256.Update (Item, Chunk);
      end loop;
      SHA_256.Finish (Item, Result);
      Check ("sha-million-a", Result,
             "cdc76e5c9914fb9281a1c7e284d73e67"
             & "f1809a48a497200e046d39ccc7112cd0");
   end;

   Check ("hmac-1",
          HMAC_SHA_256.HMAC ((1 .. 20 => 16#0B#), Bytes ("Hi There")),
          "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7");
   Check ("hmac-2",
          HMAC_SHA_256.HMAC
            (Bytes ("Jefe"), Bytes ("what do ya want for nothing?")),
          "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843");
   Check ("hmac-6",
          HMAC_SHA_256.HMAC
            ((1 .. 131 => 16#AA#),
             Bytes ("Test Using Larger Than Block-Size Key - Hash Key First")),
          "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54");

   declare
      Message_896 : constant String :=
                      "abcdefghbcdefghicdefghijdefghijkefghijklfghijklm"
                      & "ghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrs"
                      & "mnopqrstnopqrstu";
      Item_384    : SHA_384.Context;
      Result_384  : SHA_384.Digest;
      Item_512    : SHA_512.Context;
      Result_512  : SHA_512.Digest;
      Chunk       : constant Storage_Array (1 .. 1000) :=
                      (others => Character'Pos ('a'));
   begin
      Check ("sha384-empty", SHA_384.Hash (Bytes ("")),
             "38b060a751ac96384cd9327eb1b1e36a21fdb71114be0743"
             & "4c0cc7bf63f6e1da274edebfe76f65fbd51ad2f14898b95b");
      Check ("sha384-abc", SHA_384.Hash (Bytes ("abc")),
             "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded163"
             & "1a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7");
      Check ("sha384-896", SHA_384.Hash (Bytes (Message_896)),
             "09330c33f71147e83d192fc782cd1b4753111b173b3b05d2"
             & "2fa08086e3b0f712fcc7c71a557e2db966c3e9fa91746039");
      Check ("sha384-111", SHA_384.Hash ((1 .. 111 => 16#61#)),
             "3c37955051cb5c3026f94d551d5b5e2ac38d572ae4e07172"
             & "085fed81f8466b8f90dc23a8ffcdea0b8d8e58e8fdacc80a");
      Check ("sha384-128", SHA_384.Hash ((1 .. 128 => 16#61#)),
             "edb12730a366098b3b2beac75a3bef1b0969b15c48e2163c"
             & "23d96994f8d1bef760c7e27f3c464d3829f56c0d53808b0b");

      Check ("sha512-empty", SHA_512.Hash (Bytes ("")),
             "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc"
             & "83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f"
             & "63b931bd47417a81a538327af927da3e");
      Check ("sha512-abc", SHA_512.Hash (Bytes ("abc")),
             "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea2"
             & "0a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd"
             & "454d4423643ce80e2a9ac94fa54ca49f");
      Check ("sha512-896", SHA_512.Hash (Bytes (Message_896)),
             "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa1"
             & "7299aeadb6889018501d289e4900f7e4331b99dec4b5433a"
             & "c7d329eeb6dd26545e96e55b874be909");
      Check ("sha512-111", SHA_512.Hash ((1 .. 111 => 16#61#)),
             "fa9121c7b32b9e01733d034cfc78cbf67f926c7ed83e8220"
             & "0ef86818196921760b4beff48404df811b95382827446167"
             & "3c68d04e297b0eb7b2b4d60fc6b566a2");
      Check ("sha512-128", SHA_512.Hash ((1 .. 128 => 16#61#)),
             "b73d1929aa615934e61a871596b3f3b33359f42b8175602e"
             & "89f7e06e5f658a243667807ed300314b95cacdd579f3e33a"
             & "bdfbe351909519a846d465c59582f321");

      SHA_384.Initialize (Item_384);
      SHA_512.Initialize (Item_512);
      for I in 1 .. 1000 loop
         SHA_384.Update (Item_384, Chunk);
         SHA_512.Update (Item_512, Chunk);
      end loop;
      SHA_384.Finish (Item_384, Result_384);
      SHA_512.Finish (Item_512, Result_512);
      Check ("sha384-million-a", Result_384,
             "9d0e1809716474cb086e834e310a4a1ced149e9c00f24852"
             & "7972cec5704c2a5b07b8b3dc38ecc4ebae97ddd87f3d8985");
      Check ("sha512-million-a", Result_512,
             "e718483d0ce769644e2e42c7bc15b4638e1f98b13b204428"
             & "5632a803afa973ebde0ff244877ea60a4cb0432ce577c31b"
             & "eb009c5c2c49aa2e4eadb217ad8cc09b");
   end;

   Check ("hmac384-1",
          HMAC_SHA_384.HMAC ((1 .. 20 => 16#0B#), Bytes ("Hi There")),
          "afd03944d84895626b0825f4ab46907f15f9dadbe4101ec6"
          & "82aa034c7cebc59cfaea9ea9076ede7f4af152e8b2fa9cb6");
   Check ("hmac384-2",
          HMAC_SHA_384.HMAC
            (Bytes ("Jefe"), Bytes ("what do ya want for nothing?")),
          "af45d2e376484031617f78d2b58a6b1b9c7ef464f5a01b47"
          & "e42ec3736322445e8e2240ca5e69e2c78b3239ecfab21649");
   Check ("hmac384-6",
          HMAC_SHA_384.HMAC
            ((1 .. 131 => 16#AA#),
             Bytes ("Test Using Larger Than Block-Size Key - Hash Key First")),
          "4ece084485813e9088d2c63a041bc5b44f9ef1012a2b588f"
          & "3cd11f05033ac4c60c2ef6ab4030fe8296248df163f44952");

   declare
      procedure Check_HKDF
        (Name     : String;
         IKM      : Storage_Array;
         Salt     : Storage_Array;
         Info     : Storage_Array;
         Length   : Storage_Count;
         PRK      : String;
         Expected : String);
      --  RFC 5869's test cases with SHA-256 (appendix A).

      function Run (First, Last : Storage_Element) return Storage_Array;
      --  The bytes First to Last, in order.

      ----------------
      -- Check_HKDF --
      ----------------

      procedure Check_HKDF
        (Name     : String;
         IKM      : Storage_Array;
         Salt     : Storage_Array;
         Info     : Storage_Array;
         Length   : Storage_Count;
         PRK      : String;
         Expected : String)
      is
         Key    : Storage_Array (1 .. 32);
         Result : Storage_Array (1 .. Length);
      begin
         HKDF.Extract (HKDF.SHA_256, Salt, IKM, Key);
         Check (Name & "-prk", Key, PRK);
         HKDF.Expand (HKDF.SHA_256, Key, Info, Result);
         Check (Name & "-okm", Result, Expected);
      end Check_HKDF;

      ---------
      -- Run --
      ---------

      function Run (First, Last : Storage_Element) return Storage_Array is
         Result : Storage_Array (1 .. Storage_Count (Last - First) + 1);
      begin
         for I in Result'Range loop
            Result (I) := First + Storage_Element (I - 1);
         end loop;
         return Result;
      end Run;

   begin
      Check_HKDF
        ("hkdf-rfc5869-1", (1 .. 22 => 16#0B#), Run (16#00#, 16#0C#),
         Run (16#F0#, 16#F9#), 42,
         "077709362c2e32df0ddc3f0dc47bba6390b6c73bb50f9c3122ec844ad7c2b3e5",
         "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf"
         & "34007208d5b887185865");
      Check_HKDF
        ("hkdf-rfc5869-2", Run (16#00#, 16#4F#), Run (16#60#, 16#AF#),
         Run (16#B0#, 16#FF#), 82,
         "06a6b88c5853361a06104c9ceb35b45cef760014904671014a193f40c15fc244",
         "b11e398dc80327a1c8e7f78c596a49344f012eda2d4efad8a050cc4c19afa97c"
         & "59045a99cac7827271cb41c65e590e09da3275600c2f09b8367793a9aca3db71"
         & "cc30c58179ec3e87c14c01d5c1f3434f1d87");
      Check_HKDF
        ("hkdf-rfc5869-3", (1 .. 22 => 16#0B#), (1 .. 0 => 0),
         (1 .. 0 => 0), 42,
         "19ef24a32c717b167f33a91d6f648bdf96596776afdb6377ac434c1c293ccb04",
         "8da4e775a563c18f715f802a063c5a31b8a11f5c5ee1879ec3454e5f3c738d2d"
         & "9d201395faa4b61a96c8");
   end;

   declare
      procedure Check_PBKDF2
        (Name       : String;
         Password   : String;
         Salt       : String;
         Iterations : Positive;
         Length     : Storage_Count;
         Expected   : String);

      ------------------
      -- Check_PBKDF2 --
      ------------------

      procedure Check_PBKDF2
        (Name       : String;
         Password   : String;
         Salt       : String;
         Iterations : Positive;
         Length     : Storage_Count;
         Expected   : String)
      is
         Key : Storage_Array (1 .. Length);
      begin
         PBKDF2_HMAC_SHA_256.Derive
           (Bytes (Password), Bytes (Salt), Iterations, Key);
         Check (Name, Key, Expected);
      end Check_PBKDF2;

   begin
      Check_PBKDF2
        ("pbkdf2-1", "password", "salt", 1, 32,
         "120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b");
      Check_PBKDF2
        ("pbkdf2-2", "password", "salt", 2, 32,
         "ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43");
      Check_PBKDF2
        ("pbkdf2-4096", "password", "salt", 4096, 32,
         "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a");
      Check_PBKDF2
        ("pbkdf2-64", "passwd", "salt", 1, 64,
         "55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc"
         & "49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783");
      Check_PBKDF2
        ("pbkdf2-40", "passwordPASSWORDpassword",
         "saltSALTsaltSALTsaltSALTsaltSALTsalt", 4096, 40,
         "348c89dbcbd32b2f32d814b8116e84cf2b17347ebc1800181c4e2a1fb8dd53e1"
         & "c635518c7dac47e9");
   end;

   Check ("equal",
          (1 => (if Equal (Bytes ("abc"), Bytes ("abc"))
                    and then not Equal (Bytes ("abc"), Bytes ("abd"))
                    and then not Equal (Bytes ("abc"), Bytes ("ab"))
                 then 1 else 0)),
          "01");

   declare
      Plain    : constant Storage_Array (1 .. 16) :=
                   (16#00#, 16#11#, 16#22#, 16#33#, 16#44#, 16#55#,
                    16#66#, 16#77#, 16#88#, 16#99#, 16#AA#, 16#BB#,
                    16#CC#, 16#DD#, 16#EE#, 16#FF#);
      Key_128  : Rose.Crypto.AES.Key_128;
      Key_256  : Rose.Crypto.AES.Key_256;
      Expanded : Rose.Crypto.AES.Expanded_Key;
      Data     : Storage_Array (1 .. 16);
      Three    : Storage_Array (11 .. 58);
   begin
      for I in Key_256'Range loop
         Key_256 (I) := Storage_Element (I - 1);
      end loop;
      Key_128 := Rose.Crypto.AES.Key_128 (Key_256 (1 .. 16));

      --  FIPS 197, appendices C.1 and C.3.

      Rose.Crypto.AES.Expand (Key_128, Expanded);
      Data := Plain;
      Rose.Crypto.AES.Encrypt (Expanded, Data);
      Check ("aes128-fips197", Data, "69c4e0d86a7b0430d8cdb78070b4c55a");

      --  Three blocks: a pair and then one on its own, at an index that
      --  isn't 1.

      Three := Plain & Plain & Plain;
      Rose.Crypto.AES.Encrypt (Expanded, Three);
      Check ("aes128-three-blocks", Three,
             "69c4e0d86a7b0430d8cdb78070b4c55a"
             & "69c4e0d86a7b0430d8cdb78070b4c55a"
             & "69c4e0d86a7b0430d8cdb78070b4c55a");

      Rose.Crypto.AES.Expand (Key_256, Expanded);
      Data := Plain;
      Rose.Crypto.AES.Encrypt (Expanded, Data);
      Check ("aes256-fips197", Data, "8ea2b7ca516745bfeafc49904b496089");

      Rose.Crypto.AES.Wipe (Expanded);
   end;

   Big_Number_Tests (Failures);

   declare
      Directory : constant String :=
                    (if Ada.Command_Line.Argument_Count > 0
                     then Ada.Command_Line.Argument (1)
                     else "vectors");
   begin
      RSA_Tests (Directory & "/rsa.txt", Failures);
      RSA_Tests (Directory & "/rsa_exponents.txt", Failures);
      ECDSA_Tests (Directory & "/ecdsa.txt", Failures);
      HKDF_Tests (Directory & "/hkdf.txt", Failures);
      ChaCha20_Tests (Directory & "/chacha20.txt", Failures);
      ChaCha20_Poly1305_Tests (Directory & "/poly1305.txt", Failures);
      ChaCha20_Poly1305_Tests
        (Directory & "/chacha20_poly1305.txt", Failures);
      AES_GCM_Tests (Directory & "/aes_gcm.txt", Failures);
      X25519_Tests (Directory & "/x25519.txt", Failures);
   end;

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Crypto_Test;
