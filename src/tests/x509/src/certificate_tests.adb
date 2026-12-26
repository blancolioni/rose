with Ada.Strings.Unbounded;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.ECDSA;
with Rose.Crypto.RSA;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;
with Rose.Crypto.SHA_512;
with Rose.DER;
with Rose.X509;

with Checks;
with Vector_Files;

procedure Certificate_Tests (Path : String) is

   use type Ada.Strings.Unbounded.Unbounded_String;
   use System.Storage_Elements;
   use Rose.X509;
   use type Rose.DER.Seconds;

   package Crypto_RSA renames Rose.Crypto.RSA;
   package ECDSA renames Rose.Crypto.ECDSA;

   type Bytes_Access is access Storage_Array;

   Max_Certificates : constant := 32;

   type Certificate_Entry is
      record
         Name : Ada.Strings.Unbounded.Unbounded_String;
         Data : Bytes_Access;
      end record;

   Entries : array (1 .. Max_Certificates) of Certificate_Entry;
   Count   : Natural := 0;

   function Bytes
     (Data : Storage_Array;
      Item : Slice)
      return Storage_Array
   is (Data (Item.First .. Item.Last));

   function Find (Name : String) return Positive;
   --  The entry of the certificate called Name.

   function Text (Item : String) return Storage_Array;
   --  Item's characters, as bytes.

   procedure Change_Check
     (Name : String;
      Data : Storage_Array);
   --  Check that Decode refuses every part of Data that stops short of its
   --  end, and that it takes Data with any one byte changed without
   --  failing a check of its own: whatever it says, it says it with a
   --  Status.

   procedure Verify_Check (Child_Name, Issuer_Name : String);
   --  Check that the certificate Child_Name's signature verifies with the
   --  key of Issuer_Name, and not once what it signs is changed.

   Changed : Natural := 0;
   Signed  : Natural := 0;

   ------------------
   -- Change_Check --
   ------------------

   procedure Change_Check
     (Name : String;
      Data : Storage_Array)
   is
      Copy    : Storage_Array := Data;
      Cert    : Certificate;
      Result  : Status;
      Refused : Boolean := True;
   begin
      for Last in Data'First - 1 .. Data'Last - 1 loop
         Decode (Data (Data'First .. Last), Cert, Result);
         if Result = Valid then
            Refused := False;
         end if;
         Changed := Changed + 1;
      end loop;
      Checks.Check (Name & ": every truncation refused", Refused);

      for Mask of Storage_Array'(16#01#, 16#80#, 16#FF#) loop
         for I in Copy'Range loop
            Copy (I) := Data (I) xor Mask;
            Decode (Copy, Cert, Result);
            Copy (I) := Data (I);
            Changed := Changed + 1;
         end loop;
      end loop;
   end Change_Check;

   ----------
   -- Find --
   ----------

   function Find (Name : String) return Positive is
   begin
      for I in 1 .. Count loop
         if Entries (I).Name = Name then
            return I;
         end if;
      end loop;
      raise Constraint_Error with "no certificate " & Name;
   end Find;

   ----------
   -- Text --
   ----------

   function Text (Item : String) return Storage_Array is
      Result : Storage_Array (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Storage_Offset (I - Item'First + 1)) :=
           Character'Pos (Item (I));
      end loop;
      return Result;
   end Text;

   ------------------
   -- Verify_Check --
   ------------------

   procedure Verify_Check (Child_Name, Issuer_Name : String) is
      Child_Data  : Storage_Array renames Entries (Find (Child_Name)).Data.all;
      Issuer_Data : Storage_Array renames
                      Entries (Find (Issuer_Name)).Data.all;
      Child       : Certificate;
      Issuer      : Certificate;
      Result      : Status;
      Name        : constant String := Child_Name & " by " & Issuer_Name;
   begin
      Decode (Child_Data, Child, Result);
      Checks.Check (Name & ": child decodes", Result = Valid);
      Decode (Issuer_Data, Issuer, Result);
      Checks.Check (Name & ": issuer decodes", Result = Valid);

      declare
         TBS : Storage_Array := Bytes (Child_Data, Child.To_Be_Signed);
         Signature : constant Storage_Array :=
                       Bytes (Child_Data, Child.Signature);

         function Digest return Storage_Array
         is (case Child.Algorithm is
                when RSA_PKCS1_SHA256 | RSA_PSS_SHA256 | ECDSA_SHA256 =>
                   Rose.Crypto.SHA_256.Hash (TBS),
                when RSA_PKCS1_SHA384 | RSA_PSS_SHA384 | ECDSA_SHA384 =>
                   Rose.Crypto.SHA_384.Hash (TBS),
                when RSA_PKCS1_SHA512 | RSA_PSS_SHA512 =>
                   Rose.Crypto.SHA_512.Hash (TBS),
                when Unknown => (1 .. 0 => 0));

         function Hash return Crypto_RSA.Hash_Algorithm
         is (case Child.Algorithm is
                when RSA_PKCS1_SHA384 | RSA_PSS_SHA384 => Crypto_RSA.SHA_384,
                when RSA_PKCS1_SHA512 | RSA_PSS_SHA512 => Crypto_RSA.SHA_512,
                when others => Crypto_RSA.SHA_256);

         function Verifies return Boolean;

         function Verifies return Boolean is
         begin
            case Child.Algorithm is
               when RSA_PKCS1_SHA256 | RSA_PKCS1_SHA384 | RSA_PKCS1_SHA512 =>
                  return Issuer.Public_Key = RSA
                    and then Crypto_RSA.Verify_PKCS1
                      (Bytes (Issuer_Data, Issuer.Modulus),
                       Bytes (Issuer_Data, Issuer.Exponent),
                       Hash, Digest, Signature);
               when RSA_PSS_SHA256 | RSA_PSS_SHA384 | RSA_PSS_SHA512 =>
                  return Issuer.Public_Key = RSA
                    and then Crypto_RSA.Verify_PSS
                      (Bytes (Issuer_Data, Issuer.Modulus),
                       Bytes (Issuer_Data, Issuer.Exponent),
                       Hash, Digest, Signature);
               when ECDSA_SHA256 | ECDSA_SHA384 =>
                  return Issuer.Public_Key in EC_P256 | EC_P384
                    and then ECDSA.Verify_DER
                      ((if Issuer.Public_Key = EC_P256
                        then ECDSA.P_256 else ECDSA.P_384),
                       Bytes (Issuer_Data, Issuer.Point),
                       Digest, Signature);
               when Unknown =>
                  return False;
            end case;
         end Verifies;

      begin
         Checks.Check (Name & ": verifies", Verifies);
         TBS (TBS'First + TBS'Length / 2) :=
           TBS (TBS'First + TBS'Length / 2) xor 1;
         Checks.Check (Name & ": changed, doesn't verify", not Verifies);
      end;

      Signed := Signed + 1;
   end Verify_Check;

   File      : Ada.Text_IO.File_Type;
   Current   : Natural := 0;
   Cert      : Certificate;
   Result    : Status;
   Cursor    : Alt_Name_Cursor;
   Good      : Natural := 0;
   Bad       : Natural := 0;
   Before    : constant Natural := Checks.Failures;
   Start     : constant Natural := Checks.Checks_Made;
   Bad_Start : Natural := 0;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);

   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Vector_Files.Field_Array;
         Number : Natural;

         function Field (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

         function Name return String
         is (Ada.Strings.Unbounded.To_String (Entries (Current).Name));

         function Data return Storage_Array
         is (Entries (Current).Data.all);

         procedure Same
           (What  : String;
            Item  : Slice;
            Hex   : String);

         procedure Same
           (What  : String;
            Item  : Slice;
            Hex   : String)
         is
         begin
            Checks.Check (Name & ": " & What, Bytes (Data, Item),
                          Vector_Files.From_Hex (Hex));
         end Same;

      begin
         Vector_Files.Split (Line, Fields, Number);
         declare
            Key : constant String := Field (1);
         begin
            if Key = "cert" then
               Count := Count + 1;
               Current := Count;
               Entries (Current).Name :=
                 Ada.Strings.Unbounded.To_Unbounded_String (Field (2));

            elsif Key = "der" then
               Entries (Current).Data :=
                 new Storage_Array'(Vector_Files.From_Hex (Field (2)));
               Decode (Data, Cert, Result);
               Checks.Check (Name & ": decodes, " & Result'Image,
                             Result = Valid);
               Cursor := First_Alt_Name (Cert);

            elsif Key = "version" then
               Checks.Check (Name & ": version",
                             Cert.Version = Positive'Value (Field (2)));
            elsif Key = "serial" then
               Same ("serial", Cert.Serial, Field (2));
            elsif Key = "algorithm" then
               Checks.Check
                 (Name & ": algorithm " & Cert.Algorithm'Image,
                  Cert.Algorithm = Signature_Algorithm'Value (Field (2)));
            elsif Key = "tbs" then
               Same ("to be signed", Cert.To_Be_Signed, Field (2));
            elsif Key = "signature" then
               Same ("signature", Cert.Signature, Field (2));
            elsif Key = "issuer" then
               Same ("issuer", Cert.Issuer, Field (2));
            elsif Key = "subject" then
               Same ("subject", Cert.Subject, Field (2));
            elsif Key = "not_before" then
               Checks.Check
                 (Name & ": not before" & Cert.Not_Before'Image,
                  Cert.Not_Before = Rose.DER.Seconds'Value (Field (2)));
            elsif Key = "not_after" then
               Checks.Check
                 (Name & ": not after" & Cert.Not_After'Image,
                  Cert.Not_After = Rose.DER.Seconds'Value (Field (2)));
            elsif Key = "key" then
               Checks.Check
                 (Name & ": key " & Cert.Public_Key'Image,
                  Cert.Public_Key = Key_Kind'Value (Field (2)));
            elsif Key = "modulus" then
               Same ("modulus", Cert.Modulus, Field (2));
            elsif Key = "exponent" then
               Same ("exponent", Cert.Exponent, Field (2));
            elsif Key = "point" then
               Same ("point", Cert.Point, Field (2));

            elsif Key = "basic" then
               if Field (2) = "-" then
                  Checks.Check (Name & ": no basic constraints",
                                not Cert.Has_Basic_Constraints);
               else
                  Checks.Check
                    (Name & ": basic constraints",
                     Cert.Has_Basic_Constraints
                     and then Cert.Is_CA = (Field (2) = "1")
                     and then
                       (if Field (3) = "-"
                        then not Cert.Has_Path_Length
                        else Cert.Has_Path_Length
                          and then Cert.Path_Length
                                     = Natural'Value (Field (3))));
               end if;

            elsif Key = "key_usage" then
               if Field (2) = "-" then
                  Checks.Check (Name & ": no key usage",
                                not Cert.Has_Key_Usage);
               else
                  declare
                     Bits : constant String := Field (2);
                     Matches : Boolean := Cert.Has_Key_Usage;
                  begin
                     for Bit in Key_Usage_Bit loop
                        Matches := Matches
                          and then Cert.Key_Usage (Bit)
                                     = (Bits (Bits'First
                                              + Key_Usage_Bit'Pos (Bit))
                                        = '1');
                     end loop;
                     Checks.Check (Name & ": key usage", Matches);
                  end;
               end if;

            elsif Key = "eku" then
               if Field (2) = "-" then
                  Checks.Check (Name & ": no extended key usage",
                                not Cert.Has_Extended_Key_Usage);
               else
                  Checks.Check
                    (Name & ": extended key usage",
                     Cert.Has_Extended_Key_Usage
                     and then Cert.Server_Auth = (Field (2) = "1")
                     and then Cert.Any_Extended_Key_Usage
                                = (Field (3) = "1"));
               end if;

            elsif Key = "alt" then
               declare
                  Kind  : Alt_Name_Kind;
                  Value : Slice;
                  Found : Boolean;
               begin
                  Next_Alt_Name (Data, Cert, Cursor, Kind, Value, Found);
                  if not Found then
                     Checks.Fail (Name & ": alt names end early");
                  elsif Field (2) = "dns" then
                     Checks.Check (Name & ": alt name " & Field (3),
                                   Kind = DNS_Name
                                   and then Bytes (Data, Value)
                                              = Text (Field (3)));
                  elsif Field (2) = "ip" then
                     Checks.Check (Name & ": alt address " & Field (3),
                                   Kind = IP_Address
                                   and then Bytes (Data, Value)
                                              = Vector_Files.From_Hex
                                                  (Field (3)));
                  else
                     Checks.Check (Name & ": other alt name",
                                   Kind = Other_Name);
                  end if;
               end;

            elsif Key = "ski" or else Key = "aki" then
               declare
                  Has : constant Boolean :=
                          (if Key = "ski" then Cert.Has_Subject_Key_Id
                           else Cert.Has_Authority_Key_Id);
                  Id  : constant Slice :=
                          (if Key = "ski" then Cert.Subject_Key_Id
                           else Cert.Authority_Key_Id);
               begin
                  if Field (2) = "-" then
                     Checks.Check (Name & ": no " & Key, not Has);
                  else
                     Checks.Check (Name & ": has " & Key, Has);
                     Same (Key, Id, Field (2));
                  end if;
               end;

            elsif Key = "unknown_critical" then
               Checks.Check (Name & ": unknown critical extension",
                             Cert.Unknown_Critical = (Field (2) = "1"));

            elsif Key = "unsupported_constraint" then
               Checks.Check (Name & ": name or policy constraints",
                             Cert.Has_Unsupported_Constraint
                             = (Field (2) = "1"));

            elsif Key = "end" then
               declare
                  Kind  : Alt_Name_Kind;
                  Value : Slice;
                  Found : Boolean;
               begin
                  Next_Alt_Name (Data, Cert, Cursor, Kind, Value, Found);
                  Checks.Check (Name & ": no more alt names", not Found);
               end;
               Change_Check (Name, Data);
               Good := Good + 1;

            elsif Key = "verify" then
               if Signed = 0 then
                  Checks.Report ("certificates", Before,
                                 Checks.Checks_Made - Start,
                                 "checks of" & Good'Image & " certificates");
               end if;
               Verify_Check (Field (2), Field (3));

            elsif Key = "bad" then
               if Bad = 0 then
                  Checks.Report ("signatures", Before, Signed,
                                 "certificates signed");
                  Bad_Start := Checks.Failures;
               end if;
               declare
                  Bad_Data : constant Storage_Array :=
                               Vector_Files.From_Hex (Field (4));
               begin
                  Decode (Bad_Data, Cert, Result);
                  Checks.Check
                    ("bad " & Field (3) & ": " & Result'Image & " for "
                     & Field (2),
                     Result = Status'Value (Field (2)));
               end;
               Bad := Bad + 1;

            else
               Checks.Fail ("unknown line: " & Key);
            end if;
         end;
      end;
   end loop;

   Ada.Text_IO.Close (File);

   Checks.Report ("malformed certificates", Bad_Start, Bad, "refused");
   Checks.Report ("truncated and changed certificates", Before, Changed,
                  "decoded");
end Certificate_Tests;
