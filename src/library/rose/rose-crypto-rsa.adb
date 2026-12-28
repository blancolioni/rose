with Rose.Crypto.Big_Numbers;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;
with Rose.Crypto.SHA_512;

package body Rose.Crypto.RSA is

   use System.Storage_Elements;

   package Big renames Rose.Crypto.Big_Numbers;
   package SHA256 renames Rose.Crypto.SHA_256;
   package SHA384 renames Rose.Crypto.SHA_384;
   package SHA512 renames Rose.Crypto.SHA_512;
   --  The enumeration literals SHA_256, SHA_384 and SHA_512 hide the
   --  packages' own names.

   type Hash_Context (Hash : Hash_Algorithm) is
      record
         case Hash is
            when SHA_256 =>
               Context_256 : SHA256.Context;
            when SHA_384 =>
               Context_384 : SHA384.Context;
            when SHA_512 =>
               Context_512 : SHA512.Context;
         end case;
      end record;
   --  A hash being computed with Item.Hash: Start, Add the data, and
   --  then Finish. PSS hashes with the hash it verifies for.

   procedure Start (Item : in out Hash_Context);

   procedure Add
     (Item : in out Hash_Context;
      Data : Storage_Array);

   procedure Finish
     (Item   : in out Hash_Context;
      Result : out Storage_Array)
     with Pre => Result'Length = Digest_Length (Item.Hash);

   function Digest_Info_Prefix
     (Hash : Hash_Algorithm)
      return Storage_Array;
   --  The DER of a DigestInfo for Hash up to the digest itself:
   --  SEQUENCE { SEQUENCE { OID, NULL }, OCTET STRING }.

   function Modulus_Length (Modulus : Storage_Array) return Storage_Count;
   --  The number of bytes in Modulus after its leading zeros.

   function Key_Length (Modulus : Storage_Array) return Storage_Count
   is (if Modulus_Length (Modulus) in 1 .. Max_Modulus_Bits / 8
       then Modulus_Length (Modulus)
       else 0);
   --  Modulus_Length (Modulus), or 0 if no key is that long, so that a
   --  buffer sized by it is never larger than the largest key's, however
   --  long the modulus that a certificate gives (#2343).

   procedure MGF1
     (Hash : Hash_Algorithm;
      Seed : Storage_Array;
      Mask : out Storage_Array);
   --  Mask is MGF1 (RFC 8017, B.2.1) with Hash of Seed, as long as Mask
   --  is.

   procedure Recover
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Signature : Storage_Array;
      Message   : out Storage_Array;
      Bits      : out Natural;
      Valid     : out Boolean)
     with Pre => Message'Length = Modulus_Length (Modulus);
   --  Check the key and the signature's length and range, and then make
   --  Message Signature ** Exponent mod Modulus, in as many bytes as the
   --  modulus has (RFC 8017, 8.1.2 and 8.2.2, steps 1 and 2). Bits is the
   --  number of bits in the modulus. Valid is False, and Message and Bits
   --  are undefined, if the key is not one this package verifies with or
   --  the signature is the wrong length or not below the modulus.

   ---------
   -- Add --
   ---------

   procedure Add
     (Item : in out Hash_Context;
      Data : Storage_Array)
   is
   begin
      case Item.Hash is
         when SHA_256 =>
            SHA256.Update (Item.Context_256, Data);
         when SHA_384 =>
            SHA384.Update (Item.Context_384, Data);
         when SHA_512 =>
            SHA512.Update (Item.Context_512, Data);
      end case;
   end Add;

   ------------------------
   -- Digest_Info_Prefix --
   ------------------------

   function Digest_Info_Prefix
     (Hash : Hash_Algorithm)
      return Storage_Array
   is
      Last : constant Storage_Element :=
               (case Hash is
                   when SHA_256 => 1,
                   when SHA_384 => 2,
                   when SHA_512 => 3);
   begin
      return (16#30#, 17 + Storage_Element (Digest_Length (Hash)),
              16#30#, 16#0D#,
              16#06#, 16#09#,
              16#60#, 16#86#, 16#48#, 16#01#, 16#65#, 16#03#, 16#04#, 16#02#,
              Last,
              16#05#, 16#00#,
              16#04#, Storage_Element (Digest_Length (Hash)));
   end Digest_Info_Prefix;

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Item   : in out Hash_Context;
      Result : out Storage_Array)
   is
   begin
      case Item.Hash is
         when SHA_256 =>
            declare
               Digest : SHA256.Digest;
            begin
               SHA256.Finish (Item.Context_256, Digest);
               Result := Digest;
            end;
         when SHA_384 =>
            declare
               Digest : SHA384.Digest;
            begin
               SHA384.Finish (Item.Context_384, Digest);
               Result := Digest;
            end;
         when SHA_512 =>
            declare
               Digest : SHA512.Digest;
            begin
               SHA512.Finish (Item.Context_512, Digest);
               Result := Digest;
            end;
      end case;
   end Finish;

   ----------
   -- MGF1 --
   ----------

   procedure MGF1
     (Hash : Hash_Algorithm;
      Seed : Storage_Array;
      Mask : out Storage_Array)
   is
      Next    : Storage_Offset := Mask'First;
      Counter : Natural := 0;
   begin
      while Next <= Mask'Last loop
         declare
            Item   : Hash_Context (Hash);
            Block  : Storage_Array (1 .. Digest_Length (Hash));
            Count  : constant Storage_Array (1 .. 4) :=
                       (Storage_Element (Counter / 2 ** 24 mod 256),
                        Storage_Element (Counter / 2 ** 16 mod 256),
                        Storage_Element (Counter / 2 ** 8 mod 256),
                        Storage_Element (Counter mod 256));
            Length : constant Storage_Count :=
                       Storage_Count'Min
                         (Block'Length, Mask'Last - Next + 1);
         begin
            Start (Item);
            Add (Item, Seed);
            Add (Item, Count);
            Finish (Item, Block);
            Mask (Next .. Next + Length - 1) := Block (1 .. Length);
            Next := Next + Length;
            Counter := Counter + 1;
         end;
      end loop;
   end MGF1;

   --------------------
   -- Modulus_Length --
   --------------------

   function Modulus_Length (Modulus : Storage_Array) return Storage_Count is
   begin
      for I in Modulus'Range loop
         if Modulus (I) /= 0 then
            return Modulus'Last - I + 1;
         end if;
      end loop;
      return 0;
   end Modulus_Length;

   -------------
   -- Recover --
   -------------

   procedure Recover
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Signature : Storage_Array;
      Message   : out Storage_Array;
      Bits      : out Natural;
      Valid     : out Boolean)
   is
      Length : constant Storage_Count := Message'Length;
   begin
      Bits := 0;
      Valid := False;

      if Length not in 1 .. Max_Modulus_Bits / 8
        or else Signature'Length /= Length
      then
         return;
      end if;

      declare
         Limbs : constant Big.Limb_Count := Big.Limbs_For (Length);
         N     : Big.Number (Limbs);
         E     : Big.Number (Limbs);
         S     : Big.Number (Limbs);
         Fits  : Boolean;
      begin
         Big.From_Bytes (Modulus, N, Fits);
         pragma Assert (Fits);
         Bits := Big.Bit_Length (N);
         if Bits not in Min_Modulus_Bits .. Max_Modulus_Bits
           or else not Big.Is_Odd (N)
         then
            return;
         end if;

         Big.From_Bytes (Exponent, E, Fits);
         if not Fits
           or else not Big.Is_Odd (E)
           or else Big.Bit_Length (E) not in 2 .. Max_Exponent_Bits
           or else not Big.Less_Than (E, N)
         then
            return;
         end if;

         Big.From_Bytes (Signature, S, Fits);
         if not Fits or else not Big.Less_Than (S, N) then
            return;
         end if;

         Message := Big.To_Bytes (Big.Power (S, E, Big.To_Modulus (N)),
                                  Length);
         Valid := True;
      end;
   end Recover;

   -----------
   -- Start --
   -----------

   procedure Start (Item : in out Hash_Context) is
   begin
      case Item.Hash is
         when SHA_256 =>
            SHA256.Initialize (Item.Context_256);
         when SHA_384 =>
            SHA384.Initialize (Item.Context_384);
         when SHA_512 =>
            SHA512.Initialize (Item.Context_512);
      end case;
   end Start;

   ------------------
   -- Verify_PKCS1 --
   ------------------

   function Verify_PKCS1
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Hash      : Hash_Algorithm;
      Digest    : Storage_Array;
      Signature : Storage_Array)
      return Boolean
   is
      Length  : constant Storage_Count := Key_Length (Modulus);
      Message : Storage_Array (1 .. Length);
      Bits    : Natural;
      Valid   : Boolean;
   begin
      if Length = 0 then
         return False;
      end if;

      Recover (Modulus, Exponent, Signature, Message, Bits, Valid);
      if not Valid then
         return False;
      end if;

      --  RFC 8017, 9.2: 00 01 FF ... FF 00 DigestInfo, with at least eight
      --  bytes of FF, which a modulus of 2048 bits leaves room for.

      declare
         Prefix   : constant Storage_Array := Digest_Info_Prefix (Hash);
         Padding  : constant Storage_Count :=
                      Length - Prefix'Length - Digest'Length - 3;
         Expected : constant Storage_Array :=
                      (16#00#, 16#01#)
                      & Storage_Array'(1 .. Padding => 16#FF#)
                      & Storage_Array'(1 => 16#00#)
                      & Prefix & Digest;
      begin
         return Equal (Message, Expected);
      end;
   end Verify_PKCS1;

   ----------------
   -- Verify_PSS --
   ----------------

   function Verify_PSS
     (Modulus   : Storage_Array;
      Exponent  : Storage_Array;
      Hash      : Hash_Algorithm;
      Digest    : Storage_Array;
      Signature : Storage_Array)
      return Boolean
   is
      Length  : constant Storage_Count := Key_Length (Modulus);
      Message : Storage_Array (1 .. Length);
      Bits    : Natural;
      Valid   : Boolean;
   begin
      if Length = 0 then
         return False;
      end if;

      Recover (Modulus, Exponent, Signature, Message, Bits, Valid);
      if not Valid then
         return False;
      end if;

      --  RFC 8017, 9.1.2. The encoded message has one bit fewer than the
      --  modulus, so when the modulus fills its bytes exactly, the first
      --  byte must be zero and is not part of it.

      declare
         Hash_Length : constant Storage_Count := Digest_Length (Hash);
         Salt_Length : constant Storage_Count := Hash_Length;
         EM_Bits     : constant Natural := Bits - 1;
         EM_Length   : constant Storage_Count :=
                         Storage_Count ((EM_Bits + 7) / 8);
         EM_First    : constant Storage_Offset := Length - EM_Length + 1;
         DB_Length   : constant Storage_Count :=
                         EM_Length - Hash_Length - 1;
         Unused_Bits : constant Natural := 8 * Natural (EM_Length) - EM_Bits;
         Used_Mask   : constant Storage_Element :=
                         16#FF# / 2 ** Unused_Bits;
         Masked_DB   : Storage_Array renames
                         Message (EM_First .. EM_First + DB_Length - 1);
         H           : Storage_Array renames
                         Message (EM_First + DB_Length
                                    .. EM_First + DB_Length
                                       + Hash_Length - 1);
         DB          : Storage_Array (1 .. DB_Length);
         Zeros       : constant Storage_Count :=
                         DB_Length - Salt_Length - 1;
      begin
         if EM_First = 2 and then Message (1) /= 0 then
            return False;
         end if;

         if EM_Length < Hash_Length + Salt_Length + 2
           or else Message (Length) /= 16#BC#
           or else (Masked_DB (Masked_DB'First) and not Used_Mask) /= 0
         then
            return False;
         end if;

         MGF1 (Hash, H, DB);
         for I in DB'Range loop
            DB (I) := DB (I) xor Masked_DB (Masked_DB'First + I - 1);
         end loop;
         DB (1) := DB (1) and Used_Mask;

         if (for some I in 1 .. Zeros => DB (I) /= 0)
           or else DB (Zeros + 1) /= 16#01#
         then
            return False;
         end if;

         declare
            Item     : Hash_Context (Hash);
            Expected : Storage_Array (1 .. Hash_Length);
         begin
            Start (Item);
            Add (Item, (1 .. 8 => 0));
            Add (Item, Digest);
            Add (Item, DB (Zeros + 2 .. DB_Length));
            Finish (Item, Expected);
            return Equal (H, Expected);
         end;
      end;
   end Verify_PSS;

end Rose.Crypto.RSA;
