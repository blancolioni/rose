with Rose.Crypto.AES_GCM;
with Rose.Crypto.ChaCha20_Poly1305;

with Rose.TLS.Key_Schedule;

package body Rose.TLS.Records is

   use System.Storage_Elements;
   use type Interfaces.Unsigned_64;

   package AES_GCM renames Rose.Crypto.AES_GCM;
   package ChaCha20_Poly1305 renames Rose.Crypto.ChaCha20_Poly1305;

   subtype Nonce_Type is Storage_Array (1 .. IV_Length);
   subtype Tag_Type is Storage_Array (1 .. Tag_Length);

   AES_GCM_Record_Limit : constant Interfaces.Unsigned_64 := 2 ** 24;
   --  Section 5.5 allows 2 ** 24.5 full records with one AES-GCM key.

   function Current_Nonce (Item : Protection) return Nonce_Type;
   --  The IV, xor'ed at its end with the big-endian sequence number
   --  (section 5.3).

   procedure Make_Keys (Item : in out Protection);
   --  The key and IV of the traffic secret, and sequence number 0.

   procedure Open_Data
     (Item  : Protection;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean);

   procedure Seal_Data
     (Item : Protection;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type);
   --  The suite's AEAD, with the nonce of the current sequence number.

   -----------
   -- Clear --
   -----------

   procedure Clear (Item : in out Protection) is
   begin
      Wipe (Item.Secret);
      Wipe (Item.Key);
      Wipe (Item.IV);
      Item.Sequence := 0;
      Item.Started := False;
   end Clear;

   -------------------
   -- Current_Nonce --
   -------------------

   function Current_Nonce (Item : Protection) return Nonce_Type is
      Result : Nonce_Type := Item.IV;
      Number : Interfaces.Unsigned_64 := Item.Sequence;
   begin
      for I in reverse Result'Last - 7 .. Result'Last loop
         Result (I) := Result (I) xor Storage_Element (Number mod 256);
         Number := Interfaces.Shift_Right (Number, 8);
      end loop;
      return Result;
   end Current_Nonce;

   ------------------
   -- Is_Exhausted --
   ------------------

   function Is_Exhausted (Item : Protection) return Boolean is
   begin
      return Item.Sequence = Interfaces.Unsigned_64'Last;
   end Is_Exhausted;

   ----------------
   -- Is_Started --
   ----------------

   function Is_Started (Item : Protection) return Boolean is
   begin
      return Item.Started;
   end Is_Started;

   ---------------
   -- Make_Keys --
   ---------------

   procedure Make_Keys (Item : in out Protection) is
   begin
      Key_Schedule.Traffic_Keys
        (Suite          => Item.Suite,
         Traffic_Secret => Item.Secret (1 .. Hash_Length (Item.Suite)),
         Key            => Item.Key (1 .. Key_Length (Item.Suite)),
         IV             => Item.IV);
      Item.Sequence := 0;
   end Make_Keys;

   ------------------
   -- Needs_Update --
   ------------------

   function Needs_Update (Item : Protection) return Boolean is
   begin
      case Item.Suite is
         when ChaCha20_Poly1305_SHA256 =>
            return Is_Exhausted (Item);
         when AES_128_GCM_SHA256 | AES_256_GCM_SHA384 =>
            return Item.Sequence >= AES_GCM_Record_Limit;
      end case;
   end Needs_Update;

   ----------
   -- Open --
   ----------

   procedure Open
     (Item     : in out Protection;
      Header   : Framing.Header_Bytes;
      Fragment : in out System.Storage_Elements.Storage_Array;
      Kind     : out Content_Type;
      Length   : out System.Storage_Elements.Storage_Count;
      Result   : out Outcome)
   is
      Valid : Boolean;
      Last  : Storage_Offset;
   begin
      Kind := Invalid_Content;
      Length := 0;

      if Content_Type (Header (1)) /= Application_Data_Content then
         Result := Failure (Unexpected_Message);
         return;
      elsif Fragment'Length > Max_Ciphertext_Length
        or else Fragment'Length > Max_Inner_Length + Tag_Length
      then
         Result := Failure (Record_Overflow);
         return;
      elsif Fragment'Length < Tag_Length + 1 then
         Result := Failure (Bad_Record_MAC);
         return;
      end if;

      declare
         Data : Storage_Array renames
                  Fragment (Fragment'First .. Fragment'Last - Tag_Length);
         Tag  : constant Tag_Type :=
                  Fragment (Fragment'Last - Tag_Length + 1 .. Fragment'Last);
      begin
         Open_Data (Item, Header, Data, Tag, Valid);
         if not Valid then
            Result := Failure (Bad_Record_MAC);
            return;
         end if;
         Item.Sequence := Item.Sequence + 1;

         Last := Data'Last;
         while Last >= Data'First and then Data (Last) = 0 loop
            Last := Last - 1;
         end loop;
      end;

      if Last < Fragment'First then
         Result := Failure (Unexpected_Message);
         return;
      end if;

      Kind := Content_Type (Fragment (Last));
      if Kind /= Handshake_Content
        and then Kind /= Alert_Content
        and then Kind /= Application_Data_Content
      then
         Kind := Invalid_Content;
         Result := Failure (Unexpected_Message);
         return;
      end if;

      Length := Last - Fragment'First;
      Result := Success;
   end Open;

   ---------------
   -- Open_Data --
   ---------------

   procedure Open_Data
     (Item  : Protection;
      AAD   : Storage_Array;
      Data  : in out Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
      Nonce : constant Nonce_Type := Current_Nonce (Item);
   begin
      case Item.Suite is
         when ChaCha20_Poly1305_SHA256 =>
            ChaCha20_Poly1305.Open
              (Item.Key (1 .. 32), Nonce, AAD, Data, Tag, Valid);
         when AES_128_GCM_SHA256 =>
            AES_GCM.Open
              (AES_GCM.Key_128 (Item.Key (1 .. 16)), Nonce, AAD, Data, Tag,
               Valid);
         when AES_256_GCM_SHA384 =>
            AES_GCM.Open
              (AES_GCM.Key_256 (Item.Key (1 .. 32)), Nonce, AAD, Data, Tag,
               Valid);
      end case;
   end Open_Data;

   ----------
   -- Seal --
   ----------

   procedure Seal
     (Item    : in out Protection;
      Kind    : Content_Type;
      Content : System.Storage_Elements.Storage_Array;
      Padding : System.Storage_Elements.Storage_Count;
      Into    : out System.Storage_Elements.Storage_Array)
   is
      Inner_Length : constant Storage_Count := Content'Length + 1 + Padding;
      Header       : Framing.Header_Bytes;
      First        : constant Storage_Offset :=
                       Into'First + Record_Header_Length;
      Tag          : Tag_Type;
   begin
      Framing.Put_Header
        ((Application_Data_Content, Inner_Length + Tag_Length), Header);
      Into (Into'First .. First - 1) := Header;
      Into (First .. First + Content'Length - 1) := Content;
      Into (First + Content'Length) := Storage_Element (Kind);
      Into (First + Content'Length + 1 .. First + Inner_Length - 1) :=
        (others => 0);
      Seal_Data
        (Item, Header, Into (First .. First + Inner_Length - 1), Tag);
      Into (First + Inner_Length .. Into'Last) := Tag;
      Item.Sequence := Item.Sequence + 1;
   end Seal;

   ---------------
   -- Seal_Data --
   ---------------

   procedure Seal_Data
     (Item : Protection;
      AAD  : Storage_Array;
      Data : in out Storage_Array;
      Tag  : out Tag_Type)
   is
      Nonce : constant Nonce_Type := Current_Nonce (Item);
   begin
      case Item.Suite is
         when ChaCha20_Poly1305_SHA256 =>
            ChaCha20_Poly1305.Seal (Item.Key (1 .. 32), Nonce, AAD, Data, Tag);
         when AES_128_GCM_SHA256 =>
            AES_GCM.Seal
              (AES_GCM.Key_128 (Item.Key (1 .. 16)), Nonce, AAD, Data, Tag);
         when AES_256_GCM_SHA384 =>
            AES_GCM.Seal
              (AES_GCM.Key_256 (Item.Key (1 .. 32)), Nonce, AAD, Data, Tag);
      end case;
   end Seal_Data;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item           : out Protection;
      Suite          : Cipher_Suite;
      Traffic_Secret : System.Storage_Elements.Storage_Array)
   is
   begin
      Item.Suite := Suite;
      Item.Secret := (others => 0);
      Item.Key := (others => 0);
      Item.Secret (1 .. Traffic_Secret'Length) := Traffic_Secret;
      Make_Keys (Item);
      Item.Started := True;
   end Start;

   --------------
   -- Suite_Of --
   --------------

   function Suite_Of (Item : Protection) return Cipher_Suite is
   begin
      return Item.Suite;
   end Suite_Of;

   ------------
   -- Update --
   ------------

   procedure Update (Item : in out Protection) is
      Length : constant Storage_Count := Hash_Length (Item.Suite);
      Next   : Storage_Array (1 .. Length);
   begin
      Key_Schedule.Next_Traffic_Secret
        (Hash_Of (Item.Suite), Item.Secret (1 .. Length), Next);
      Item.Secret (1 .. Length) := Next;
      Wipe (Next);
      Make_Keys (Item);
   end Update;

end Rose.TLS.Records;
