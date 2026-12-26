with Rose.Crypto.HMAC_SHA_256;
with Rose.Crypto.HMAC_SHA_384;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;

package body Rose.TLS.Key_Schedule is

   use System.Storage_Elements;
   use all type Rose.Crypto.HKDF.Hash_Algorithm;

   package HKDF renames Rose.Crypto.HKDF;
   package HMAC256 renames Rose.Crypto.HMAC_SHA_256;
   package HMAC384 renames Rose.Crypto.HMAC_SHA_384;
   package SHA256 renames Rose.Crypto.SHA_256;
   package SHA384 renames Rose.Crypto.SHA_384;
   --  The enumeration literals SHA_256 and SHA_384 hide the packages'
   --  own names.

   Prefix : constant String := "tls13 ";

   procedure Next_Stage_Secret
     (Item         : in out Schedule;
      Key_Material : Storage_Array);
   --  Replace the secret of Item with HKDF-Extract of Key_Material, with
   --  Derive-Secret (Secret, "derived", "") as the salt.

   function Length_Of (Item : Schedule) return Storage_Count
   is (Hash_Length (Item.Suite));

   -----------------------
   -- Add_Shared_Secret --
   -----------------------

   procedure Add_Shared_Secret
     (Item          : in out Schedule;
      Shared_Secret : System.Storage_Elements.Storage_Array)
   is
   begin
      Next_Stage_Secret (Item, Shared_Secret);
      Item.Phase := Handshake;
   end Add_Shared_Secret;

   ---------------------------------
   -- Application_Traffic_Secrets --
   ---------------------------------

   procedure Application_Traffic_Secrets
     (Item            : Schedule;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Client          : out System.Storage_Elements.Storage_Array;
      Server          : out System.Storage_Elements.Storage_Array)
   is
      Hash   : constant Hash_Algorithm := Hash_Of (Item.Suite);
      Secret : Storage_Array renames Item.Secret (1 .. Length_Of (Item));
   begin
      Derive_Secret (Hash, Secret, "c ap traffic", Transcript_Hash, Client);
      Derive_Secret (Hash, Secret, "s ap traffic", Transcript_Hash, Server);
   end Application_Traffic_Secrets;

   -----------
   -- Clear --
   -----------

   procedure Clear (Item : in out Schedule) is
   begin
      Wipe (Item.Secret);
      Item.Phase := Cleared;
   end Clear;

   -------------------
   -- Current_Stage --
   -------------------

   function Current_Stage (Item : Schedule) return Stage is
   begin
      return Item.Phase;
   end Current_Stage;

   --------------------------
   -- Derive_Master_Secret --
   --------------------------

   procedure Derive_Master_Secret (Item : in out Schedule) is
      Zeros : constant Storage_Array (1 .. Length_Of (Item)) :=
                (others => 0);
   begin
      Next_Stage_Secret (Item, Zeros);
      Item.Phase := Master;
   end Derive_Master_Secret;

   -------------------
   -- Derive_Secret --
   -------------------

   procedure Derive_Secret
     (Hash            : Hash_Algorithm;
      Secret          : System.Storage_Elements.Storage_Array;
      Label           : String;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Result          : out System.Storage_Elements.Storage_Array)
   is
   begin
      Expand_Label (Hash, Secret, Label, Transcript_Hash, Result);
   end Derive_Secret;

   ------------------
   -- Expand_Label --
   ------------------

   procedure Expand_Label
     (Hash    : Hash_Algorithm;
      Secret  : System.Storage_Elements.Storage_Array;
      Label   : String;
      Context : System.Storage_Elements.Storage_Array;
      Result  : out System.Storage_Elements.Storage_Array)
   is
      Label_Length : constant Storage_Count := Prefix'Length + Label'Length;
      Info         : Storage_Array
                       (1 .. 2 + 1 + Label_Length + 1 + Context'Length);
      --  The HkdfLabel: the length of Result in two bytes, then the
      --  label and the context, each after its length in a byte.
      Next         : Storage_Offset := 4;
   begin
      Info (1) := Storage_Element (Result'Length / 256);
      Info (2) := Storage_Element (Result'Length mod 256);
      Info (3) := Storage_Element (Label_Length);
      for Ch of Prefix loop
         Info (Next) := Character'Pos (Ch);
         Next := Next + 1;
      end loop;
      for Ch of Label loop
         Info (Next) := Character'Pos (Ch);
         Next := Next + 1;
      end loop;
      Info (Next) := Storage_Element (Context'Length);
      Info (Next + 1 .. Info'Last) := Context;
      HKDF.Expand (Hash, Secret, Info, Result);
   end Expand_Label;

   ------------------
   -- Finished_Key --
   ------------------

   procedure Finished_Key
     (Hash     : Hash_Algorithm;
      Base_Key : System.Storage_Elements.Storage_Array;
      Result   : out System.Storage_Elements.Storage_Array)
   is
      No_Context : constant Storage_Array (1 .. 0) := (others => 0);
   begin
      Expand_Label (Hash, Base_Key, "finished", No_Context, Result);
   end Finished_Key;

   -------------------------------
   -- Handshake_Traffic_Secrets --
   -------------------------------

   procedure Handshake_Traffic_Secrets
     (Item            : Schedule;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Client          : out System.Storage_Elements.Storage_Array;
      Server          : out System.Storage_Elements.Storage_Array)
   is
      Hash   : constant Hash_Algorithm := Hash_Of (Item.Suite);
      Secret : Storage_Array renames Item.Secret (1 .. Length_Of (Item));
   begin
      Derive_Secret (Hash, Secret, "c hs traffic", Transcript_Hash, Client);
      Derive_Secret (Hash, Secret, "s hs traffic", Transcript_Hash, Server);
   end Handshake_Traffic_Secrets;

   -----------------------
   -- Next_Stage_Secret --
   -----------------------

   procedure Next_Stage_Secret
     (Item         : in out Schedule;
      Key_Material : Storage_Array)
   is
      Hash    : constant Hash_Algorithm := Hash_Of (Item.Suite);
      Length  : constant Storage_Count := Length_Of (Item);
      None    : constant Storage_Array (1 .. 0) := (others => 0);
      Empty   : Storage_Array (1 .. Length);
      --  The hash of no messages.
      Derived : Storage_Array (1 .. Length);
   begin
      case Hash is
         when SHA_256 =>
            Empty := SHA256.Hash (None);
         when SHA_384 =>
            Empty := SHA384.Hash (None);
      end case;
      Derive_Secret
        (Hash, Item.Secret (1 .. Length), "derived", Empty, Derived);
      HKDF.Extract (Hash, Derived, Key_Material, Item.Secret (1 .. Length));
      Wipe (Derived);
   end Next_Stage_Secret;

   -------------------------
   -- Next_Traffic_Secret --
   -------------------------

   procedure Next_Traffic_Secret
     (Hash    : Hash_Algorithm;
      Current : System.Storage_Elements.Storage_Array;
      Result  : out System.Storage_Elements.Storage_Array)
   is
      No_Context : constant Storage_Array (1 .. 0) := (others => 0);
   begin
      Expand_Label (Hash, Current, "traffic upd", No_Context, Result);
   end Next_Traffic_Secret;

   -----------
   -- Start --
   -----------

   procedure Start
     (Item  : out Schedule;
      Suite : Cipher_Suite)
   is
      Length : constant Storage_Count := Hash_Length (Suite);
      Zeros  : constant Storage_Array (1 .. Length) := (others => 0);
   begin
      Item.Suite := Suite;
      Item.Secret := (others => 0);
      HKDF.Extract
        (Hash_Of (Suite), Zeros, Zeros, Item.Secret (1 .. Length));
      Item.Phase := Early;
   end Start;

   --------------
   -- Suite_Of --
   --------------

   function Suite_Of (Item : Schedule) return Cipher_Suite is
   begin
      return Item.Suite;
   end Suite_Of;

   ------------------
   -- Traffic_Keys --
   ------------------

   procedure Traffic_Keys
     (Suite          : Cipher_Suite;
      Traffic_Secret : System.Storage_Elements.Storage_Array;
      Key            : out System.Storage_Elements.Storage_Array;
      IV             : out System.Storage_Elements.Storage_Array)
   is
      Hash       : constant Hash_Algorithm := Hash_Of (Suite);
      No_Context : constant Storage_Array (1 .. 0) := (others => 0);
   begin
      Expand_Label (Hash, Traffic_Secret, "key", No_Context, Key);
      Expand_Label (Hash, Traffic_Secret, "iv", No_Context, IV);
   end Traffic_Keys;

   -----------------
   -- Verify_Data --
   -----------------

   procedure Verify_Data
     (Hash            : Hash_Algorithm;
      Finished_Key    : System.Storage_Elements.Storage_Array;
      Transcript_Hash : System.Storage_Elements.Storage_Array;
      Result          : out System.Storage_Elements.Storage_Array)
   is
   begin
      case Hash is
         when SHA_256 =>
            Result := HMAC256.HMAC (Finished_Key, Transcript_Hash);
         when SHA_384 =>
            Result := HMAC384.HMAC (Finished_Key, Transcript_Hash);
      end case;
   end Verify_Data;

end Rose.TLS.Key_Schedule;
