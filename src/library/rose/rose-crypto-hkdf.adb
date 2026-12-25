with Rose.Crypto.HMAC_SHA_256;
with Rose.Crypto.HMAC_SHA_384;
with Rose.Crypto.SHA_256;
with Rose.Crypto.SHA_384;

package body Rose.Crypto.HKDF is

   use System.Storage_Elements;

   package HMAC_256 renames Rose.Crypto.HMAC_SHA_256;
   package HMAC_384 renames Rose.Crypto.HMAC_SHA_384;
   package SHA256 renames Rose.Crypto.SHA_256;
   package SHA384 renames Rose.Crypto.SHA_384;
   --  The enumeration literals SHA_256 and SHA_384 hide the packages'
   --  own names.

   type Keys (Hash : Hash_Algorithm) is
      record
         case Hash is
            when SHA_256 =>
               Key_256 : HMAC_256.Keyed;
            when SHA_384 =>
               Key_384 : HMAC_384.Keyed;
         end case;
      end record;
   --  An HMAC key for one of the hashes.

   procedure Set_Key
     (Item : out Keys;
      Key  : Storage_Array);

   procedure Authenticate
     (Item    : Keys;
      Message : Storage_Array;
      Result  : out Storage_Array)
     with Pre => Result'Length = Hash_Length (Item.Hash);

   ------------------
   -- Authenticate --
   ------------------

   procedure Authenticate
     (Item    : Keys;
      Message : Storage_Array;
      Result  : out Storage_Array)
   is
   begin
      case Item.Hash is
         when SHA_256 =>
            declare
               Digest : SHA256.Digest;
            begin
               HMAC_256.Authenticate (Item.Key_256, Message, Digest);
               Result := Digest;
            end;
         when SHA_384 =>
            declare
               Digest : SHA384.Digest;
            begin
               HMAC_384.Authenticate (Item.Key_384, Message, Digest);
               Result := Digest;
            end;
      end case;
   end Authenticate;

   ------------
   -- Expand --
   ------------

   procedure Expand
     (Hash             : Hash_Algorithm;
      Pseudorandom_Key : System.Storage_Elements.Storage_Array;
      Info             : System.Storage_Elements.Storage_Array;
      Result           : out System.Storage_Elements.Storage_Array)
   is
      Length  : constant Storage_Count := Hash_Length (Hash);
      Key     : Keys (Hash);
      Message : Storage_Array (1 .. Length + Info'Length + 1);
      --  T(I - 1) | Info | I, from First; T(0) is empty.
      First   : Storage_Offset := Length + 1;
      Block   : Storage_Array (1 .. Length);
      Next    : Storage_Offset := Result'First;
      Counter : Storage_Element := 1;
   begin
      Set_Key (Key, Pseudorandom_Key);
      Message (Length + 1 .. Length + Info'Length) := Info;

      while Next <= Result'Last loop
         Message (Message'Last) := Counter;
         Authenticate (Key, Message (First .. Message'Last), Block);

         declare
            Count : constant Storage_Count :=
                      Storage_Count'Min (Length, Result'Last - Next + 1);
         begin
            Result (Next .. Next + Count - 1) := Block (1 .. Count);
            Next := Next + Count;
         end;

         Message (1 .. Length) := Block;
         First := 1;
         Counter := Counter + 1;
      end loop;
   end Expand;

   -------------
   -- Extract --
   -------------

   procedure Extract
     (Hash             : Hash_Algorithm;
      Salt             : System.Storage_Elements.Storage_Array;
      Key_Material     : System.Storage_Elements.Storage_Array;
      Pseudorandom_Key : out System.Storage_Elements.Storage_Array)
   is
      Key : Keys (Hash);
   begin
      Set_Key (Key, Salt);
      Authenticate (Key, Key_Material, Pseudorandom_Key);
   end Extract;

   -------------
   -- Set_Key --
   -------------

   procedure Set_Key
     (Item : out Keys;
      Key  : Storage_Array)
   is
   begin
      case Item.Hash is
         when SHA_256 =>
            HMAC_256.Set_Key (Item.Key_256, Key);
         when SHA_384 =>
            HMAC_384.Set_Key (Item.Key_384, Key);
      end case;
   end Set_Key;

end Rose.Crypto.HKDF;
