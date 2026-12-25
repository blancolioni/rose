with Interfaces;

package body Rose.Crypto.ChaCha20_Poly1305 is

   use System.Storage_Elements;

   procedure Make_Tag
     (K      : Key;
      N      : Nonce;
      AAD    : Storage_Array;
      Cipher : Storage_Array;
      Result : out Tag_Type);
   --  The tag of AAD and Cipher (RFC 8439, 2.8): Poly1305, with the key
   --  from ChaCha20's block 0, of AAD, padding, Cipher, padding, and the
   --  two lengths as 64-bit little-endian numbers.

   procedure Wipe (Item : in out Storage_Array)
     with No_Inline;
   --  Clear Item through a volatile view, which the compiler can't leave
   --  out as a store to an object that is never read again.

   --------------
   -- Make_Tag --
   --------------

   procedure Make_Tag
     (K      : Key;
      N      : Nonce;
      AAD    : Storage_Array;
      Cipher : Storage_Array;
      Result : out Tag_Type)
   is
      use Interfaces;

      Block : Rose.Crypto.ChaCha20.Block;
      MAC   : Rose.Crypto.Poly1305.Context;

      function Length_Of (Data : Storage_Array) return Storage_Array;
      --  Data'Length in eight bytes, little-endian.

      ---------------
      -- Length_Of --
      ---------------

      function Length_Of (Data : Storage_Array) return Storage_Array is
         Length : constant Unsigned_64 := Unsigned_64 (Data'Length);
         Bytes  : Storage_Array (1 .. 8);
      begin
         for I in Bytes'Range loop
            Bytes (I) :=
              Storage_Element
                (Shift_Right (Length, 8 * Natural (I - 1)) and 16#FF#);
         end loop;
         return Bytes;
      end Length_Of;

   begin
      Rose.Crypto.ChaCha20.Block_Function (K, 0, N, Block);
      Rose.Crypto.Poly1305.Initialize
        (MAC, Block (1 .. Rose.Crypto.Poly1305.Key_Length));
      Wipe (Block);

      Rose.Crypto.Poly1305.Update (MAC, AAD);
      Rose.Crypto.Poly1305.Pad (MAC);
      Rose.Crypto.Poly1305.Update (MAC, Cipher);
      Rose.Crypto.Poly1305.Pad (MAC);
      Rose.Crypto.Poly1305.Update (MAC, Length_Of (AAD));
      Rose.Crypto.Poly1305.Update (MAC, Length_Of (Cipher));
      Rose.Crypto.Poly1305.Finish (MAC, Result);
   end Make_Tag;

   ----------
   -- Open --
   ----------

   procedure Open
     (K     : Key;
      N     : Nonce;
      AAD   : System.Storage_Elements.Storage_Array;
      Data  : in out System.Storage_Elements.Storage_Array;
      Tag   : Tag_Type;
      Valid : out Boolean)
   is
      Expected : Tag_Type;
   begin
      Make_Tag (K, N, AAD, Data, Expected);
      Valid := Equal (Expected, Tag);
      if Valid then
         Rose.Crypto.ChaCha20.Xor_Keystream (K, 1, N, Data);
      end if;
   end Open;

   ----------
   -- Seal --
   ----------

   procedure Seal
     (K    : Key;
      N    : Nonce;
      AAD  : System.Storage_Elements.Storage_Array;
      Data : in out System.Storage_Elements.Storage_Array;
      Tag  : out Tag_Type)
   is
   begin
      Rose.Crypto.ChaCha20.Xor_Keystream (K, 1, N, Data);
      Make_Tag (K, N, AAD, Data, Tag);
   end Seal;

   ----------
   -- Wipe --
   ----------

   procedure Wipe (Item : in out Storage_Array) is
      View : Storage_Array (Item'Range)
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

end Rose.Crypto.ChaCha20_Poly1305;
