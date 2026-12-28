with Rose.Crypto.ECDSA;

package body Rose.Packages.Signatures is

   use System.Storage_Elements;

   function Hash (Text : String) return Rose.Crypto.SHA_256.Digest;
   --  The SHA-256 of Text's bytes

   -----------
   -- Check --
   -----------

   function Check
     (Manifest_Text : String;
      Signature     : System.Storage_Elements.Storage_Array;
      Keys          : Trusted_Key_Array;
      Kind          : Rose.Packages.Versions.Version_Kind)
      return Check_Result
   is
      use all type Rose.Packages.Versions.Version_Kind;
      Result : constant Check_Result :=
        Verify (Manifest_Text, Signature, Keys);
   begin
      if Result /= Verified then
         return Result;
      end if;

      case Keys (Signer (Signature, Keys)).Use_As is
         when Test_Key =>
            null;
         when Release_Key =>
            if Kind in Development_Version | Nightly_Version then
               return Development_By_Release_Key;
            end if;
         when Nightly_Key =>
            if Kind /= Nightly_Version then
               return Not_Nightly_By_Nightly_Key;
            end if;
      end case;

      return Verified;
   end Check;

   ----------
   -- Hash --
   ----------

   function Hash (Text : String) return Rose.Crypto.SHA_256.Digest is
      Chunk_Length : constant := 256;
      Context      : Rose.Crypto.SHA_256.Context;
      Chunk        : Storage_Array (1 .. Chunk_Length);
      Position     : Positive := Text'First;
      Result       : Rose.Crypto.SHA_256.Digest;
   begin
      Rose.Crypto.SHA_256.Initialize (Context);

      while Position <= Text'Last loop
         declare
            Count : constant Positive :=
              Natural'Min (Chunk_Length, Text'Last - Position + 1);
         begin
            for I in 1 .. Count loop
               Chunk (Storage_Offset (I)) :=
                 Character'Pos (Text (Position + I - 1));
            end loop;
            Rose.Crypto.SHA_256.Update
              (Context, Chunk (1 .. Storage_Offset (Count)));
            Position := Position + Count;
         end;
      end loop;

      Rose.Crypto.SHA_256.Finish (Context, Result);
      return Result;
   end Hash;

   ------------
   -- Key_Id --
   ------------

   function Key_Id (Point : Public_Point) return Rose.Crypto.SHA_256.Digest
   is (Rose.Crypto.SHA_256.Hash (Point));

   ------------
   -- Signer --
   ------------

   function Signer
     (Signature : System.Storage_Elements.Storage_Array;
      Keys      : Trusted_Key_Array)
      return Natural
   is
   begin
      if Signature'Length /= Signature_Length then
         return 0;
      end if;

      declare
         Id : constant Storage_Array :=
           Signature (Signature'First .. Signature'First + 31);
      begin
         for Index in Keys'Range loop
            if Key_Id (Keys (Index).Point) = Id then
               return Index;
            end if;
         end loop;
      end;

      return 0;
   end Signer;

   ------------
   -- Verify --
   ------------

   function Verify
     (Text      : String;
      Signature : System.Storage_Elements.Storage_Array;
      Keys      : Trusted_Key_Array)
      return Check_Result
   is
      Key : Natural;
   begin
      if Signature'Length /= Signature_Length then
         return Wrong_Length;
      end if;

      Key := Signer (Signature, Keys);
      if Key = 0 then
         return Untrusted_Key;
      end if;

      if not Rose.Crypto.ECDSA.Verify
        (On         => Rose.Crypto.ECDSA.P_256,
         Public_Key => Storage_Array'(1 => 16#04#) & Keys (Key).Point,
         Digest     => Hash (Text),
         Signature  =>
           Signature (Signature'First + 32 .. Signature'Last))
      then
         return Not_Verified;
      end if;

      return Verified;
   end Verify;

end Rose.Packages.Signatures;
