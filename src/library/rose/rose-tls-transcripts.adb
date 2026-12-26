package body Rose.TLS.Transcripts is

   use System.Storage_Elements;
   use all type Rose.Crypto.HKDF.Hash_Algorithm;

   package SHA256 renames Rose.Crypto.SHA_256;
   package SHA384 renames Rose.Crypto.SHA_384;
   --  The enumeration literals SHA_256 and SHA_384 hide the packages'
   --  own names.

   ---------
   -- Add --
   ---------

   procedure Add
     (Item    : in out Transcript;
      Message : System.Storage_Elements.Storage_Array)
   is
   begin
      if not Item.Chosen or else Item.Hash = SHA_256 then
         SHA256.Update (Item.Hash256, Message);
      end if;
      if not Item.Chosen or else Item.Hash = SHA_384 then
         SHA384.Update (Item.Hash384, Message);
      end if;
   end Add;

   ------------
   -- Choose --
   ------------

   procedure Choose
     (Item : in out Transcript;
      Hash : Hash_Algorithm)
   is
   begin
      Item.Chosen := True;
      Item.Hash := Hash;
   end Choose;

   -------------
   -- Current --
   -------------

   procedure Current
     (Item   : Transcript;
      Result : out System.Storage_Elements.Storage_Array)
   is
   begin
      case Item.Hash is
         when SHA_256 =>
            declare
               Copy   : SHA256.Context := Item.Hash256;
               Digest : SHA256.Digest;
            begin
               SHA256.Finish (Copy, Digest);
               Result := Digest;
            end;
         when SHA_384 =>
            declare
               Copy   : SHA384.Context := Item.Hash384;
               Digest : SHA384.Digest;
            begin
               SHA384.Finish (Copy, Digest);
               Result := Digest;
            end;
      end case;
   end Current;

   -------------
   -- Hash_Of --
   -------------

   function Hash_Of (Item : Transcript) return Hash_Algorithm is
   begin
      return Item.Hash;
   end Hash_Of;

   ---------------
   -- Is_Chosen --
   ---------------

   function Is_Chosen (Item : Transcript) return Boolean is
   begin
      return Item.Chosen;
   end Is_Chosen;

   -------------------------
   -- Restart_After_Retry --
   -------------------------

   procedure Restart_After_Retry (Item : in out Transcript) is
      Length : constant Storage_Count :=
                 Rose.Crypto.HKDF.Hash_Length (Item.Hash);
      Digest : Storage_Array (1 .. Length);
      Header : constant Storage_Array (1 .. Handshake_Header_Length) :=
                 (Storage_Element (Message_Hash), 0, 0,
                  Storage_Element (Length));
      Hash   : constant Hash_Algorithm := Item.Hash;
   begin
      Current (Item, Digest);
      Start (Item);
      Choose (Item, Hash);
      Add (Item, Header);
      Add (Item, Digest);
   end Restart_After_Retry;

   -----------
   -- Start --
   -----------

   procedure Start (Item : out Transcript) is
   begin
      Item.Chosen := False;
      Item.Hash := SHA_256;
      SHA256.Initialize (Item.Hash256);
      SHA384.Initialize (Item.Hash384);
   end Start;

end Rose.TLS.Transcripts;
