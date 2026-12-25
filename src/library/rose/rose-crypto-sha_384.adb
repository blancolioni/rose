package body Rose.Crypto.SHA_384 is

   package Core renames Rose.Crypto.SHA_512_Core;

   Initial_State : constant Core.State_Array :=
                     (16#CBBB9D5DC1059ED8#, 16#629A292A367CD507#,
                      16#9159015A3070DD17#, 16#152FECD8F70E5939#,
                      16#67332667FFC00B31#, 16#8EB44A8768581511#,
                      16#DB0C2E0D64F98FA7#, 16#47B5481DBEFA4FA4#);

   ------------
   -- Finish --
   ------------

   procedure Finish
     (Item   : in out Context;
      Result : out Digest)
   is
   begin
      Core.Finish (Item.Core, Result);
   end Finish;

   ----------
   -- Hash --
   ----------

   function Hash
     (Data : System.Storage_Elements.Storage_Array)
      return Digest
   is
      Item   : Context;
      Result : Digest;
   begin
      Initialize (Item);
      Update (Item, Data);
      Finish (Item, Result);
      return Result;
   end Hash;

   ----------------
   -- Initialize --
   ----------------

   procedure Initialize (Item : out Context) is
   begin
      Core.Initialize (Item.Core, Initial_State);
   end Initialize;

   ------------
   -- Update --
   ------------

   procedure Update
     (Item : in out Context;
      Data : System.Storage_Elements.Storage_Array)
   is
   begin
      Core.Update (Item.Core, Data);
   end Update;

end Rose.Crypto.SHA_384;
