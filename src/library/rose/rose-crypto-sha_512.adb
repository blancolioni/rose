package body Rose.Crypto.SHA_512 is

   package Core renames Rose.Crypto.SHA_512_Core;

   Initial_State : constant Core.State_Array :=
                     (16#6A09E667F3BCC908#, 16#BB67AE8584CAA73B#,
                      16#3C6EF372FE94F82B#, 16#A54FF53A5F1D36F1#,
                      16#510E527FADE682D1#, 16#9B05688C2B3E6C1F#,
                      16#1F83D9ABFB41BD6B#, 16#5BE0CD19137E2179#);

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

end Rose.Crypto.SHA_512;
