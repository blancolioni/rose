with Rose.Crypto.HMAC_SHA_256;

package body Random.Engines is

   subtype Word_Bytes is Storage_Array (1 .. 8);

   Extract_Label : constant Storage_Array := (16#65#, 16#78#);  --  "ex"
   Reset_Label   : constant Storage_Array := (16#72#, 16#73#);  --  "rs"
   Mix_Label     : constant Storage_Array := (16#6D#, 16#78#);  --  "mx"
   Restore_Label : constant Storage_Array := (16#72#, 16#64#);  --  "rd"
   --  Each use of the HMAC has its own label, so that no two of them can
   --  be made to hash the same message.

   function Bytes_Of (Value : Unsigned_64) return Word_Bytes;
   --  Value's eight bytes, least significant first.

   procedure Credit_Bits
     (Item   : in out Engine;
      Bits   : Natural;
      Seeded : out Boolean);
   --  Add Bits to the credit, and seed the engine if it isn't seeded and
   --  the credit is full.

   procedure Take_Pool (Item : in out Engine);
   --  Replace the key with one from the old key, the pool and the
   --  generation, and start the pool again, with no credit.

   ---------
   -- Add --
   ---------

   procedure Add
     (Item   : in out Engine;
      Source : Source_Number;
      Data   : Storage_Array;
      Stamp  : Unsigned_64)
   is
      Header  : constant Storage_Array :=
                  Storage_Array'(1 => Storage_Element (Source))
                  & Bytes_Of (Item.Counter)
                  & Bytes_Of (Unsigned_64 (Data'Length));
   begin
      Item.Pool :=
        Rose.Crypto.HMAC_SHA_256.HMAC
          (Item.Pool, Header & Data & Bytes_Of (Stamp));
      Item.Counter := Item.Counter + 1;
   end Add;

   ------------------
   -- Add_Credited --
   ------------------

   procedure Add_Credited
     (Item   : in out Engine;
      Feed   : Feed_Number;
      Data   : Storage_Array;
      Bits   : Natural;
      Stamp  : Unsigned_64;
      Ticks  : Unsigned_64;
      Seeded : out Boolean)
   is
      Second : constant Unsigned_64 := Ticks / Ticks_Per_Second;
      Slot   : Window renames Item.Windows (Feed);
      Allow  : Natural;
   begin
      Add (Item, Feed, Data, Stamp);

      if Slot.Second /= Second then
         Slot := (Second => Second, Used => 0);
      end if;

      Allow := Natural'Min (Bits, Natural (Data'Length / Bytes_Per_Bit));
      Allow := Natural'Min (Allow, Max_Bits_Per_Second - Slot.Used);
      Slot.Used := Slot.Used + Allow;
      Credit_Bits (Item, Allow, Seeded);
   end Add_Credited;

   -----------------
   -- Add_Trusted --
   -----------------

   procedure Add_Trusted
     (Item   : in out Engine;
      Data   : Storage_Array;
      Bits   : Natural;
      Stamp  : Unsigned_64;
      Seeded : out Boolean)
   is
   begin
      Add (Item, 0, Data, Stamp);
      Credit_Bits
        (Item, Natural'Min (Bits, Natural (8 * Data'Length)), Seeded);
   end Add_Trusted;

   --------------
   -- Bytes_Of --
   --------------

   function Bytes_Of (Value : Unsigned_64) return Word_Bytes is
      Result : Word_Bytes;
   begin
      for I in Result'Range loop
         Result (I) :=
           Storage_Element
             (Shift_Right (Value, 8 * Natural (I - 1)) and 16#FF#);
      end loop;
      return Result;
   end Bytes_Of;

   ------------
   -- Credit --
   ------------

   function Credit (Item : Engine) return Natural is (Item.Credit);

   -----------------
   -- Credit_Bits --
   -----------------

   procedure Credit_Bits
     (Item   : in out Engine;
      Bits   : Natural;
      Seeded : out Boolean)
   is
   begin
      Item.Credit := Natural'Min (Full_Credit, Item.Credit + Bits);
      Seeded := False;
      if not Item.Seeded and then Item.Credit >= Full_Credit then
         Take_Pool (Item);
         Item.Seeded := True;
         Item.Interval := First_Interval;
         Seeded := True;
      end if;
   end Credit_Bits;

   ----------------
   -- Generation --
   ----------------

   function Generation (Item : Engine) return Unsigned_64
   is (Item.Generation);

   --------------
   -- Interval --
   --------------

   function Interval (Item : Engine) return Natural is (Item.Interval);

   ---------------
   -- Is_Seeded --
   ---------------

   function Is_Seeded (Item : Engine) return Boolean is (Item.Seeded);

   ---------
   -- Mix --
   ---------

   procedure Mix
     (Item  : in out Engine;
      Fresh : Storage_Array)
   is
   begin
      Item.Key :=
        Rose.Crypto.HMAC_SHA_256.HMAC (Item.Key, Mix_Label & Fresh);
   end Mix;

   ----------
   -- Read --
   ----------

   procedure Read
     (Item   : in out Engine;
      Result : out Storage_Array)
   is
      Nonce  : constant Rose.Crypto.ChaCha20.Nonce := (others => 0);
      Stream : Storage_Array
                 (1 .. Rose.Crypto.ChaCha20.Key_Length + Result'Length);
   begin

      --  The key is never used twice, so a nonce of zeros is safe.

      Rose.Crypto.ChaCha20.Keystream (Item.Key, 0, Nonce, Stream);
      Item.Key := Stream (1 .. Rose.Crypto.ChaCha20.Key_Length);
      Result :=
        Stream (Rose.Crypto.ChaCha20.Key_Length + 1 .. Stream'Last);
   end Read;

   ------------
   -- Reseed --
   ------------

   procedure Reseed (Item : in out Engine) is
   begin
      Take_Pool (Item);
      Item.Interval := Natural'Min (Last_Interval, 2 * Item.Interval);
   end Reseed;

   --------------
   -- Restored --
   --------------

   procedure Restored
     (Item  : in out Engine;
      Fresh : Storage_Array)
   is
   begin
      Item.Seeded := False;
      Item.Credit := 0;
      Item.Windows := (others => <>);
      Item.Interval := First_Interval;
      Item.Generation := Item.Generation + 1;
      Item.Key :=
        Rose.Crypto.HMAC_SHA_256.HMAC
          (Item.Key,
           Restore_Label & Bytes_Of (Item.Generation) & Fresh);
      Item.Pool :=
        Rose.Crypto.HMAC_SHA_256.HMAC
          (Item.Pool, Reset_Label & Bytes_Of (Item.Generation));
   end Restored;

   ---------------
   -- Take_Pool --
   ---------------

   procedure Take_Pool (Item : in out Engine) is
   begin
      Item.Key :=
        Rose.Crypto.HMAC_SHA_256.HMAC
          (Item.Key,
           Extract_Label & Item.Pool & Bytes_Of (Item.Generation));
      Item.Pool :=
        Rose.Crypto.HMAC_SHA_256.HMAC
          (Item.Pool, Reset_Label & Bytes_Of (Item.Counter));
      Item.Credit := 0;
   end Take_Pool;

end Random.Engines;
