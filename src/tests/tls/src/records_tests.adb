with System.Storage_Elements;

with Rose.Crypto.ChaCha20_Poly1305;
with Rose.TLS.Framing;
with Rose.TLS.Key_Schedule;
with Rose.TLS.Records;

with Checks;

procedure Records_Tests is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;

   package Framing renames Rose.TLS.Framing;
   package Records renames Rose.TLS.Records;

   Before : constant Natural := Failures;
   First  : constant Natural := Checks_Made;

   function Secret_Of (Suite : Cipher_Suite) return Storage_Array;
   --  A traffic secret for the suite, made up for the purpose.

   function Pattern (Length : Storage_Count) return Storage_Array;
   --  Length bytes of content that aren't all the same.

   procedure Check_Crafted;
   --  Records sealed directly with ChaCha20-Poly1305, with plaintexts
   --  that Seal won't make, must be refused.

   procedure Check_Lengths (Suite : Cipher_Suite);
   --  Records that are too long or too short must be refused.

   procedure Check_Round_Trip
     (Name    : String;
      Sealer  : in out Records.Protection;
      Opener  : in out Records.Protection;
      Kind    : Content_Type;
      Content : Storage_Array;
      Padding : Storage_Count);
   --  Sealed and opened, Content must come back as it was, and the
   --  record must be refused when any of its parts is changed.

   procedure Check_Suite (Suite : Cipher_Suite);

   procedure Open_Record
     (Item     : in out Records.Protection;
      Sealed   : Storage_Array;
      Kind     : out Content_Type;
      Content  : out Storage_Array;
      Length   : out Storage_Count;
      Result   : out Outcome);
   --  Open the whole record Sealed: Content'Length must be at least its
   --  fragment's.

   -------------------
   -- Check_Crafted --
   -------------------

   procedure Check_Crafted is
      Suite  : constant Cipher_Suite := ChaCha20_Poly1305_SHA256;
      Secret : constant Storage_Array := Secret_Of (Suite);
      Key    : Storage_Array (1 .. 32);
      IV     : Storage_Array (1 .. IV_Length);

      procedure Refused
        (Name     : String;
         Inner    : Storage_Array;
         Expected : Alert_Description);
      --  The record whose TLSInnerPlaintext is Inner, the first sealed
      --  with the keys of Secret, must fail with Expected.

      -------------
      -- Refused --
      -------------

      procedure Refused
        (Name     : String;
         Inner    : Storage_Array;
         Expected : Alert_Description)
      is
         Opener : Records.Protection;
         Sealed : Storage_Array (1 .. 5 + Inner'Length + Tag_Length);
         Header : Framing.Header_Bytes;
         Tag    : Rose.Crypto.ChaCha20_Poly1305.Tag_Type;
         Data   : Storage_Array := Inner;
         Kind   : Content_Type;
         Got    : Storage_Array (1 .. Sealed'Length);
         Length : Storage_Count;
         Result : Outcome;
      begin
         Framing.Put_Header
           ((Application_Data_Content, Inner'Length + Tag_Length), Header);
         Rose.Crypto.ChaCha20_Poly1305.Seal (Key, IV, Header, Data, Tag);
         --  The nonce of sequence number 0 is the IV.
         Sealed := Header & Data & Tag;
         Records.Start (Opener, Suite, Secret);
         Open_Record (Opener, Sealed, Kind, Got, Length, Result);
         Check ("records crafted: " & Name, Result, Failure (Expected));
      end Refused;

   begin
      Key_Schedule.Traffic_Keys (Suite, Secret, Key, IV);
      Refused ("all padding", (1 .. 20 => 0), Unexpected_Message);
      Refused ("type 24", (1, 2, 3, 24, 0, 0), Unexpected_Message);
      Refused ("change_cipher_spec", (1, 20), Unexpected_Message);
      Refused ("too long", (1 .. Records.Max_Inner_Length + 1 => 23),
               Record_Overflow);

      declare
         Opener : Records.Protection;
         Inner  : constant Storage_Array (1 .. 4) := (7, 8, 22, 0);
         Kind   : Content_Type;
         Got    : Storage_Array (1 .. 40);
         Length : Storage_Count;
         Result : Outcome;
         Data   : Storage_Array := Inner;
         Tag    : Rose.Crypto.ChaCha20_Poly1305.Tag_Type;
         Header : Framing.Header_Bytes;
      begin
         Framing.Put_Header ((Application_Data_Content, 20), Header);
         Rose.Crypto.ChaCha20_Poly1305.Seal (Key, IV, Header, Data, Tag);
         Records.Start (Opener, Suite, Secret);
         Open_Record (Opener, Header & Data & Tag, Kind, Got, Length, Result);
         Check ("records crafted: padded",
                not Result.Failed and then Kind = Handshake_Content
                and then Length = 2 and then Got (1 .. 2) = (7, 8));
      end;
   end Check_Crafted;

   -------------------
   -- Check_Lengths --
   -------------------

   procedure Check_Lengths (Suite : Cipher_Suite) is
      Name   : constant String := "records " & Suite'Image;
      Opener : Records.Protection;
      Kind   : Content_Type;
      Length : Storage_Count;
      Result : Outcome;
   begin
      Records.Start (Opener, Suite, Secret_Of (Suite));
      declare
         Fragment : Storage_Array (1 .. Max_Ciphertext_Length + 1) :=
                      (others => 0);
         Header   : Framing.Header_Bytes;
      begin
         Framing.Put_Header ((Application_Data_Content, 0), Header);
         Header (4) := 16#41#;
         Header (5) := 1;
         Records.Open (Opener, Header, Fragment, Kind, Length, Result);
         Check (Name & ": too long a record", Result,
                Failure (Record_Overflow));
      end;

      for Short in Storage_Count range 0 .. Tag_Length loop
         declare
            Fragment : Storage_Array (1 .. Short) := (others => 0);
            Header   : Framing.Header_Bytes;
         begin
            Framing.Put_Header ((Application_Data_Content, Short), Header);
            Records.Open (Opener, Header, Fragment, Kind, Length, Result);
            Check (Name & ": short record of" & Short'Image, Result,
                   Failure (Bad_Record_MAC));
         end;
      end loop;
   end Check_Lengths;

   ----------------------
   -- Check_Round_Trip --
   ----------------------

   procedure Check_Round_Trip
     (Name    : String;
      Sealer  : in out Records.Protection;
      Opener  : in out Records.Protection;
      Kind    : Content_Type;
      Content : Storage_Array;
      Padding : Storage_Count)
   is
      Sealed : Storage_Array
        (1 .. Records.Sealed_Length (Content'Length, Padding));
      Got    : Storage_Array (1 .. Sealed'Length);
      Got_Kind : Content_Type;
      Length : Storage_Count;
      Result : Outcome;

      function Flipped (Index : Storage_Offset) return Storage_Array;

      procedure Refused
        (What    : String;
         Changed : Storage_Array;
         Alert   : Alert_Description);

      -------------
      -- Flipped --
      -------------

      function Flipped (Index : Storage_Offset) return Storage_Array is
         Result : Storage_Array := Sealed;
      begin
         Result (Index) := Result (Index) xor 16#80#;
         return Result;
      end Flipped;

      -------------
      -- Refused --
      -------------

      procedure Refused
        (What    : String;
         Changed : Storage_Array;
         Alert   : Alert_Description)
      is
         Spare : Records.Protection := Opener;
      begin
         Open_Record (Spare, Changed, Got_Kind, Got, Length, Result);
         Check (Name & ": " & What, Result, Failure (Alert));
      end Refused;

   begin
      Records.Seal (Sealer, Kind, Content, Padding, Sealed);
      Check (Name & ": header",
             Sealed (1 .. 3) = (23, 3, 3)
             and then Storage_Count (Sealed (4)) * 256
                        + Storage_Count (Sealed (5)) = Sealed'Length - 5);

      Refused ("changed version", Flipped (2), Bad_Record_MAC);
      Refused ("changed ciphertext", Flipped (6), Bad_Record_MAC);
      Refused ("changed tag", Flipped (Sealed'Last), Bad_Record_MAC);
      Refused ("outer type handshake",
               Storage_Array'(1 => 22) & Sealed (2 .. Sealed'Last),
               Unexpected_Message);

      Open_Record (Opener, Sealed, Got_Kind, Got, Length, Result);
      Check (Name & ": opened",
             not Result.Failed and then Got_Kind = Kind
             and then Length = Content'Length
             and then Got (1 .. Length) = Content);

      Refused ("replayed", Sealed, Bad_Record_MAC);
   end Check_Round_Trip;

   -----------------
   -- Check_Suite --
   -----------------

   procedure Check_Suite (Suite : Cipher_Suite) is
      use type Records.Protection;
      Name   : constant String := "records " & Suite'Image;
      Secret : constant Storage_Array := Secret_Of (Suite);
      Sealer : Records.Protection;
      Opener : Records.Protection;
   begin
      Records.Start (Sealer, Suite, Secret);
      Records.Start (Opener, Suite, Secret);
      Check (Name & ": fresh",
             not Records.Needs_Update (Sealer)
             and then not Records.Is_Exhausted (Sealer)
             and then Records.Suite_Of (Sealer) = Suite);

      Check_Round_Trip
        (Name & " empty", Sealer, Opener, Application_Data_Content,
         (1 .. 0 => 0), 0);
      Check_Round_Trip
        (Name & " one byte", Sealer, Opener, Alert_Content, (1 => 1), 0);
      Check_Round_Trip
        (Name & " padded", Sealer, Opener, Handshake_Content,
         Pattern (100), 255);
      Check_Round_Trip
        (Name & " longest", Sealer, Opener, Application_Data_Content,
         Pattern (Max_Plaintext_Length), 0);
      Check_Round_Trip
        (Name & " all padding", Sealer, Opener, Application_Data_Content,
         (1 .. 0 => 0), Max_Plaintext_Length);
      Check_Round_Trip
        (Name & " half padding", Sealer, Opener, Handshake_Content,
         Pattern (8000), Max_Plaintext_Length - 8000);

      declare
         First_Record  : Storage_Array (1 .. Records.Sealed_Length (10, 0));
         Second_Record : Storage_Array (First_Record'Range);
      begin
         Records.Seal
           (Sealer, Application_Data_Content, Pattern (10), 0, First_Record);
         Records.Seal
           (Sealer, Application_Data_Content, Pattern (10), 0, Second_Record);
         Check (Name & ": nonces differ", First_Record /= Second_Record);
         declare
            Kind   : Content_Type;
            Got    : Storage_Array (1 .. 40);
            Length : Storage_Count;
            Result : Outcome;
            Spare  : Records.Protection := Opener;
         begin
            Open_Record (Spare, Second_Record, Kind, Got, Length, Result);
            Check (Name & ": out of order", Result,
                   Failure (Bad_Record_MAC));
            Open_Record (Opener, First_Record, Kind, Got, Length, Result);
            Check (Name & ": first", Result, Success);
            Open_Record (Opener, Second_Record, Kind, Got, Length, Result);
            Check (Name & ": second", Result, Success);
         end;
      end;

      declare
         Next   : Storage_Array (Secret'Range);
         Fresh  : Records.Protection;
         Stale  : Records.Protection := Opener;
         Sealed : Storage_Array (1 .. Records.Sealed_Length (5, 3));
         Again  : Storage_Array (Sealed'Range);
         Kind   : Content_Type;
         Got    : Storage_Array (1 .. Sealed'Length);
         Length : Storage_Count;
         Result : Outcome;
      begin
         Key_Schedule.Next_Traffic_Secret (Hash_Of (Suite), Secret, Next);
         Records.Start (Fresh, Suite, Next);
         Records.Start (Sealer, Suite, Secret);
         Records.Update (Sealer);
         Check (Name & ": updated", Sealer = Fresh);
         Records.Seal (Sealer, Handshake_Content, Pattern (5), 3, Sealed);
         Records.Seal (Fresh, Handshake_Content, Pattern (5), 3, Again);
         Check (Name & ": updated keys", Sealed, Again);

         Open_Record (Stale, Sealed, Kind, Got, Length, Result);
         Check (Name & ": not updated", Result, Failure (Bad_Record_MAC));
         Records.Update (Opener);
         Open_Record (Opener, Sealed, Kind, Got, Length, Result);
         Check (Name & ": opened after update",
                not Result.Failed and then Got (1 .. Length) = Pattern (5));
      end;

      Records.Clear (Sealer);
      Check (Name & ": cleared", not Records.Is_Started (Sealer));
      Check_Lengths (Suite);
   end Check_Suite;

   -----------------
   -- Open_Record --
   -----------------

   procedure Open_Record
     (Item     : in out Records.Protection;
      Sealed   : Storage_Array;
      Kind     : out Content_Type;
      Content  : out Storage_Array;
      Length   : out Storage_Count;
      Result   : out Outcome)
   is
      Fragment : Storage_Array := Sealed (Sealed'First + 5 .. Sealed'Last);
   begin
      Records.Open
        (Item, Sealed (Sealed'First .. Sealed'First + 4), Fragment, Kind,
         Length, Result);
      Content := (others => 0);
      Content (Content'First .. Content'First + Fragment'Length - 1) :=
        Fragment;
   end Open_Record;

   -------------
   -- Pattern --
   -------------

   function Pattern (Length : Storage_Count) return Storage_Array is
      Result : Storage_Array (1 .. Length);
   begin
      for I in Result'Range loop
         Result (I) := Storage_Element ((I * 7 + 3) mod 251);
      end loop;
      return Result;
   end Pattern;

   ---------------
   -- Secret_Of --
   ---------------

   function Secret_Of (Suite : Cipher_Suite) return Storage_Array is
      Result : Storage_Array (1 .. Hash_Length (Suite));
   begin
      for I in Result'Range loop
         Result (I) :=
           Storage_Element ((I * 31 + Cipher_Suite'Pos (Suite)) mod 256);
      end loop;
      return Result;
   end Secret_Of;

begin
   for Suite in Cipher_Suite loop
      Check_Suite (Suite);
   end loop;
   Check_Crafted;
   Report ("records", Before, Checks_Made - First, "checks");
end Records_Tests;
