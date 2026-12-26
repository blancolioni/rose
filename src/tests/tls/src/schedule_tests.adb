with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.HKDF;
with Rose.TLS.Key_Schedule;
with Rose.TLS.Transcripts;

with Checks;
with Vector_Files;

procedure Schedule_Tests (Path : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;
   use Vector_Files;

   package Schedule renames Rose.TLS.Key_Schedule;

   File   : Ada.Text_IO.File_Type;
   Before : constant Natural := Failures;
   Lines  : Natural := 0;

   function Hash_Named (Name : String) return Hash_Algorithm
   is (if Name = "sha256" then Rose.Crypto.HKDF.SHA_256
       elsif Name = "sha384" then Rose.Crypto.HKDF.SHA_384
       else raise Constraint_Error with "hash: " & Name);

   function Suite_Named (Name : String) return Cipher_Suite
   is (if Name = "chacha20-poly1305-sha256" then ChaCha20_Poly1305_SHA256
       elsif Name = "aes-128-gcm-sha256" then AES_128_GCM_SHA256
       elsif Name = "aes-256-gcm-sha384" then AES_256_GCM_SHA384
       else raise Constraint_Error with "suite: " & Name);

   procedure Check_Schedule
     (Name           : String;
      Suite          : Cipher_Suite;
      Shared         : Storage_Array;
      Hello_Hash     : Storage_Array;
      Finished_Hash  : Storage_Array;
      Client_HS      : Storage_Array;
      Server_HS      : Storage_Array;
      Client_AP      : Storage_Array;
      Server_AP      : Storage_Array);

   procedure Check_Transcript
     (Hash     : Hash_Algorithm;
      Messages : Storage_Array;
      Expected : Storage_Array);
   --  Messages added in pieces, with the hash chosen before the first
   --  and after the last, must give Expected.

   procedure Check_Retry
     (Hash         : Hash_Algorithm;
      Client_Hello : Storage_Array;
      Retry        : Storage_Array;
      Second_Hello : Storage_Array;
      Expected     : Storage_Array);

   -----------------
   -- Check_Retry --
   -----------------

   procedure Check_Retry
     (Hash         : Hash_Algorithm;
      Client_Hello : Storage_Array;
      Retry        : Storage_Array;
      Second_Hello : Storage_Array;
      Expected     : Storage_Array)
   is
      Item : Transcripts.Transcript;
      Got  : Storage_Array (Expected'Range);
   begin
      Transcripts.Start (Item);
      Transcripts.Add (Item, Client_Hello);
      Transcripts.Choose (Item, Hash);
      Transcripts.Restart_After_Retry (Item);
      Transcripts.Add (Item, Retry);
      Transcripts.Add (Item, Second_Hello);
      Transcripts.Current (Item, Got);
      Check ("retry " & Hash'Image, Got, Expected);
   end Check_Retry;

   --------------------
   -- Check_Schedule --
   --------------------

   procedure Check_Schedule
     (Name           : String;
      Suite          : Cipher_Suite;
      Shared         : Storage_Array;
      Hello_Hash     : Storage_Array;
      Finished_Hash  : Storage_Array;
      Client_HS      : Storage_Array;
      Server_HS      : Storage_Array;
      Client_AP      : Storage_Array;
      Server_AP      : Storage_Array)
   is
      use type Schedule.Stage;
      Item   : Schedule.Schedule;
      Client : Storage_Array (1 .. Hash_Length (Suite));
      Server : Storage_Array (1 .. Hash_Length (Suite));
   begin
      Schedule.Start (Item, Suite);
      Schedule.Add_Shared_Secret (Item, Shared);
      Schedule.Handshake_Traffic_Secrets (Item, Hello_Hash, Client, Server);
      Check (Name & ": c hs traffic", Client, Client_HS);
      Check (Name & ": s hs traffic", Server, Server_HS);
      Schedule.Derive_Master_Secret (Item);
      Schedule.Application_Traffic_Secrets
        (Item, Finished_Hash, Client, Server);
      Check (Name & ": c ap traffic", Client, Client_AP);
      Check (Name & ": s ap traffic", Server, Server_AP);
      Schedule.Clear (Item);
      Check (Name & ": cleared",
             Schedule.Current_Stage (Item) = Schedule.Cleared);
   end Check_Schedule;

   ----------------------
   -- Check_Transcript --
   ----------------------

   procedure Check_Transcript
     (Hash     : Hash_Algorithm;
      Messages : Storage_Array;
      Expected : Storage_Array)
   is
      Got : Storage_Array (Expected'Range);
   begin
      for Choose_First in Boolean loop
         for Size in Storage_Count range 1 .. 131 loop
            declare
               Item : Transcripts.Transcript;
               Next : Storage_Offset := Messages'First;
            begin
               Transcripts.Start (Item);
               if Choose_First then
                  Transcripts.Choose (Item, Hash);
               end if;
               while Next <= Messages'Last loop
                  Transcripts.Add
                    (Item,
                     Messages
                       (Next .. Storage_Offset'Min (Next + Size - 1,
                                                    Messages'Last)));
                  Next := Next + Size;
               end loop;
               if not Choose_First then
                  Transcripts.Choose (Item, Hash);
               end if;
               Transcripts.Current (Item, Got);
               Check ("transcript " & Hash'Image & " in pieces of"
                      & Size'Image, Got, Expected);
            end;
         end loop;
      end loop;
   end Check_Transcript;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Field_Array;
         Count  : Natural;

         function Text (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

         function Bytes (Index : Positive) return Storage_Array
         is (From_Hex (Text (Index)));

      begin
         if Line'Length = 0 or else Line (Line'First) = '#' then
            Count := 0;
         else
            Split (Line, Fields, Count);
         end if;

         if Count = 0 then
            null;
         elsif Text (1) = "schedule" and then Count = 9 then
            Check_Schedule
              (Name          => "schedule " & Text (2),
               Suite         => Suite_Named (Text (2)),
               Shared        => Bytes (3),
               Hello_Hash    => Bytes (4),
               Finished_Hash => Bytes (5),
               Client_HS     => Bytes (6),
               Server_HS     => Bytes (7),
               Client_AP     => Bytes (8),
               Server_AP     => Bytes (9));
         elsif Text (1) = "keys" and then Count = 5 then
            declare
               Suite : constant Cipher_Suite := Suite_Named (Text (2));
               Key   : Storage_Array (1 .. Key_Length (Suite));
               IV    : Storage_Array (1 .. IV_Length);
            begin
               Schedule.Traffic_Keys (Suite, Bytes (3), Key, IV);
               Check ("keys " & Text (2) & ": key", Key, Bytes (4));
               Check ("keys " & Text (2) & ": iv", IV, Bytes (5));
            end;
         elsif Text (1) = "finished" and then Count = 6 then
            declare
               Hash   : constant Hash_Algorithm := Hash_Named (Text (2));
               Key    : Storage_Array
                          (1 .. Rose.Crypto.HKDF.Hash_Length (Hash));
               Verify : Storage_Array (Key'Range);
            begin
               Schedule.Finished_Key (Hash, Bytes (3), Key);
               Check ("finished " & Text (2) & ": key", Key, Bytes (5));
               Schedule.Verify_Data (Hash, Key, Bytes (4), Verify);
               Check ("finished " & Text (2) & ": verify data", Verify,
                      Bytes (6));
            end;
         elsif Text (1) = "update" and then Count = 4 then
            declare
               Hash : constant Hash_Algorithm := Hash_Named (Text (2));
               Next : Storage_Array
                        (1 .. Rose.Crypto.HKDF.Hash_Length (Hash));
            begin
               Schedule.Next_Traffic_Secret (Hash, Bytes (3), Next);
               Check ("update " & Text (2), Next, Bytes (4));
            end;
         elsif Text (1) = "transcript" and then Count = 4 then
            Check_Transcript (Hash_Named (Text (2)), Bytes (3), Bytes (4));
         elsif Text (1) = "retry" and then Count = 6 then
            Check_Retry
              (Hash_Named (Text (2)), Bytes (3), Bytes (4), Bytes (5),
               Bytes (6));
         else
            raise Constraint_Error with "line: " & Line;
         end if;
         if Count > 0 then
            Lines := Lines + 1;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   Report ("key schedule", Before, Lines, "lines in " & Path);
end Schedule_Tests;
