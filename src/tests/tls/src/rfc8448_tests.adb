with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.Crypto.HKDF;
with Rose.TLS.Alerts;
with Rose.TLS.Framing;
with Rose.TLS.Key_Schedule;
with Rose.TLS.Transcripts;

with Checks;
with Vector_Files;

procedure RFC8448_Tests (Path : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;
   use Vector_Files;
   use all type Rose.Crypto.HKDF.Hash_Algorithm;

   package Byte_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, Storage_Array);

   package Framing renames Rose.TLS.Framing;
   package Schedule renames Rose.TLS.Key_Schedule;

   Suite  : constant Cipher_Suite := AES_128_GCM_SHA256;
   Length : constant := 32;
   --  RFC 8448 uses only TLS_AES_128_GCM_SHA256.

   subtype Secret is Storage_Array (1 .. Length);

   File         : Ada.Text_IO.File_Type;
   Before       : constant Natural := Failures;
   Lines        : Natural := 0;
   Transcript   : Transcripts.Transcript;
   Latest       : Secret := (others => 0);
   --  The transcript hash after the last message, once it is chosen.
   Messages     : Byte_Maps.Map;
   Hashes       : Byte_Maps.Map;
   --  The transcript hash after each message, by SIDE-NAME.
   Derived      : Byte_Maps.Map;
   --  The first secret derived with each label.
   Unsent       : Byte_Maps.Map;
   --  The messages of each side since its last handshake record.
   Shared       : Secret := (others => 0);
   Verify       : Secret := (others => 0);
   --  The last Finished's verify_data.
   First_Record : Boolean := True;

   procedure Check_Messages
     (Name    : String;
      Payload : Storage_Array;
      Wanted  : Storage_Array);
   --  Payload, the plaintext of a handshake record, split into pieces
   --  of every size from 1 to 9 and its whole length, must give back the
   --  messages Wanted, one after the other.

   procedure Check_Record
     (Name     : String;
      Complete : Storage_Array;
      Kind     : Content_Type;
      Fragment : Storage_Array);
   --  Complete, fed to a record reader in pieces, must give a record of
   --  Kind with Fragment.

   procedure On_Derive
     (Label    : String;
      PRK      : Storage_Array;
      Hash     : Storage_Array;
      Info     : Storage_Array;
      Expanded : Storage_Array);

   procedure On_Message
     (Side : String;
      Name : String;
      Data : Storage_Array);

   procedure On_Record
     (Side     : String;
      Kind     : String;
      Payload  : Storage_Array;
      Complete : Storage_Array);

   procedure Whole_Schedule;
   --  Run Key_Schedule.Schedule over the handshake, and compare the
   --  traffic secrets with the trace's.

   --------------------
   -- Check_Messages --
   --------------------

   procedure Check_Messages
     (Name    : String;
      Payload : Storage_Array;
      Wanted  : Storage_Array)
   is
      Sizes : constant array (1 .. 10) of Storage_Count :=
                (1, 2, 3, 4, 5, 6, 7, 8, 9, Payload'Length);
   begin
      for Size of Sizes loop
         declare
            Reader : Framing.Message_Reader (1000);
            Next   : Storage_Offset := Payload'First;
            Got    : Storage_Array (1 .. Wanted'Length);
            Filled : Storage_Count := 0;
            Result : Outcome;
         begin
            Framing.Reset (Reader);
            while Next <= Payload'Last loop
               declare
                  Last : constant Storage_Offset :=
                           Storage_Offset'Min (Next + Size - 1, Payload'Last);
               begin
                  Framing.Add (Reader, Payload (Next .. Last), Result);
                  Check (Name & ": add", Result, Success);
                  Next := Last + 1;
               end;
               while Framing.Has_Message (Reader) loop
                  declare
                     Message : Storage_Array
                       (1 .. Framing.Message_Length (Reader));
                  begin
                     Framing.Take (Reader, Message);
                     Got (Filled + 1 .. Filled + Message'Length) := Message;
                     Filled := Filled + Message'Length;
                  end;
               end loop;
            end loop;
            Check (Name & ": messages in pieces of" & Size'Image,
                   Filled = Wanted'Length and then Got = Wanted);
            Check (Name & ": empty after", Framing.Is_Empty (Reader));
         end;
      end loop;
   end Check_Messages;

   ------------------
   -- Check_Record --
   ------------------

   procedure Check_Record
     (Name     : String;
      Complete : Storage_Array;
      Kind     : Content_Type;
      Fragment : Storage_Array)
   is
      Sizes : constant array (1 .. 5) of Storage_Count :=
                (1, 3, 5, 7, Complete'Length);
   begin
      for Size of Sizes loop
         declare
            Reader : Framing.Record_Reader;
            Next   : Storage_Offset := Complete'First;
            Used   : Storage_Count;
            Result : Outcome;
         begin
            Framing.Reset (Reader);
            while Next <= Complete'Last loop
               Check (Name & ": early record",
                      not Framing.Has_Record (Reader));
               Framing.Feed
                 (Reader,
                  Complete
                    (Next .. Storage_Offset'Min (Next + Size - 1,
                                                 Complete'Last)),
                  Used, Result);
               Check (Name & ": feed", Result, Success);
               Next := Next + Used;
            end loop;
            Check (Name & ": record in pieces of" & Size'Image,
                   Framing.Has_Record (Reader)
                   and then Framing.Header (Reader).Kind = Kind
                   and then Framing.Header (Reader).Length = Fragment'Length
                   and then Framing.Raw_Header (Reader)
                     = Complete (Complete'First .. Complete'First + 4));
            if Framing.Has_Record (Reader)
              and then Framing.Header (Reader).Length = Fragment'Length
            then
               declare
                  Got : Storage_Array (Fragment'Range);
               begin
                  Framing.Take (Reader, Got);
                  Check (Name & ": fragment", Got, Fragment);
               end;
            end if;
         end;
      end loop;
   end Check_Record;

   ---------------
   -- On_Derive --
   ---------------

   procedure On_Derive
     (Label    : String;
      PRK      : Storage_Array;
      Hash     : Storage_Array;
      Info     : Storage_Array;
      Expanded : Storage_Array)
   is
      Got : Storage_Array (Expanded'Range);
   begin
      Rose.Crypto.HKDF.Expand (SHA_256, PRK, Info, Got);
      Check ("rfc8448 " & Label & ": info", Got, Expanded);
      Schedule.Expand_Label (SHA_256, PRK, Label, Hash, Got);
      Check ("rfc8448 " & Label & ": expand-label", Got, Expanded);

      if Ada.Strings.Fixed.Tail (Label, 7) = "traffic"
        or else Ada.Strings.Fixed.Tail (Label, 6) = "master"
      then
         Check ("rfc8448 " & Label & ": transcript hash", Hash, Latest);
      end if;

      if not Derived.Contains (Label) then
         Derived.Insert (Label, Expanded);
      end if;
   end On_Derive;

   ----------------
   -- On_Message --
   ----------------

   procedure On_Message
     (Side : String;
      Name : String;
      Data : Storage_Array)
   is
      Key : constant String := Side & "-" & Name;
   begin
      Transcripts.Add (Transcript, Data);
      if Name = "ServerHello" then
         Transcripts.Choose (Transcript, SHA_256);
      end if;
      if Transcripts.Is_Chosen (Transcript) then
         Transcripts.Current (Transcript, Latest);
         Hashes.Include (Key, Latest);
      end if;

      if Name = "Finished" then
         Check ("rfc8448 " & Key & ": verify data",
                Data (Data'First + 4 .. Data'Last), Verify);
      end if;

      Messages.Include (Key, Data);
      if Unsent.Contains (Side) then
         Unsent.Replace (Side, Unsent.Element (Side) & Data);
      else
         Unsent.Insert (Side, Data);
      end if;
   end On_Message;

   ---------------
   -- On_Record --
   ---------------

   procedure On_Record
     (Side     : String;
      Kind     : String;
      Payload  : Storage_Array;
      Complete : Storage_Array)
   is
      Name      : constant String := "rfc8448 " & Side & " " & Kind;
      Sealed    : constant Boolean := Complete'Length /= Payload'Length + 5;
      Content   : constant Content_Type :=
                    (if Kind = "handshake" then Handshake_Content
                     elsif Kind = "alert" then Alert_Content
                     else Application_Data_Content);
   begin
      if Sealed then
         Check_Record
           (Name, Complete, Application_Data_Content,
            Complete (Complete'First + 5 .. Complete'Last));
      else
         declare
            Header : Framing.Header_Bytes;
         begin
            Framing.Put_Header
              ((Content, Payload'Length), Header, Initial => First_Record);
            Check (Name & ": header", Header,
                   Complete (Complete'First .. Complete'First + 4));
            First_Record := False;
         end;
         Check_Record (Name, Complete, Content, Payload);
      end if;

      if Kind = "handshake" then
         Check_Messages (Name, Payload, Unsent.Element (Side));
         Unsent.Delete (Side);
      elsif Kind = "alert" then
         declare
            Description : Alert_Description;
            Result      : Outcome;
         begin
            Alerts.Decode (Payload, Description, Result);
            Check (Name & ": decode", Result, Success);
            Check (Name & ": close_notify", Description = Close_Notify);
            Check (Name & ": encode", Alerts.Encode (Close_Notify), Payload);
         end;
      end if;
   end On_Record;

   --------------------
   -- Whole_Schedule --
   --------------------

   procedure Whole_Schedule is
      Item           : Schedule.Schedule;
      Client, Server : Secret;
   begin
      Schedule.Start (Item, Suite);
      Schedule.Add_Shared_Secret (Item, Shared);
      Schedule.Handshake_Traffic_Secrets
        (Item, Hashes.Element ("server-ServerHello"), Client, Server);
      Check ("rfc8448 schedule: c hs traffic", Client,
             Derived.Element ("c hs traffic"));
      Check ("rfc8448 schedule: s hs traffic", Server,
             Derived.Element ("s hs traffic"));
      Schedule.Derive_Master_Secret (Item);
      Schedule.Application_Traffic_Secrets
        (Item, Hashes.Element ("server-Finished"), Client, Server);
      Check ("rfc8448 schedule: c ap traffic", Client,
             Derived.Element ("c ap traffic"));
      Check ("rfc8448 schedule: s ap traffic", Server,
             Derived.Element ("s ap traffic"));
      Schedule.Clear (Item);
   end Whole_Schedule;

begin
   Transcripts.Start (Transcript);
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

         function Label return String;

         -----------
         -- Label --
         -----------

         function Label return String is
            Result : String := Text (2);
         begin
            for Ch of Result loop
               if Ch = '_' then
                  Ch := ' ';
               end if;
            end loop;
            return Result;
         end Label;

      begin
         if Line'Length = 0 or else Line (Line'First) = '#' then
            Count := 0;
         else
            Split (Line, Fields, Count);
         end if;

         if Count = 0 then
            null;
         elsif Text (1) = "message" and then Count = 4 then
            On_Message (Text (2), Text (3), Bytes (4));
         elsif Text (1) = "record" and then Count = 5 then
            On_Record (Text (2), Text (3), Bytes (4), Bytes (5));
         elsif Text (1) = "extract" and then Count = 5 then
            declare
               Got : Secret;
            begin
               Rose.Crypto.HKDF.Extract (SHA_256, Bytes (3), Bytes (4), Got);
               Check ("rfc8448 extract " & Text (2), Got, Bytes (5));
               if Text (2) = "handshake" then
                  Shared := Bytes (4);
               end if;
            end;
         elsif Text (1) = "derive" and then Count = 6 then
            On_Derive (Label, Bytes (3), Bytes (4), Bytes (5), Bytes (6));
         elsif Text (1) = "keys" and then Count = 6 then
            declare
               Key : Storage_Array (1 .. Key_Length (Suite));
               IV  : Storage_Array (1 .. IV_Length);
            begin
               Schedule.Traffic_Keys (Suite, Bytes (2), Key, IV);
               Check ("rfc8448 keys: key", Key, Bytes (4));
               Check ("rfc8448 keys: iv", IV, Bytes (6));
            end;
         elsif Text (1) = "finished" and then Count = 5 then
            declare
               Key : Secret;
            begin
               Schedule.Finished_Key (SHA_256, Bytes (2), Key);
               Check ("rfc8448 finished: key", Key, Bytes (4));
               Schedule.Verify_Data (SHA_256, Key, Latest, Verify);
               Check ("rfc8448 finished: verify data", Verify, Bytes (5));
            end;
         else
            raise Constraint_Error with "line: " & Line;
         end if;
         if Count > 0 then
            Lines := Lines + 1;
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   Whole_Schedule;
   Report ("rfc8448", Before, Lines, "lines in " & Path);
end RFC8448_Tests;
