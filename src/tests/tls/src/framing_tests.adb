with Interfaces;

with System.Storage_Elements;

with Rose.TLS.Alerts;
with Rose.TLS.Framing;

with Checks;

procedure Framing_Tests is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;
   use type Interfaces.Unsigned_16;

   package Framing renames Rose.TLS.Framing;

   use type Framing.Record_Header;

   Before : constant Natural := Failures;
   First  : constant Natural := Checks_Made;

   procedure Alert_Checks;
   procedure Key_Update_Checks;
   procedure Message_Checks;
   procedure Record_Checks;
   procedure Suite_Checks;
   procedure Wipe_Checks;

   procedure Feed_Header
     (Name     : String;
      Data     : Storage_Array;
      Expected : Outcome);
   --  Feeding Data to a new record reader must have Expected.

   ------------------
   -- Alert_Checks --
   ------------------

   procedure Alert_Checks is
      Description : Alert_Description;
      Result      : Outcome;
      Item        : Alerts.Closure;
   begin
      Check ("alert: close_notify", Alerts.Encode (Close_Notify), (1, 0));
      Check ("alert: user_canceled", Alerts.Encode (User_Canceled), (1, 90));
      Check ("alert: bad_record_mac", Alerts.Encode (Bad_Record_MAC),
             (2, 20));

      Alerts.Decode ((2, 40), Description, Result);
      Check ("alert: decode", Result, Success);
      Check ("alert: decoded", Description = Handshake_Failure);
      Alerts.Decode ((1, 0, 0), Description, Result);
      Check ("alert: three bytes", Result, Failure (Decode_Error));
      Alerts.Decode ((1 => 0), Description, Result);
      Check ("alert: one byte", Result, Failure (Decode_Error));

      Alerts.Start (Item);
      Check ("closure: open",
             Alerts.Can_Send (Item) and then Alerts.Can_Receive (Item)
             and then not Alerts.Has_Failed (Item));
      Alerts.Received (Item, User_Canceled);
      Check ("closure: user_canceled closes nothing",
             Alerts.Can_Send (Item) and then Alerts.Can_Receive (Item));
      Alerts.Received (Item, Close_Notify);
      Check ("closure: peer closed",
             Alerts.Can_Send (Item) and then not Alerts.Can_Receive (Item)
             and then not Alerts.Has_Failed (Item));
      Alerts.Sent (Item, Close_Notify);
      Check ("closure: both closed",
             not Alerts.Can_Send (Item) and then not Alerts.Has_Failed (Item));

      Alerts.Start (Item);
      Alerts.Sent (Item, Close_Notify);
      Check ("closure: closed by this side",
             not Alerts.Can_Send (Item) and then Alerts.Can_Receive (Item));

      Alerts.Start (Item);
      Alerts.Sent (Item, Decode_Error);
      Alerts.Received (Item, Bad_Record_MAC);
      Check ("closure: failed",
             Alerts.Has_Failed (Item)
             and then not Alerts.Can_Send (Item)
             and then not Alerts.Can_Receive (Item)
             and then Alerts.Error_Alert (Item) = Decode_Error);

      Alerts.Start (Item);
      Alerts.Received (Item, 255);
      Check ("closure: unknown alert is an error",
             Alerts.Has_Failed (Item)
             and then Alerts.Error_Alert (Item) = 255);
   end Alert_Checks;

   -----------------
   -- Feed_Header --
   -----------------

   procedure Feed_Header
     (Name     : String;
      Data     : Storage_Array;
      Expected : Outcome)
   is
      Reader : Framing.Record_Reader;
      Used   : Storage_Count;
      Result : Outcome;
   begin
      Framing.Reset (Reader);
      Framing.Feed (Reader, Data, Used, Result);
      Check (Name, Result, Expected);
   end Feed_Header;

   -----------------------
   -- Key_Update_Checks --
   -----------------------

   procedure Key_Update_Checks is
      Message : Storage_Array (1 .. Framing.Key_Update_Length);
      Request : Boolean;
      Result  : Outcome;
   begin
      for Wanted in Boolean loop
         Framing.Put_Key_Update (Wanted, Message);
         Check ("key update: put" & Wanted'Image, Message,
                (24, 0, 0, 1, Boolean'Pos (Wanted)));
         Framing.Read_Key_Update (Message, Request, Result);
         Check ("key update: read" & Wanted'Image,
                not Result.Failed and then Request = Wanted);
      end loop;

      Framing.Read_Key_Update ((24, 0, 0, 1, 2), Request, Result);
      Check ("key update: 2", Result, Failure (Illegal_Parameter));
      Framing.Read_Key_Update ((24, 0, 0, 2, 0, 0), Request, Result);
      Check ("key update: two bytes", Result, Failure (Decode_Error));
      Framing.Read_Key_Update ((24, 0, 0, 1), Request, Result);
      Check ("key update: short", Result, Failure (Decode_Error));
      Framing.Read_Key_Update ((24, 0, 0, 0, 1), Request, Result);
      Check ("key update: wrong length", Result, Failure (Decode_Error));
   end Key_Update_Checks;

   --------------------
   -- Message_Checks --
   --------------------

   procedure Message_Checks is
      Reader : Framing.Message_Reader (16);
      Result : Outcome;
   begin
      Framing.Reset (Reader);
      Framing.Add (Reader, (1 .. 0 => 0), Result);
      Check ("message: empty fragment", Result,
             Failure (Unexpected_Message));

      Framing.Add (Reader, (20, 0), Result);
      Check ("message: part of a header", Result, Success);
      Check ("message: not whole",
             not Framing.Has_Message (Reader)
             and then not Framing.Is_Empty (Reader));
      Framing.Add (Reader, (0, 2, 7), Result);
      Check ("message: more", Result, Success);
      Check ("message: still not whole", not Framing.Has_Message (Reader));
      Framing.Add (Reader, (8, 5, 0, 0, 0), Result);
      Check ("message: rest", Result, Success);
      Check ("message: whole",
             Framing.Has_Message (Reader)
             and then Framing.Message_Kind (Reader) = Finished
             and then Framing.Message_Length (Reader) = 6);
      declare
         Message : Storage_Array (1 .. 6);
      begin
         Framing.Take (Reader, Message);
         Check ("message: taken", Message, (20, 0, 0, 2, 7, 8));
      end;
      Check ("message: an empty one follows",
             Framing.Has_Message (Reader)
             and then Framing.Message_Kind (Reader) = End_Of_Early_Data
             and then Framing.Message_Length (Reader) = 4);
      declare
         Message : Storage_Array (1 .. 4);
      begin
         Framing.Take (Reader, Message);
         Check ("message: empty taken", Message, (5, 0, 0, 0));
      end;
      Check ("message: empty after", Framing.Is_Empty (Reader));

      Framing.Add (Reader, (11, 0, 0, 13), Result);
      Check ("message: longer than the reader", Result,
             Failure (Internal_Error));

      Framing.Reset (Reader);
      Framing.Add (Reader, (1 .. 17 => 0), Result);
      Check ("message: fragment longer than the reader", Result,
             Failure (Internal_Error));

      Framing.Reset (Reader);
      Framing.Add (Reader, (11, 0, 0, 12), Result);
      Check ("message: as long as the reader", Result, Success);

      --  A record with the end of one message and the whole of the next,
      --  which don't fit together: the reader takes what fits, and the
      --  rest after the first message is taken (#2344).

      declare
         Taken   : Storage_Count;
         First   : Storage_Array (1 .. 12);
         Second  : Storage_Array (1 .. 6);
         Tail    : constant Storage_Array :=
                     (1 .. 6 => 16#AA#) & (20, 0, 0, 2, 16#BB#, 16#CC#);
      begin
         Framing.Reset (Reader);
         Framing.Add (Reader, (11, 0, 0, 8, 1, 2), Taken, Result);
         Check ("message: part, in parts", Result, Success);
         Check ("message: part taken whole", Taken = 6);

         Framing.Add (Reader, Tail, Taken, Result);
         Check ("message: what fits", Result, Success);
         Check ("message: as much as fits", Taken = 10);
         Check ("message: first whole",
                Framing.Has_Message (Reader)
                and then Framing.Message_Length (Reader) = 12);
         Framing.Take (Reader, First);
         Check ("message: first taken", First,
                (11, 0, 0, 8, 1, 2) & (1 .. 6 => 16#AA#));

         Framing.Add (Reader, Tail (11 .. Tail'Last), Taken, Result);
         Check ("message: the rest", Result, Success);
         Check ("message: the rest taken", Taken = 2);
         Check ("message: second whole",
                Framing.Has_Message (Reader)
                and then Framing.Message_Length (Reader) = 6);
         Framing.Take (Reader, Second);
         Check ("message: second taken", Second,
                (20, 0, 0, 2, 16#BB#, 16#CC#));
         Check ("message: none left", Framing.Is_Empty (Reader));

         Framing.Reset (Reader);
         Framing.Add (Reader, (1 .. 0 => 0), Taken, Result);
         Check ("message: empty fragment, in parts", Result,
                Failure (Unexpected_Message));
         Framing.Add (Reader, (11, 0, 0, 13), Taken, Result);
         Check ("message: too long, in parts", Result,
                Failure (Internal_Error));
      end;
   end Message_Checks;

   -------------------
   -- Record_Checks --
   -------------------

   procedure Record_Checks is
      Two    : constant Storage_Array (1 .. 15) :=
                 (23, 3, 3, 0, 3, 16#AA#, 16#BB#, 16#CC#,
                  21, 3, 3, 0, 2, 1, 0);
      Reader : Framing.Record_Reader;
      Used   : Storage_Count;
      Result : Outcome;
      Header : Framing.Header_Bytes;
   begin
      Framing.Reset (Reader);
      Framing.Feed (Reader, Two, Used, Result);
      Check ("record: first of two",
             not Result.Failed and then Used = 8
             and then Framing.Has_Record (Reader)
             and then Framing.Header (Reader)
               = (Kind => Application_Data_Content, Length => 3));
      declare
         Fragment : Storage_Array (1 .. 3);
      begin
         Framing.Take (Reader, Fragment);
         Check ("record: first fragment", Fragment, (16#AA#, 16#BB#, 16#CC#));
      end;
      Framing.Feed (Reader, Two (9 .. Two'Last), Used, Result);
      Check ("record: second of two",
             not Result.Failed and then Used = 7
             and then Framing.Has_Record (Reader)
             and then Framing.Header (Reader)
               = (Kind => Alert_Content, Length => 2));

      Framing.Reset (Reader);
      Framing.Feed (Reader, (23, 3, 3, 0, 0, 22), Used, Result);
      Check ("record: empty",
             not Result.Failed and then Used = 5
             and then Framing.Has_Record (Reader)
             and then Framing.Header (Reader).Length = 0);

      Framing.Reset (Reader);
      Framing.Feed (Reader, (22, 3), Used, Result);
      Check ("record: part of a header",
             not Result.Failed and then Used = 2
             and then not Framing.Has_Record (Reader));

      Feed_Header ("record: type 24", (24, 3, 3, 0, 1),
                   Failure (Unexpected_Message));
      Feed_Header ("record: type 0", (0, 3, 3, 0, 1),
                   Failure (Unexpected_Message));
      Feed_Header ("record: change_cipher_spec", (20, 3, 3, 0, 1), Success);
      Feed_Header ("record: longest", (23, 3, 3, 16#41#, 0), Success);
      Feed_Header ("record: too long", (23, 3, 3, 16#41#, 1),
                   Failure (Record_Overflow));
      Feed_Header ("record: version ignored", (22, 16#99#, 16#99#, 0, 1),
                   Success);

      Framing.Put_Header ((Handshake_Content, 300), Header);
      Check ("record: put header", Header, (22, 3, 3, 1, 44));
      Framing.Put_Header ((Handshake_Content, 300), Header, Initial => True);
      Check ("record: put initial header", Header, (22, 3, 1, 1, 44));
   end Record_Checks;

   ------------------
   -- Suite_Checks --
   ------------------

   procedure Suite_Checks is
   begin
      for Suite in Cipher_Suite loop
         Check ("suite: " & Suite'Image,
                Is_Suite_Code (Suite_Code (Suite))
                and then Suite_Of (Suite_Code (Suite)) = Suite);
      end loop;
      Check ("suite: 0x1301", Suite_Of (16#1301#) = AES_128_GCM_SHA256);
      Check ("suite: 0x1304", not Is_Suite_Code (16#1304#));
      Check ("suite: 0x1300", not Is_Suite_Code (16#1300#));
      Check ("suite: lengths",
             Key_Length (AES_128_GCM_SHA256) = 16
             and then Key_Length (AES_256_GCM_SHA384) = 32
             and then Key_Length (ChaCha20_Poly1305_SHA256) = 32
             and then Hash_Length (AES_256_GCM_SHA384) = 48
             and then Hash_Length (ChaCha20_Poly1305_SHA256) = 32);
   end Suite_Checks;

   -----------------
   -- Wipe_Checks --
   -----------------

   procedure Wipe_Checks is
      Item : Storage_Array (1 .. 40) := (others => 16#5A#);
   begin
      Wipe (Item);
      Check ("wipe", Item, (1 .. 40 => 0));
   end Wipe_Checks;

begin
   Suite_Checks;
   Record_Checks;
   Message_Checks;
   Key_Update_Checks;
   Alert_Checks;
   Wipe_Checks;
   Report ("framing, alerts and suites", Before, Checks_Made - First,
           "checks");
end Framing_Tests;
