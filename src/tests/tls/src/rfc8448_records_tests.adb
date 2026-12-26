with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.TLS.Framing;
with Rose.TLS.Records;

with Checks;
with Vector_Files;

procedure RFC8448_Records_Tests (Path : String) is

   use System.Storage_Elements;
   use Rose.TLS;
   use Checks;
   use Vector_Files;

   package Byte_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, Storage_Array);

   package Framing renames Rose.TLS.Framing;
   package Records renames Rose.TLS.Records;

   Suite : constant Cipher_Suite := AES_128_GCM_SHA256;
   --  What every handshake of RFC 8448 picks.

   type Side_Name is (Client, Server);

   type Side_State is
      record
         Sealer   : Records.Protection;
         Opener   : Records.Protection;
         Finished : Boolean := False;
         --  True once the side has sent its Finished, after which it
         --  protects with its application traffic secret.
         Moved    : Boolean := False;
         --  True once it does: the trace derives that secret after the
         --  record with the Finished.
      end record;

   File    : Ada.Text_IO.File_Type;
   Before  : constant Natural := Failures;
   Opened  : Natural := 0;
   Secrets : Byte_Maps.Map;
   --  The first traffic secret derived with each label.
   Sides   : array (Side_Name) of Side_State;

   function Has_Finished (Payload : Storage_Array) return Boolean;
   --  True if the handshake messages in Payload include a Finished.

   procedure On_Record
     (Side     : Side_Name;
      Kind     : String;
      Payload  : Storage_Array;
      Complete : Storage_Array);

   ------------------
   -- Has_Finished --
   ------------------

   function Has_Finished (Payload : Storage_Array) return Boolean is
      Next : Storage_Offset := Payload'First;
   begin
      while Next + 3 <= Payload'Last loop
         if Handshake_Type (Payload (Next)) = Finished then
            return True;
         end if;
         Next := Next + 4
           + Storage_Count (Payload (Next + 1)) * 65536
           + Storage_Count (Payload (Next + 2)) * 256
           + Storage_Count (Payload (Next + 3));
      end loop;
      return False;
   end Has_Finished;

   ---------------
   -- On_Record --
   ---------------

   procedure On_Record
     (Side     : Side_Name;
      Kind     : String;
      Payload  : Storage_Array;
      Complete : Storage_Array)
   is
      Name    : constant String :=
                  "rfc8448 records " & Side'Image & " " & Kind
                  & Natural'Image (Opened + 1);
      State   : Side_State renames Sides (Side);
      Content : constant Content_Type :=
                  (if Kind = "handshake" then Handshake_Content
                   elsif Kind = "alert" then Alert_Content
                   else Application_Data_Content);
      Prefix  : constant String :=
                  (case Side is
                      when Client => "c ",
                      when Server => "s ");
   begin
      if Complete'Length = Payload'Length + Record_Header_Length then
         return;
      end if;

      if not Records.Is_Started (State.Sealer) then
         Records.Start
           (State.Sealer, Suite, Secrets.Element (Prefix & "hs traffic"));
         Records.Start
           (State.Opener, Suite, Secrets.Element (Prefix & "hs traffic"));
      elsif State.Finished and then not State.Moved then
         Records.Start
           (State.Sealer, Suite, Secrets.Element (Prefix & "ap traffic"));
         Records.Start
           (State.Opener, Suite, Secrets.Element (Prefix & "ap traffic"));
         State.Moved := True;
      end if;

      declare
         Sealed : Storage_Array
           (1 .. Records.Sealed_Length (Payload'Length, 0));
      begin
         Records.Seal (State.Sealer, Content, Payload, 0, Sealed);
         Check (Name & ": sealed", Sealed, Complete);
      end;

      declare
         Header   : constant Framing.Header_Bytes :=
                      Complete (Complete'First .. Complete'First + 4);
         Fragment : Storage_Array :=
                      Complete (Complete'First + 5 .. Complete'Last);
         Spare    : Records.Protection := State.Opener;
         Got_Kind : Content_Type;
         Length   : Storage_Count;
         Result   : Outcome;
      begin
         Fragment (Fragment'Last) := Fragment (Fragment'Last) xor 1;
         Records.Open (Spare, Header, Fragment, Got_Kind, Length, Result);
         Check (Name & ": tampered", Result, Failure (Bad_Record_MAC));

         Fragment := Complete (Complete'First + 5 .. Complete'Last);
         Records.Open
           (State.Opener, Header, Fragment, Got_Kind, Length, Result);
         Check (Name & ": opened", Result, Success);
         Check (Name & ": type", Got_Kind = Content);
         Check (Name & ": content",
                Length = Payload'Length
                and then Fragment
                  (Fragment'First .. Fragment'First + Length - 1) = Payload);
      end;

      if Kind = "handshake" and then Has_Finished (Payload) then
         State.Finished := True;
      end if;
      Opened := Opened + 1;
   end On_Record;

begin
   Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Path);
   while not Ada.Text_IO.End_Of_File (File) loop
      declare
         Line   : constant String := Ada.Text_IO.Get_Line (File);
         Fields : Field_Array;
         Count  : Natural;

         function Text (Index : Positive) return String
         is (Line (Fields (Index).First .. Fields (Index).Last));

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

         if Count = 6 and then Text (1) = "derive"
           and then not Secrets.Contains (Label)
         then
            Secrets.Insert (Label, From_Hex (Text (6)));
         elsif Count = 5 and then Text (1) = "record" then
            On_Record
              (Side     => (if Text (2) = "client" then Client else Server),
               Kind     => Text (3),
               Payload  => From_Hex (Text (4)),
               Complete => From_Hex (Text (5)));
         end if;
      end;
   end loop;
   Ada.Text_IO.Close (File);

   Report ("rfc8448 records", Before, Opened,
           "protected records in " & Path);
end RFC8448_Records_Tests;
