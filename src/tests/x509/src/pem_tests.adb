with Ada.Characters.Latin_1;
with Ada.Text_IO;

with System.Storage_Elements;

with Rose.X509.PEM;

with Checks;
with Files;
with Vector_Files;

procedure PEM_Tests
  (Bundle  : String;
   Vectors : String)
is

   use System.Storage_Elements;
   use Rose.X509.PEM;

   LF : constant String := (1 => Ada.Characters.Latin_1.LF);
   CR : constant String := (1 => Ada.Characters.Latin_1.CR);

   Begin_Line : constant String := "-----BEGIN CERTIFICATE-----";
   End_Line   : constant String := "-----END CERTIFICATE-----";

   Before : constant Natural := Checks.Failures;
   Start  : constant Natural := Checks.Checks_Made;

   procedure Text_Check
     (Name     : String;
      Text     : String;
      Expected : Status;
      Bytes    : Storage_Array := (1 .. 0 => 0);
      Room     : Storage_Count := 64);
   --  Check that the first certificate of Text is Expected, and if it is
   --  Found, that it is Bytes, with Room bytes to decode it into.

   procedure Text_Check
     (Name     : String;
      Text     : String;
      Expected : Status;
      Bytes    : Storage_Array := (1 .. 0 => 0);
      Room     : Storage_Count := 64)
   is
      Data   : constant Storage_Array := Files.Text (Text);
      Next   : Storage_Offset := Data'First;
      Into   : Storage_Array (1 .. Room);
      Last   : Storage_Offset;
      Result : Status;
   begin
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM " & Name & ": " & Result'Image & " for "
                    & Expected'Image,
                    Result = Expected);
      if Expected = Found and then Result = Found then
         Checks.Check ("PEM " & Name & ": bytes", Into (1 .. Last), Bytes);
      end if;
   end Text_Check;

   function Block (Body_Text : String) return String
   is (Begin_Line & LF & Body_Text & LF & End_Line & LF);

begin
   --  The bundle, against x509.txt.

   declare
      Text    : constant Storage_Array := Files.Read (Bundle);
      Next    : Storage_Offset := Text'First;
      Into    : Storage_Array (1 .. 16_384);
      Last    : Storage_Offset;
      Result  : Status;
      File    : Ada.Text_IO.File_Type;
      Matched : Natural := 0;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Vectors);
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (File);
         begin
            if Line'Length > 4 and then Line (Line'First .. Line'First + 3)
              = "der "
            then
               Next_Certificate (Text, Next, Into, Last, Result);
               Checks.Check ("bundle certificate" & Natural'Image
                             (Matched + 1) & ": " & Result'Image,
                             Result = Found);
               if Result = Found then
                  Checks.Check ("bundle certificate" & Natural'Image
                                (Matched + 1) & ": bytes",
                                Into (1 .. Last),
                                Vector_Files.From_Hex
                                  (Line (Line'First + 4 .. Line'Last)));
               end if;
               Matched := Matched + 1;
            end if;
         end;
      end loop;
      Ada.Text_IO.Close (File);

      Next_Certificate (Text, Next, Into, Last, Result);
      Checks.Check ("bundle: no more certificates", Result = End_Of_Text);
      Checks.Check ("bundle: Next at the end", Next = Text'Last + 1);
   end;

   --  Text made by hand.

   Text_Check ("three bytes", Block ("AAEC"), Found, (0, 1, 2));
   Text_Check ("two bytes", Block ("AAE="), Found, (0, 1));
   Text_Check ("one byte", Block ("AA=="), Found, (1 => 0));
   Text_Check ("lines and spaces",
               "# a name" & CR & LF & Begin_Line & "  " & CR & LF
               & "AA" & CR & LF & " EC" & ASCII.HT & "AAE=" & CR & LF
               & End_Line & CR & LF,
               Found, (0, 1, 2, 0, 1));
   Text_Check ("after another label",
               "-----BEGIN PRIVATE KEY-----" & LF & "AAAA" & LF
               & "-----END PRIVATE KEY-----" & LF & Block ("AQID"),
               Found, (1, 2, 3));
   Text_Check ("padding bits set", Block ("AAF="), Bad_Base64);
   Text_Check ("padding bits set, two", Block ("AB=="), Bad_Base64);
   Text_Check ("three padding", Block ("A==="), Bad_Base64);
   Text_Check ("padding in the middle", Block ("AA=A"), Bad_Base64);
   Text_Check ("digits after padding", Block ("AA==AAAA"), Bad_Base64);
   Text_Check ("incomplete group", Block ("AAE"), Bad_Base64);
   Text_Check ("not base 64", Block ("AA*C"), Bad_Base64);
   Text_Check ("empty block", Block (""), Bad_Base64);
   Text_Check ("text after BEGIN", Begin_Line & "x" & LF & "AAEC" & LF
               & End_Line & LF, Bad_Base64);
   Text_Check ("END not at a line start",
               Begin_Line & LF & "AAEC" & End_Line & LF, Unterminated);
   Text_Check ("too large", Block ("AAECAwQF"), Too_Large, Room => 5);
   Text_Check ("too large, then padding", Block ("AAECAwQFBg=="),
               Too_Large, Room => 5);
   Text_Check ("too large, then not base 64", Block ("AAECAwQF*"),
               Too_Large, Room => 5);
   Text_Check ("exactly fits", Block ("AAECAwQF"), Found, (0, 1, 2, 3, 4, 5),
               Room => 6);
   Text_Check ("no END", Begin_Line & LF & "AAEC" & LF, Unterminated);
   Text_Check ("nothing", "", End_Of_Text);
   Text_Check ("no block", "# just a comment" & LF, End_Of_Text);
   Text_Check ("BEGIN not at a line start", "x" & Block ("AAEC"),
               End_Of_Text);

   declare
      Data   : constant Storage_Array :=
                 Files.Text (Block ("AA*C") & Block ("AQID"));
      Next   : Storage_Offset := Data'First;
      Into   : Storage_Array (1 .. 16);
      Last   : Storage_Offset;
      Result : Status;
   begin
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM after a bad block: bad", Result = Bad_Base64);
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM after a bad block: found",
                    Result = Found and then Into (1 .. Last) = (1, 2, 3));
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM after a bad block: end", Result = End_Of_Text);
   end;

   --  A block that the next BEGIN line ends, with no END line of its own,
   --  doesn't swallow the next block (#2343).

   declare
      Data   : constant Storage_Array :=
                 Files.Text (Begin_Line & LF & "AAEC" & LF & Block ("AQID"));
      Next   : Storage_Offset := Data'First;
      Into   : Storage_Array (1 .. 16);
      Last   : Storage_Offset;
      Result : Status;
   begin
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM BEGIN inside a block: unterminated",
                    Result = Unterminated);
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM BEGIN inside a block: next found",
                    Result = Found and then Into (1 .. Last) = (1, 2, 3));
      Next_Certificate (Data, Next, Into, Last, Result);
      Checks.Check ("PEM BEGIN inside a block: end", Result = End_Of_Text);
   end;

   Checks.Report ("PEM", Before, Checks.Checks_Made - Start, "checks");
end PEM_Tests;
