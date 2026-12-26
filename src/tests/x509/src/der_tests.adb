with System.Storage_Elements;

with Rose.DER;

with Checks;

procedure DER_Tests is

   use System.Storage_Elements;
   use Rose.DER;

   Before : constant Natural := Checks.Failures;
   Start  : constant Natural := Checks.Checks_Made;

   function Bytes (Item : Storage_Array) return Storage_Array;
   --  Item, indexed from 1.

   function Text (Item : String) return Storage_Array;
   --  Item's characters, as bytes indexed from 1.

   function Value_Of
     (Data : Storage_Array;
      Kind : Tag)
      return Element;
   --  The whole of Data as the contents of one element of kind Kind.

   procedure Read_Check
     (Name     : String;
      Data     : Storage_Array;
      Expected : Rose.DER.Status);
   --  Check that reading the element at the start of Data, up to its end,
   --  gives Expected.

   procedure Element_Check
     (Name   : String;
      Data   : Storage_Array;
      Kind   : Tag;
      First  : Storage_Offset;
      Last   : Storage_Offset);
   --  Check that the element at the start of Data is valid, of kind Kind,
   --  with contents First .. Last.

   procedure Time_Check
     (Name     : String;
      Kind     : Tag;
      Item     : String;
      Valid    : Boolean;
      Expected : Seconds := 0);

   -----------
   -- Bytes --
   -----------

   function Bytes (Item : Storage_Array) return Storage_Array is
      Result : constant Storage_Array (1 .. Item'Length) := Item;
   begin
      return Result;
   end Bytes;

   -------------------
   -- Element_Check --
   -------------------

   procedure Element_Check
     (Name   : String;
      Data   : Storage_Array;
      Kind   : Tag;
      First  : Storage_Offset;
      Last   : Storage_Offset)
   is
      Item   : Element;
      Result : Rose.DER.Status;
   begin
      Read (Data, Data'First, Data'Last, Item, Result);
      Checks.Check (Name & ": valid", Result = Valid);
      if Result = Valid then
         Checks.Check (Name & ": tag", Item.Kind = Kind);
         Checks.Check (Name & ": contents",
                       Item.First = First and then Item.Last = Last);
      end if;
   end Element_Check;

   ----------------
   -- Read_Check --
   ----------------

   procedure Read_Check
     (Name     : String;
      Data     : Storage_Array;
      Expected : Rose.DER.Status)
   is
      Item   : Element;
      Result : Rose.DER.Status;
   begin
      Read (Data, Data'First, Data'Last, Item, Result);
      Checks.Check
        (Name & ": " & Result'Image & " for " & Expected'Image,
         Result = Expected);
   end Read_Check;

   ----------
   -- Text --
   ----------

   function Text (Item : String) return Storage_Array is
      Result : Storage_Array (1 .. Item'Length);
   begin
      for I in Item'Range loop
         Result (Storage_Offset (I - Item'First + 1)) :=
           Character'Pos (Item (I));
      end loop;
      return Result;
   end Text;

   ----------------
   -- Time_Check --
   ----------------

   procedure Time_Check
     (Name     : String;
      Kind     : Tag;
      Item     : String;
      Valid    : Boolean;
      Expected : Seconds := 0)
   is
      Data  : constant Storage_Array := Text (Item);
      Value : Seconds;
      Got   : Boolean;
   begin
      Time_Value (Data, Value_Of (Data, Kind), Value, Got);
      Checks.Check ("time " & Name & ": " & Item, Got = Valid);
      if Valid and then Got then
         Checks.Check ("time " & Name & ": " & Item & " is" & Value'Image,
                       Value = Expected);
      end if;
   end Time_Check;

   --------------
   -- Value_Of --
   --------------

   function Value_Of
     (Data : Storage_Array;
      Kind : Tag)
      return Element
   is (Kind => Kind, Start => Data'First, First => Data'First,
       Last => Data'Last);

   Long_Contents : constant Storage_Array (1 .. 128) := (others => 1);

begin

   --  Tags and lengths.

   Element_Check ("short integer", Bytes ((2, 1, 5)), Integer_Tag, 3, 3);
   Element_Check ("empty sequence", Bytes ((16#30#, 0)), Sequence_Tag, 3, 2);
   Element_Check ("context 3", Bytes ((16#A3#, 0)), Context (3, True), 3, 2);
   Element_Check ("private", Bytes ((16#C1#, 0)),
                  (Private_Use, False, 1), 3, 2);
   Element_Check ("application", Bytes ((16#61#, 0)),
                  (Application, True, 1), 3, 2);
   Element_Check ("long length",
                  Bytes ((2, 16#81#, 16#80#)) & Long_Contents,
                  Integer_Tag, 4, 131);
   Element_Check ("tag 31", Bytes ((16#1F#, 16#1F#, 0)),
                  (Universal, False, 31), 4, 3);
   Element_Check ("tag 128", Bytes ((16#9F#, 16#81#, 16#00#, 0)),
                  (Context_Specific, False, 128), 5, 4);
   Element_Check ("largest tag",
                  Bytes ((16#1F#, 16#FF#, 16#FF#, 16#7F#, 0)),
                  (Universal, False, Max_Tag_Number), 6, 5);

   Read_Check ("nothing", Bytes ((1 .. 0 => 0)), Truncated);
   Read_Check ("tag only", Bytes ((1 => 2)), Truncated);
   Read_Check ("contents short", Bytes ((2, 2, 1)), Truncated);
   Read_Check ("length bytes short", Bytes ((2, 16#82#, 1)), Truncated);
   Read_Check ("indefinite", Bytes ((16#30#, 16#80#, 0, 0)), Not_DER);
   Read_Check ("long form for short length", Bytes ((2, 16#81#, 1, 5)),
               Not_DER);
   Read_Check ("length with leading zero",
               Bytes ((2, 16#82#, 0, 16#80#)) & Long_Contents, Not_DER);
   Read_Check ("five length bytes", Bytes ((2, 16#85#, 0, 0, 0, 0, 1, 5)),
               Unsupported);
   Read_Check ("reserved length", Bytes ((2, 16#FF#)), Unsupported);
   Read_Check ("long form for tag 30", Bytes ((16#1F#, 16#1E#, 0)),
               Not_DER);
   Read_Check ("tag with leading zero", Bytes ((16#1F#, 16#80#, 16#1F#, 0)),
               Not_DER);
   Read_Check ("four tag bytes",
               Bytes ((16#1F#, 16#81#, 16#80#, 16#80#, 0, 0)), Unsupported);
   Read_Check ("tag cut short", Bytes ((16#1F#, 16#81#)), Truncated);

   declare
      Data   : constant Storage_Array := Bytes ((2, 1, 5, 2, 1, 6));
      Item   : Element;
      Result : Rose.DER.Status;
   begin
      Read (Data, 1, 2, Item, Result);
      Checks.Check ("past its limit", Result = Truncated);
      Read (Data, 4, Data'Last, Item, Result);
      Checks.Check ("second element",
                    Result = Valid and then Item.Start = 4
                    and then Item.First = 6 and then Item.Last = 6);
      Read (Data, 7, Data'Last, Item, Result);
      Checks.Check ("after the last", Result = Truncated);
      Expect (Data, 1, Data'Last, Octet_String_Tag, Item, Result);
      Checks.Check ("wrong tag", Result = Wrong_Tag);
      Expect (Data, 1, Data'Last, Integer_Tag, Item, Result);
      Checks.Check ("right tag", Result = Valid);
   end;

   --  Values.

   declare
      function Integer_Valid (Item : Storage_Array) return Boolean
      is (Is_Valid_Integer (Item, Value_Of (Item, Integer_Tag)));

      function Positive (Item : Storage_Array) return Boolean
      is (Is_Positive_Integer (Item, Value_Of (Item, Integer_Tag)));

      procedure Small (Item : Storage_Array; Valid : Boolean; V : Natural);

      procedure Small (Item : Storage_Array; Valid : Boolean; V : Natural)
      is
         Got_Value : Natural;
         Got_Valid : Boolean;
      begin
         Small_Integer (Item, Value_Of (Item, Integer_Tag),
                        Got_Value, Got_Valid);
         Checks.Check ("small integer" & V'Image & " valid",
                       Got_Valid = Valid);
         if Valid and then Got_Valid then
            Checks.Check ("small integer" & V'Image, Got_Value = V);
         end if;
      end Small;

   begin
      Checks.Check ("integer 0", Integer_Valid (Bytes ((1 => 0))));
      Checks.Check ("integer 00 7F", not Integer_Valid (Bytes ((0, 16#7F#))));
      Checks.Check ("integer 00 80", Integer_Valid (Bytes ((0, 16#80#))));
      Checks.Check ("integer FF 80",
                    not Integer_Valid (Bytes ((16#FF#, 16#80#))));
      Checks.Check ("integer FF 7F", Integer_Valid (Bytes ((16#FF#, 16#7F#))));
      Checks.Check ("integer empty",
                    not Integer_Valid (Bytes ((1 .. 0 => 0))));
      Checks.Check ("0 not positive", not Positive (Bytes ((1 => 0))));
      Checks.Check ("1 positive", Positive (Bytes ((1 => 1))));
      Checks.Check ("80 not positive", not Positive (Bytes ((1 => 16#80#))));
      Checks.Check ("00 80 positive", Positive (Bytes ((0, 16#80#))));

      Small (Bytes ((1 => 0)), True, 0);
      Small (Bytes ((1 => 16#7F#)), True, 127);
      Small (Bytes ((0, 16#FF#, 16#FF#, 16#FF#)), True, 2 ** 24 - 1);
      Small (Bytes ((1, 0, 0, 0)), False, 2 ** 24);
      Small (Bytes ((1 => 16#80#)), False, 128);
      Small (Bytes ((0, 0)), False, 1);
   end;

   declare
      function Valid (Item : Storage_Array) return Boolean
      is (Is_Valid_Boolean (Item, Value_Of (Item, Boolean_Tag)));
      True_Item : constant Storage_Array := Bytes ((1 => 16#FF#));
   begin
      Checks.Check ("boolean FF", Valid (True_Item)
                    and then Boolean_Value
                      (True_Item, Value_Of (True_Item, Boolean_Tag)));
      Checks.Check ("boolean 00", Valid (Bytes ((1 => 0))));
      Checks.Check ("boolean 01", not Valid (Bytes ((1 => 1))));
      Checks.Check ("boolean 00 00", not Valid (Bytes ((0, 0))));
      Checks.Check ("null", Is_Valid_Null (Value_Of (Bytes ((1 .. 0 => 0)),
                                                    Null_Tag)));
      Checks.Check ("null with contents",
                    not Is_Valid_Null (Value_Of (Bytes ((1 => 0)),
                                                 Null_Tag)));
   end;

   declare
      function Valid (Item : Storage_Array) return Boolean
      is (Is_Valid_Object_Id (Item, Value_Of (Item, Object_Id_Tag)));
      Id : constant Storage_Array := Bytes ((16#2A#, 16#86#, 16#48#));
   begin
      Checks.Check ("object id", Valid (Id));
      Checks.Check ("object id is", Is_Object_Id
                    (Id, Value_Of (Id, Object_Id_Tag), Id));
      Checks.Check ("object id isn't", not Is_Object_Id
                    (Id, Value_Of (Id, Object_Id_Tag),
                     Bytes ((16#2A#, 16#86#))));
      Checks.Check ("object id cut short", not Valid (Bytes ((16#2A#,
                                                              16#86#))));
      Checks.Check ("object id leading 80",
                    not Valid (Bytes ((16#80#, 1))));
      Checks.Check ("object id part with 80",
                    not Valid (Bytes ((16#2A#, 16#80#, 1))));
      Checks.Check ("object id empty", not Valid (Bytes ((1 .. 0 => 0))));
   end;

   declare
      function Valid (Item : Storage_Array) return Boolean
      is (Is_Valid_Bit_String (Item, Value_Of (Item, Bit_String_Tag)));
      Seven : constant Storage_Array := Bytes ((7, 16#80#));
   begin
      Checks.Check ("bit string empty", Valid (Bytes ((1 => 0))));
      Checks.Check ("bit string empty with unused",
                    not Valid (Bytes ((1 => 1))));
      Checks.Check ("bit string 8 unused", not Valid (Bytes ((8, 0))));
      Checks.Check ("bit string 3 unused", Valid (Bytes ((3, 16#F8#))));
      Checks.Check ("bit string unused set", not Valid (Bytes ((3, 16#FC#))));
      Checks.Check ("bit string 7 unused",
                    Valid (Seven)
                    and then Unused_Bits
                      (Seven, Value_Of (Seven, Bit_String_Tag)) = 7);
      Checks.Check ("bit string none",
                    not Valid (Bytes ((1 .. 0 => 0))));
   end;

   Time_Check ("epoch", UTC_Time_Tag, "700101000000Z", True, 0);
   Time_Check ("last UTCTime", UTC_Time_Tag, "491231235959Z", True,
               2_524_607_999);
   Time_Check ("first UTCTime", UTC_Time_Tag, "500101000000Z", True,
               -631_152_000);
   Time_Check ("leap day 2000", UTC_Time_Tag, "000229000000Z", True,
               951_782_400);
   Time_Check ("no leap day 2001", UTC_Time_Tag, "010229000000Z", False);
   Time_Check ("second 60", UTC_Time_Tag, "991231235960Z", False);
   Time_Check ("hour 24", UTC_Time_Tag, "991231240000Z", False);
   Time_Check ("day 0", UTC_Time_Tag, "990100000000Z", False);
   Time_Check ("31 April", UTC_Time_Tag, "990431000000Z", False);
   Time_Check ("no Z", UTC_Time_Tag, "700101000000", False);
   Time_Check ("offset", UTC_Time_Tag, "7001010000+0000", False);
   Time_Check ("not a digit", UTC_Time_Tag, "70010100000AZ", False);
   Time_Check ("GeneralizedTime 2050", Generalized_Time_Tag,
               "20500101000000Z", True, 2_524_608_000);
   Time_Check ("GeneralizedTime 2000", Generalized_Time_Tag,
               "20000229120000Z", True, 951_825_600);
   Time_Check ("no leap day 2100", Generalized_Time_Tag, "21000229000000Z",
               False);
   Time_Check ("last day", Generalized_Time_Tag, "99991231235959Z", True,
               253_402_300_799);
   Time_Check ("year 0", Generalized_Time_Tag, "00000101000000Z", True,
               -62_167_219_200);
   Time_Check ("fraction", Generalized_Time_Tag, "20500101000000.5Z", False);
   Time_Check ("UTCTime length as GeneralizedTime", Generalized_Time_Tag,
               "500101000000Z", False);
   Time_Check ("GeneralizedTime length as UTCTime", UTC_Time_Tag,
               "20500101000000Z", False);
   Time_Check ("not a time", Integer_Tag, "700101000000Z", False);

   Checks.Report ("DER", Before, Checks.Checks_Made - Start, "checks");
end DER_Tests;
