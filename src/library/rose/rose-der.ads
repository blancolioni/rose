with System.Storage_Elements;

package Rose.DER
  with Pure, SPARK_Mode
is

   --  Reading DER (ITU-T X.690, section 10), the encoding of X.509
   --  certificates (#1861, ADR 0071). Only DER: each value has one
   --  encoding, and any other, including every BER form, is refused.
   --  Nothing is copied: an element is where its contents are, in the
   --  bytes that were read.
   --
   --  Read refuses indefinite lengths, lengths with needless bytes or in
   --  the long form when the short one would do, lengths of more than four
   --  bytes, tag numbers in the long form that the short form could hold or
   --  with needless bytes, and an element that runs past its parent. The
   --  checks of single values (Is_Valid_Integer and the rest) refuse the
   --  other forms that BER allows and DER doesn't.

   use System.Storage_Elements;

   type Tag_Class is (Universal, Application, Context_Specific, Private_Use);

   Max_Tag_Number : constant := 2 ** 21 - 1;
   --  Three bytes of tag number in the long form. X.509 uses none above 30.

   type Tag_Number is range 0 .. Max_Tag_Number;

   type Tag is
      record
         Class       : Tag_Class  := Universal;
         Constructed : Boolean    := False;
         Number      : Tag_Number := 0;
      end record;

   Boolean_Tag          : constant Tag := (Universal, False, 1);
   Integer_Tag          : constant Tag := (Universal, False, 2);
   Bit_String_Tag       : constant Tag := (Universal, False, 3);
   Octet_String_Tag     : constant Tag := (Universal, False, 4);
   Null_Tag             : constant Tag := (Universal, False, 5);
   Object_Id_Tag        : constant Tag := (Universal, False, 6);
   UTF8_String_Tag      : constant Tag := (Universal, False, 12);
   Sequence_Tag         : constant Tag := (Universal, True, 16);
   Set_Tag              : constant Tag := (Universal, True, 17);
   Printable_String_Tag : constant Tag := (Universal, False, 19);
   IA5_String_Tag       : constant Tag := (Universal, False, 22);
   UTC_Time_Tag         : constant Tag := (Universal, False, 23);
   Generalized_Time_Tag : constant Tag := (Universal, False, 24);

   function Context
     (Number      : Tag_Number;
      Constructed : Boolean)
      return Tag
   is (Context_Specific, Constructed, Number);
   --  [Number], as X.509 tags its optional fields.

   Max_Offset : constant Storage_Offset := 2 ** 29;
   --  The bytes read are indexed between -Max_Offset and Max_Offset, so
   --  that no sum or difference of indices overflows, even where
   --  Storage_Offset has 32 bits. An element longer than that is
   --  Truncated.

   subtype Index is Storage_Offset range -Max_Offset .. Max_Offset;

   type Element is
      record
         Kind  : Tag;
         Start : Index := 1;
         First : Index := 1;
         Last  : Index := 0;
      end record;
   --  An element of the bytes read: its tag, the index of its first byte,
   --  which is its tag's, and the indices of its contents, First .. Last.
   --  Last is First - 1 when it has none. The next element starts at
   --  Last + 1.

   type Status is (Valid, Truncated, Not_DER, Unsupported, Wrong_Tag);
   --  Truncated: the element runs past what it may use. Not_DER: it is in
   --  a form that DER doesn't allow. Unsupported: a length of more than
   --  four bytes, or a tag number above Max_Tag_Number. Wrong_Tag: it is
   --  well formed, but not what Expect wanted.

   function Is_Within
     (Data  : Storage_Array;
      Limit : Storage_Offset)
      return Boolean
   is (Data'Last < Max_Offset
       and then Data'First > -Max_Offset
       and then Limit <= Data'Last);
   --  True if Data's indices are what this package takes, and Limit is
   --  one of them, or Data'First - 1.

   procedure Read
     (Data   : Storage_Array;
      From   : Storage_Offset;
      Limit  : Storage_Offset;
      Item   : out Element;
      Result : out Status)
     with Pre  => Is_Within (Data, Limit)
                    and then From >= Data'First
                    and then From <= Limit + 1,
          Post => (if Result = Valid
                   then Item.Start = From
                     and then Item.First > From
                     and then Item.First <= Item.Last + 1
                     and then Item.Last <= Limit);
   --  The element whose tag is at From, which with its contents must end
   --  by Limit, the last index of its parent. Result is Truncated if From
   --  is Limit + 1: there is nothing there.

   procedure Expect
     (Data   : Storage_Array;
      From   : Storage_Offset;
      Limit  : Storage_Offset;
      Kind   : Tag;
      Item   : out Element;
      Result : out Status)
     with Pre  => Is_Within (Data, Limit)
                    and then From >= Data'First
                    and then From <= Limit + 1,
          Post => (if Result = Valid
                   then Item.Kind = Kind
                     and then Item.Start = From
                     and then Item.First > From
                     and then Item.First <= Item.Last + 1
                     and then Item.Last <= Limit);
   --  As Read, and Wrong_Tag if the element read isn't a Kind.

   function Is_Contained
     (Data : Storage_Array;
      Item : Element)
      return Boolean
   is (Data'Last < Max_Offset
       and then Data'First > -Max_Offset
       and then Item.First >= Data'First
       and then Item.First <= Item.Last + 1
       and then Item.Last <= Data'Last);
   --  True if Item's contents are in Data, as Read leaves them.

   function Length
     (Item : Element)
      return Storage_Count
   is (if Item.Last < Item.First then 0 else Item.Last - Item.First + 1)
     with Pre => Item.First <= Item.Last + 1
                   and then Item.First > Storage_Offset'First
                   and then Item.Last < Storage_Offset'Last;

   function Is_Valid_Boolean
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre  => Is_Contained (Data, Item),
          Post => (if Is_Valid_Boolean'Result then Item.First = Item.Last);
   --  True if Item's contents are one byte, 00 for False or FF for True.

   function Boolean_Value
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre => Is_Contained (Data, Item)
                   and then Is_Valid_Boolean (Data, Item);

   function Is_Valid_Integer
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre  => Is_Contained (Data, Item),
          Post => (if Is_Valid_Integer'Result then Item.First <= Item.Last);
   --  True if Item's contents are an integer in its one DER form: at least
   --  one byte, and no first byte that only repeats the sign of the next.

   function Is_Positive_Integer
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre => Is_Contained (Data, Item)
                   and then Is_Valid_Integer (Data, Item);
   --  True if the integer is above zero.

   procedure Small_Integer
     (Data  : Storage_Array;
      Item  : Element;
      Value : out Natural;
      Valid : out Boolean)
     with Pre => Is_Contained (Data, Item);
   --  The value of an integer from 0 to 2 ** 24 - 1, as a certificate's
   --  version and path length are. Valid is False if Item isn't one, in
   --  its one DER form.

   function Is_Valid_Null
     (Item : Element)
      return Boolean
   is (Item.Last = Item.First - 1);

   function Is_Valid_Object_Id
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre => Is_Contained (Data, Item);
   --  True if Item's contents are an object identifier: at least one
   --  byte, each part in base 128 without a needless leading byte, and the
   --  last byte ending a part.

   function Is_Object_Id
     (Data : Storage_Array;
      Item : Element;
      Id   : Storage_Array)
      return Boolean
     with Pre => Is_Contained (Data, Item) and then Id'Length <= 64;
   --  True if Item's contents are the bytes Id: the contents of the object
   --  identifier that Id encodes, without its tag and length.

   function Is_Valid_Bit_String
     (Data : Storage_Array;
      Item : Element)
      return Boolean
     with Pre  => Is_Contained (Data, Item),
          Post => (if Is_Valid_Bit_String'Result
                   then Item.First <= Item.Last
                     and then Data (Item.First) <= 7);
   --  True if Item's contents are a bit string in DER: a first byte that
   --  counts the unused bits of the last, from 0 to 7, 0 when there are no
   --  bits, and those unused bits all zero.

   function Unused_Bits
     (Data : Storage_Array;
      Item : Element)
      return Natural
     with Pre  => Is_Contained (Data, Item)
                    and then Is_Valid_Bit_String (Data, Item),
          Post => Unused_Bits'Result <= 7;

   type Seconds is range -2 ** 40 .. 2 ** 40;
   --  A moment, in seconds since 1970-01-01 00:00:00 UTC, without leap
   --  seconds, as Time.Clock.Realtime gives it in nanoseconds.

   procedure Time_Value
     (Data  : Storage_Array;
      Item  : Element;
      Value : out Seconds;
      Valid : out Boolean)
     with Pre => Is_Contained (Data, Item);
   --  The time that Item holds, a UTCTime or a GeneralizedTime in the forms
   --  that RFC 5280 (4.1.2.5) allows: YYMMDDHHMMSSZ, with years from 1950
   --  to 2049, or YYYYMMDDHHMMSSZ, with no fraction of a second. Valid is
   --  False if Item is neither, or names a day or time that doesn't exist.

end Rose.DER;
