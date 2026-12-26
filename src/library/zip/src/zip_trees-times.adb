package body Zip_Trees.Times is

   use Ada.Streams;
   use type Interfaces.Integer_64;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;

   Nanoseconds : constant := 1_000_000_000;

   function Days_From_Civil
     (Year, Month, Day : Interfaces.Integer_64)
      return Interfaces.Integer_64;
   --  Days from 1970-01-01 to Year-Month-Day, in the proleptic Gregorian
   --  calendar, for years from 1 on

   function Field
     (Extra : Stream_Element_Array;
      Tag   : Interfaces.Unsigned_64)
      return Stream_Element_Array;
   --  The data of Extra's first field with Tag, or an empty array if it
   --  has none, or if that field runs past the end of Extra

   function From_DOS (Date_Time : Interfaces.Unsigned_32) return Time;
   --  A DOS date and time. Fields out of range are brought into range
   --  rather than refused: a time is no reason to refuse a tree.

   function From_NTFS (Bytes : Stream_Element_Array) return Time
     with Pre => Bytes'Length = 8;
   --  A count of 100 ns since 1601-01-01 UTC, as the NTFS field gives it,
   --  brought into Time's range

   function From_Unix (Bytes : Stream_Element_Array) return Time
     with Pre => Bytes'Length = 4;
   --  An unsigned 32-bit count of seconds since 1970, as the extended
   --  timestamp field gives it, so up to 2106-02-07 (#2039). Info-ZIP
   --  describes the field as signed, which ends in 2038; read unsigned,
   --  the times it gives up are before 1970, which Core.Units.Time can't
   --  hold anyway (ADR 0053), and other unzip programs read it so too.

   function Little_Endian
     (Bytes : Stream_Element_Array)
      return Interfaces.Unsigned_64;
   --  Bytes, least significant first

   ---------------------
   -- Days_From_Civil --
   ---------------------

   function Days_From_Civil
     (Year, Month, Day : Interfaces.Integer_64)
      return Interfaces.Integer_64
   is
      Y   : constant Interfaces.Integer_64 :=
        (if Month <= 2 then Year - 1 else Year);
      Era : constant Interfaces.Integer_64 := Y / 400;
      YoE : constant Interfaces.Integer_64 := Y - Era * 400;
      DoY : constant Interfaces.Integer_64 :=
        (153 * (if Month > 2 then Month - 3 else Month + 9) + 2) / 5
        + Day - 1;
      DoE : constant Interfaces.Integer_64 :=
        YoE * 365 + YoE / 4 - YoE / 100 + DoY;
   begin
      return Era * 146_097 + DoE - 719_468;
   end Days_From_Civil;

   -----------------
   -- Entry_Times --
   -----------------

   procedure Entry_Times
     (Central   : Ada.Streams.Stream_Element_Array;
      Local     : Ada.Streams.Stream_Element_Array;
      Date_Time : Interfaces.Unsigned_32;
      Created   : out Time;
      Modified  : out Time)
   is
      Extended_Tag : constant := 16#5455#;
      NTFS_Tag     : constant := 16#000A#;

      Extended : constant Stream_Element_Array :=
        Field (Central, Extended_Tag);
   begin
      --  The extended timestamp: flags, then the times that they name.
      --  The central directory's copy has the modification time only.

      if Extended'Length >= 5
        and then (Extended (Extended'First) and 1) /= 0
      then
         Modified :=
           From_Unix (Extended (Extended'First + 1 .. Extended'First + 4));
         Created := Modified;

         declare
            Local_Times : constant Stream_Element_Array :=
              Field (Local, Extended_Tag);
            Flags       : Stream_Element;
            Next        : Stream_Element_Offset;
         begin
            if Local_Times'Length >= 1 then
               Flags := Local_Times (Local_Times'First);
               Next := Local_Times'First + 1;
               if (Flags and 1) /= 0 then
                  Next := Next + 4;
               end if;
               if (Flags and 2) /= 0 then
                  Next := Next + 4;
               end if;
               if (Flags and 4) /= 0
                 and then Next + 3 <= Local_Times'Last
               then
                  Created := From_Unix (Local_Times (Next .. Next + 3));
               end if;
            end if;
         end;
         return;
      end if;

      --  The NTFS field: four reserved bytes, then attributes, of which
      --  attribute 1 has the modification, access and creation times

      for Copy in 1 .. 2 loop
         declare
            NTFS : constant Stream_Element_Array :=
              Field ((if Copy = 1 then Central else Local), NTFS_Tag);
            Next : Stream_Element_Offset := NTFS'First + 4;
         begin
            while Next + 3 <= NTFS'Last loop
               declare
                  Tag    : constant Interfaces.Unsigned_64 :=
                    Little_Endian (NTFS (Next .. Next + 1));
                  Length : constant Stream_Element_Offset :=
                    Stream_Element_Offset
                      (Little_Endian (NTFS (Next + 2 .. Next + 3)));
               begin
                  if Tag = 1 and then Length >= 24
                    and then Next + 3 + 24 <= NTFS'Last
                  then
                     Modified := From_NTFS (NTFS (Next + 4 .. Next + 11));
                     Created := From_NTFS (NTFS (Next + 20 .. Next + 27));
                     return;
                  end if;
                  Next := Next + 4 + Length;
               end;
            end loop;
         end;
      end loop;

      Modified := From_DOS (Date_Time);
      Created := Modified;
   end Entry_Times;

   -----------
   -- Field --
   -----------

   function Field
     (Extra : Stream_Element_Array;
      Tag   : Interfaces.Unsigned_64)
      return Stream_Element_Array
   is
      Index : Stream_Element_Offset := Extra'First;
   begin
      while Index + 3 <= Extra'Last loop
         declare
            This   : constant Interfaces.Unsigned_64 :=
              Little_Endian (Extra (Index .. Index + 1));
            Length : constant Stream_Element_Offset :=
              Stream_Element_Offset
                (Little_Endian (Extra (Index + 2 .. Index + 3)));
         begin
            if This = Tag then
               exit when Index + 3 + Length > Extra'Last;
               return Extra (Index + 4 .. Index + 3 + Length);
            end if;
            Index := Index + 4 + Length;
         end;
      end loop;

      return Extra (Extra'First .. Extra'First - 1);
   end Field;

   --------------
   -- From_DOS --
   --------------

   function From_DOS (Date_Time : Interfaces.Unsigned_32) return Time is

      function Bits (First, Count : Natural) return Interfaces.Integer_64 is
        (Interfaces.Integer_64
           (Interfaces.Shift_Right (Date_Time, First)
            and (Interfaces.Shift_Left (Interfaces.Unsigned_32'(1), Count)
                 - 1)));

      function Clamp
        (Value, Low, High : Interfaces.Integer_64)
         return Interfaces.Integer_64
      is (Interfaces.Integer_64'Max
            (Low, Interfaces.Integer_64'Min (High, Value)));

      Seconds : constant Interfaces.Integer_64 :=
        Clamp (Bits (0, 5) * 2, 0, 59);
      Minutes : constant Interfaces.Integer_64 := Clamp (Bits (5, 6), 0, 59);
      Hours   : constant Interfaces.Integer_64 := Clamp (Bits (11, 5), 0, 23);
      Day     : constant Interfaces.Integer_64 := Clamp (Bits (16, 5), 1, 31);
      Month   : constant Interfaces.Integer_64 := Clamp (Bits (21, 4), 1, 12);
      Year    : constant Interfaces.Integer_64 := 1980 + Bits (25, 7);
   begin
      return Time
        ((Days_From_Civil (Year, Month, Day) * 86_400
          + Hours * 3_600 + Minutes * 60 + Seconds) * Nanoseconds);
   end From_DOS;

   ---------------
   -- From_NTFS --
   ---------------

   function From_NTFS (Bytes : Stream_Element_Array) return Time is
      Ticks  : constant Interfaces.Unsigned_64 := Little_Endian (Bytes);
      Epoch  : constant := 116_444_736_000_000_000;   --  1970, in ticks
      Limit  : constant Interfaces.Unsigned_64 :=
        Interfaces.Unsigned_64 (Interfaces.Integer_64'Last / 100);
      Signed : Interfaces.Integer_64;
   begin
      if Ticks >= Epoch then
         Signed := Interfaces.Integer_64
           (Interfaces.Unsigned_64'Min (Ticks - Epoch, Limit));
      else
         Signed := -Interfaces.Integer_64
           (Interfaces.Unsigned_64'Min (Epoch - Ticks, Limit));
      end if;
      return Time (Signed * 100);
   end From_NTFS;

   ---------------
   -- From_Unix --
   ---------------

   function From_Unix (Bytes : Stream_Element_Array) return Time is
   begin
      return Time (Interfaces.Integer_64 (Little_Endian (Bytes))
                   * Nanoseconds);
   end From_Unix;

   -------------------
   -- Little_Endian --
   -------------------

   function Little_Endian
     (Bytes : Stream_Element_Array)
      return Interfaces.Unsigned_64
   is
      Result : Interfaces.Unsigned_64 := 0;
   begin
      for Index in reverse Bytes'Range loop
         Result := Interfaces.Shift_Left (Result, 8)
           + Interfaces.Unsigned_64 (Bytes (Index));
      end loop;
      return Result;
   end Little_Endian;

end Zip_Trees.Times;
