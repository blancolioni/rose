--  An entry's times, from its extra fields (Appnote 4.5) or its DOS date
--  and time: see Zip_Trees.

with Ada.Streams;
with Interfaces;

private package Zip_Trees.Times is

   procedure Entry_Times
     (Central   : Ada.Streams.Stream_Element_Array;
      Local     : Ada.Streams.Stream_Element_Array;
      Date_Time : Interfaces.Unsigned_32;
      Created   : out Time;
      Modified  : out Time);
   --  The times of an entry whose extra field in the central directory is
   --  Central, whose extra field in its local header is Local, and whose
   --  DOS date and time are Date_Time: the time in the low 16 bits, the
   --  date in the high

end Zip_Trees.Times;
