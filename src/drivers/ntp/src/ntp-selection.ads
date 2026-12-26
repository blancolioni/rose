with NTP.Packets;

package NTP.Selection is

   pragma Pure;

   --  The choice among several servers' answers in a round (ADR 0072,
   --  section 7). Two answers agree when their offsets are within
   --  Tolerance plus half their round trips of each other. The offset
   --  used is the median of the largest set of answers that all agree.
   --
   --  Each answer gives a range: its offset, give or take half of
   --  Tolerance and half its round trip. Two answers agree exactly when
   --  their ranges meet, and ranges on a line that all meet each other
   --  have a point in common, so the largest agreeing set is the most
   --  ranges that cover one point.

   Max_Samples : constant := 8;
   --  ADR 0072 asks up to four servers a round.

   Tolerance : constant Nanoseconds := 100 * Millisecond;

   type Sample is
      record
         Offset     : Nanoseconds := 0;
         Round_Trip : Nanoseconds := 0;
      end record;
   --  A usable reply's offset and round trip, as NTP.Packets.Parse gives
   --  them.

   type Sample_Array is array (Positive range <>) of Sample;

   function Valid (Item : Sample) return Boolean
   is (Item.Offset in -Max_Offset .. Max_Offset
       and then Item.Round_Trip in 0 .. NTP.Packets.Max_Round_Trip);

   function Agree (Left, Right : Sample) return Boolean
     with Pre => Valid (Left) and then Valid (Right);
   --  |Left.Offset - Right.Offset| is at most Tolerance plus half the sum
   --  of their round trips.

   type Choice is
      record
         Agreed : Boolean := False;
         Count  : Natural := 0;
         Offset : Nanoseconds := 0;
      end record;
   --  If Agreed, Offset is the one to use, and Count the size of the set
   --  it came from. Count is that size even when there is no agreement.

   function Choose (Samples : Sample_Array) return Choice
     with Pre => Samples'Length <= Max_Samples
                 and then (for all Item of Samples => Valid (Item));
   --  The choice among Samples, one from each server that answered.
   --  There is agreement only if the largest agreeing set has at least
   --  two answers and is the only set of its size: when two sets tie,
   --  the servers disagree about the time, and the clock is left alone.
   --  The median of an even number of offsets is the mean of the middle
   --  two.

end NTP.Selection;
