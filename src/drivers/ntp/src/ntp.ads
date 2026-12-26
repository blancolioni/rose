with Ada.Streams;
with Interfaces;

package NTP is

   pragma Pure;

   --  The protocol code of the NTP client, ntp (ADR 0072, #1881): its
   --  requests and the replies to them, and the choice among several
   --  servers' answers. Like dns's, these packages need nothing from
   --  Rose, so that they are tested on the host ("make test-ntp"), and
   --  they read a packet a byte at a time, so that they can be proved
   --  later (#42).

   subtype Octet is Ada.Streams.Stream_Element;
   subtype Octets is Ada.Streams.Stream_Element_Array;
   subtype Index is Ada.Streams.Stream_Element_Offset;

   type Real_Time is new Interfaces.Unsigned_64;
   --  Nanoseconds since 1970, as Time.Clock.Realtime gives them (ADR
   --  0020).

   type Nanoseconds is new Interfaces.Integer_64;
   --  A duration or an offset, as Core.Units.Duration.

   type Timestamp is new Interfaces.Unsigned_64;
   --  NTP's format (RFC 5905, section 6): seconds since 1900 in the top
   --  32 bits, and the fraction of a second in the bottom 32. It wraps
   --  every 136 years, first in 2036.

   Millisecond : constant Nanoseconds := 1_000_000;
   Second      : constant Nanoseconds := 1_000_000_000;

   Max_Offset : constant Nanoseconds := 2 ** 61;
   --  More than any offset NTP.Packets computes, which is less than 69
   --  years (2 ** 31 seconds), and small enough that the difference of
   --  two offsets can't overflow.

end NTP;
