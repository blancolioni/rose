with Rose.Crypto.SHA_256;
with Rose.Packages.Indexes;
with Rose.Packages.Versions;

--  What a reader checks of a source's index after its signature, against
--  the indexes that it read before (ADR 0077, section 7; #2390).
--
--  A signature shows that the source's key signed an index, not that it
--  is the newest, so each reader keeps a record for each source, series
--  and target: the highest sequence number that it has read, and the
--  SHA-256 of that index's text. The packages server keeps the records
--  of the system's sources, and florist those of a user's own, in its
--  package state. A record is two lines, each ended by a line feed:
--
--     sequence <number>
--     index <SHA-256 of the index's text>
--
--  An index with a lower number than the record is refused, as is one
--  with the same number and other bytes, which only a misused key makes.
--
--  A source can give a longest age, in days, which an index's time of
--  publishing is checked against while the clock is trusted.

package Rose.Packages.Index_Checks is

   pragma Pure;

   function Is_Record (Text : String) return Boolean;
   --  Text is a record, in exactly that form

   function Record_Text
     (Sequence : String;
      Digest   : Rose.Crypto.SHA_256.Digest)
      return String
     with Pre  => Versions.Is_Number (Sequence),
          Post => Is_Record (Record_Text'Result);
   --  The record of the index whose sequence number is Sequence and whose
   --  text's SHA-256 is Digest

   function Record_Sequence (Text : String) return String
     with Pre  => Is_Record (Text),
          Post => Versions.Is_Number (Record_Sequence'Result);

   function Record_Digest
     (Text : String)
      return Rose.Crypto.SHA_256.Digest
     with Pre => Is_Record (Text);

   type Sequence_Check is
     (First_Index,     --  nothing is recorded: record it
      Newer_Index,     --  a higher number than the record: record it
      Same_Index,      --  the recorded index, byte for byte
      Older_Index,     --  a lower number than the record: refuse it
      Changed_Index);  --  the recorded number with other bytes: refuse it

   function Check_Sequence
     (Recorded : String;
      Sequence : String;
      Digest   : Rose.Crypto.SHA_256.Digest)
      return Sequence_Check
     with Pre => (Recorded = "" or else Is_Record (Recorded))
                   and then Versions.Is_Number (Sequence);
   --  What an index whose sequence number is Sequence, and whose text's
   --  SHA-256 is Digest, is, against Recorded, a record or "" if there
   --  is none

   function Is_Accepted (Check : Sequence_Check) return Boolean
   is (Check in First_Index .. Same_Index);

   function Is_Too_Old
     (Published   : String;
      Now         : String;
      Longest_Age : Positive)
      return Boolean
     with Pre => Indexes.Is_Published (Published)
                   and then Indexes.Is_Published (Now);
   --  More than Longest_Age days, of 86400 seconds each, passed between
   --  Published and Now, both in an index's form of a time. An index
   --  published after Now is never too old.

   function Time_Text
     (Year   : Positive;
      Month  : Positive;
      Day    : Positive;
      Hour   : Natural;
      Minute : Natural;
      Second : Natural)
      return String
     with Pre  => Year in 1970 .. 9999 and then Month in 1 .. 12
                    and then Day in 1 .. 31 and then Hour < 24
                    and then Minute < 60 and then Second < 60,
          Post => Time_Text'Result'Length = 20;
   --  YYYY-MM-DDTHH:MM:SSZ, the form of an index's time of publishing:
   --  how a reader writes the clock's time to compare with one

end Rose.Packages.Index_Checks;
