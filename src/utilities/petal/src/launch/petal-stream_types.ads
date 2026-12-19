with Interfaces;

with Rose.Command_Signatures;

package Petal.Stream_Types is

   --  How a stream gets from a producer to a consumer, by the records
   --  that each names for it in its metadata (ADR 0013, section 5, with
   --  ADR 0048; #1216). A command's standard stream carries a record,
   --  named by its interface, as Core.Files.File_Info, or text, which is
   --  named "" here. Text is a stream of Code_Point (ADR 0013, section 3;
   --  #1724), so "Code_Point" is text too, the same as "". The console is
   --  text. Pipes (#341) ask the same question of each pair of commands.

   type Connection is
     (Direct,
      --  The same record, or text to text: the stream goes as it is.
      Text_Adapter,
      --  Records to text: the shell puts the text adapter between them,
      --  which renders each record as a line (#1217).
      View_Mapping,
      --  One record to another: the shell maps them with a view, if
      --  there is one (ADR 0048, sections 3 and 5; idle#142).
      Refused);
      --  Text to records: an error at the prompt, before anything runs.

   function Connect
     (Producer : String;
      Consumer : String)
      return Connection;
   --  How a stream of Producer's records reaches a consumer of
   --  Consumer's, each "" or "Code_Point" for text.

   function Writes_Records
     (Item : Rose.Command_Signatures.Signature)
      return Boolean;
   --  True if Item writes records to its standard output, and not text,
   --  which a stream of Code_Point is (#1724):
   --  its standard output stream carries a record, or an argument that
   --  is standard output if it isn't given carries records, a record or
   --  the type parameter (idle#142). The file that ">" creates for its
   --  output is then a record file (ADR 0047, section 1; #1317).

   procedure Output_Type
     (Item  : Rose.Command_Signatures.Signature;
      Of_T  : out Boolean;
      Known : out Boolean;
      Id    : out Interfaces.Unsigned_64);
   --  The type id of the records that Item writes to its standard output
   --  (#1755), if its metadata gives it: Known, and Id is the id after
   --  the record's name, in its output "stream" line or its output
   --  argument's "carries" line. Of_T if they are the records of its type
   --  parameter, whose id the metadata can't give. Otherwise both are
   --  False, and Id is 0.

end Petal.Stream_Types;
