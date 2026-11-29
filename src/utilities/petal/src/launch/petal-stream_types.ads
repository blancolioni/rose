package Petal.Stream_Types is

   --  How a stream gets from a producer to a consumer, by the records
   --  that each names for it in its metadata (ADR 0013, section 5, with
   --  ADR 0048; #1216). A command's standard stream carries a record,
   --  named by its interface, as Core.Files.File_Info, or text, which is
   --  named "" here. The console is text. Pipes (#341) ask the same
   --  question of each pair of commands.

   pragma Pure (Petal.Stream_Types);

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
   --  Consumer's, each "" for text.

end Petal.Stream_Types;
