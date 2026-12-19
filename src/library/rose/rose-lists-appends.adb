package body Rose.Lists.Appends is

   use Ada.Streams;

   -----------
   -- Match --
   -----------

   function Match
     (Header   : Ada.Streams.Stream_Element_Array;
      Incoming : Ada.Streams.Stream_Element_Array)
      return Header_Match
   is
      Count : constant Stream_Element_Offset :=
        Stream_Element_Offset'Min (Header'Length, Incoming'Length);
   begin
      if Incoming (Incoming'First .. Incoming'First + Count - 1)
        /= Header (Header'First .. Header'First + Count - 1)
      then
         return Different;
      elsif Incoming'Length < Header'Length then
         return Partial;
      else
         return Matched;
      end if;
   end Match;

end Rose.Lists.Appends;
