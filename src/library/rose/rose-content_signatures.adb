package body Rose.Content_Signatures is

   use type Rose.Words.Word_64;

   -----------
   -- Found --
   -----------

   function Found
     (Item : Signature;
      Size : Rose.Words.Word_64)
      return Boolean
   is
      Span   : constant Rose.Words.Word_64 :=
        Rose.Words.Word_64'Min (Item.Window, Size);
      Stop   : constant Rose.Words.Word_64 :=
        (if Item.Within = At_Start then Span else Size);
      Keep   : constant Natural := Item.Length - 1;
      --  The bytes at the end of a piece that are kept for the next, in
      --  case the signature lies across the two.
      Buffer : String (1 .. Keep + Piece_Size);
      Held   : Natural := 0;
      Offset : Rose.Words.Word_64 := Stop - Span;
   begin
      if Span < Rose.Words.Word_64 (Item.Length) then
         return False;
      end if;

      while Offset < Stop loop
         declare
            Want : constant Natural :=
              Natural (Rose.Words.Word_64'Min (Piece_Size, Stop - Offset));
            Last : Natural;
         begin
            Read (Offset, Buffer (Held + 1 .. Held + Want), Last);
            exit when Last <= Held;

            for I in 1 .. Last - Item.Length + 1 loop
               if Buffer (I .. I + Keep) = Item.Bytes then
                  return True;
               end if;
            end loop;

            exit when Last < Held + Want;

            Offset := Offset + Rose.Words.Word_64 (Want);
            Held := Natural'Min (Keep, Last);
            Buffer (1 .. Held) := Buffer (Last - Held + 1 .. Last);
         end;
      end loop;

      return False;
   end Found;

end Rose.Content_Signatures;
