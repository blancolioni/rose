package body Rose.UI is

   ---------
   -- Add --
   ---------

   procedure Add
     (Warnings : in out Warning_List;
      Source   : String;
      Line     : Positive;
      Message  : String)
   is
   begin
      Warnings.Append
        (Warning'
           (Source  => Ada.Strings.Unbounded.To_Unbounded_String (Source),
            Line    => Line,
            Message => Ada.Strings.Unbounded.To_Unbounded_String (Message)));
   end Add;

   -----------
   -- Image --
   -----------

   function Image (Item : Warning) return String is
      Line : constant String := Positive'Image (Item.Line);
   begin
      return Ada.Strings.Unbounded.To_String (Item.Source)
        & ":" & Line (Line'First + 1 .. Line'Last)
        & ": " & Ada.Strings.Unbounded.To_String (Item.Message);
   end Image;

end Rose.UI;
