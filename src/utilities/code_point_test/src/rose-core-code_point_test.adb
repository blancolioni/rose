procedure Rose.Core.Code_Point_Test
  (Standard_Output : in out
     Rose.Core.Code_Point_Test_Streams.Standard_Output.Writer)
is
   function Code (Value : Natural) return Wide_Wide_Character
   is (Wide_Wide_Character'Val (Value));

begin
   --  "utf8: é € ł Ω", and a line feed, as scripts/boot-checks/utf8 has
   --  it, written as code points and not bytes.

   Standard_Output.Put ("utf8: ");
   Standard_Output.Put (Code (16#E9#));
   Standard_Output.Put (' ');
   Standard_Output.Put (Code (16#20AC#));
   Standard_Output.Put (' ');
   Standard_Output.Put
     ((Code (16#142#), ' ', Code (16#3A9#),
       Wide_Wide_Character'Val (10)));
end Rose.Core.Code_Point_Test;
