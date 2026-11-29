package Tests.Wide_Wide_Text is

   function Wide_Wide_Text_Test return Boolean;
   --  The Wide_Wide_Character text units of the run-time system (#1036):
   --  Ada.Wide_Wide_Characters.Handling, Ada.Strings.Wide_Wide_Fixed,
   --  Wide_Wide_Unbounded and Wide_Wide_Hash on text beyond Latin-1, and
   --  Ada.Wide_Wide_Text_IO.Put of a lambda on standard output, which
   --  writes it as UTF-8 and counts it as one column. test-boot looks for
   --  the lambda's UTF-8 in the console's copy.

end Tests.Wide_Wide_Text;
