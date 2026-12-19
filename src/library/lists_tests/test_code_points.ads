package Test_Code_Points is

   --  The tests of Rose.Lists.Code_Points and Rose.Code_Points (#1724),
   --  run by test_lists: text as a list of Code_Point, packed as UTF-8.

   procedure Run (Failures : in out Natural);
   --  Run the tests, printing a line for each, and add the number that
   --  failed to Failures.

end Test_Code_Points;
