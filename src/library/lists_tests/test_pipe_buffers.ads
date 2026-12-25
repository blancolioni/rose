package Test_Pipe_Buffers is

   --  The tests of Rose.Pipe_Buffers (#2054), run by test_lists: what a
   --  pipe holds, and when its writes fit, its stream ends and it closes.

   procedure Run (Failures : in out Natural);
   --  Run the tests, printing a line for each, and add the number that
   --  failed to Failures.

end Test_Pipe_Buffers;
