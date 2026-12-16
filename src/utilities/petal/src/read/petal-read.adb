with Petal.Command_Launch;

package body Petal.Read is

   -------------
   -- Execute --
   -------------

   procedure Execute (Line : String) is
   begin
      Petal.Command_Launch.Run (Line);
   end Execute;

   -----------------
   -- Interrupted --
   -----------------

   function Interrupted return Boolean
   is (Petal.Command_Launch.Interrupted);

end Petal.Read;
