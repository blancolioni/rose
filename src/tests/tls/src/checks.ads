with System.Storage_Elements;

with Rose.TLS;

package Checks is

   --  What the tests of Rose.TLS share (#1863): each check that fails
   --  prints FAIL and its name, and a group of checks that all pass
   --  prints PASS once.

   procedure Fail (Name : String);

   procedure Check
     (Name      : String;
      Condition : Boolean);

   procedure Check
     (Name     : String;
      Got      : System.Storage_Elements.Storage_Array;
      Expected : System.Storage_Elements.Storage_Array);

   procedure Check
     (Name     : String;
      Got      : Rose.TLS.Outcome;
      Expected : Rose.TLS.Outcome);

   function Failures return Natural;
   --  The number of checks that failed so far.

   function Checks_Made return Natural;
   --  The number of checks made so far.

   procedure Report
     (Name   : String;
      Before : Natural;
      Count  : Natural;
      What   : String);
   --  Print PASS Name (Count What) if no check failed since Failures was
   --  Before, and if Count isn't zero; FAIL if it is.

end Checks;
