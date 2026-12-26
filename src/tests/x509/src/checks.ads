with System.Storage_Elements;

package Checks is

   --  What the tests of Rose.DER and Rose.X509 share (#1861): each check
   --  that fails prints FAIL and its name, and a group of checks that all
   --  pass prints PASS once.

   procedure Fail (Name : String);

   procedure Check
     (Name      : String;
      Condition : Boolean);

   procedure Check
     (Name     : String;
      Got      : System.Storage_Elements.Storage_Array;
      Expected : System.Storage_Elements.Storage_Array);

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
