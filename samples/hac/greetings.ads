--  A package in a file of its own, which greet.adb withs, for the hac
--  command's boot test (#1332).

with HAT;

package Greetings is

  procedure Hello (Name : HAT.VString);

end Greetings;
