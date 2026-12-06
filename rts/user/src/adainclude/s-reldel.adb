with System.OS_Primitives;

package body System.Relative_Delays is

   ---------------
   -- Delay_For --
   ---------------

   procedure Delay_For (D : Duration) is
   begin
      System.OS_Primitives.Timed_Delay (D, System.OS_Primitives.Relative);
   end Delay_For;

end System.Relative_Delays;
