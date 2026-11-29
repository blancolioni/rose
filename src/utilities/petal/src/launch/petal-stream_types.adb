package body Petal.Stream_Types is

   -------------
   -- Connect --
   -------------

   function Connect
     (Producer : String;
      Consumer : String)
      return Connection
   is
   begin
      if Producer = Consumer then
         return Direct;
      elsif Consumer = "" then
         return Text_Adapter;
      elsif Producer = "" then
         return Refused;
      else
         return View_Mapping;
      end if;
   end Connect;

end Petal.Stream_Types;
