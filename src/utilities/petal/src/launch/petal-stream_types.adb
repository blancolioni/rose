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

   --------------------
   -- Writes_Records --
   --------------------

   function Writes_Records
     (Item : Rose.Command_Signatures.Signature)
      return Boolean
   is
      use Rose.Command_Signatures;
   begin
      return (for some Stream of Item.Streams (1 .. Item.Stream_Count)
                => Stream.Kind = Output_Stream and then Is_Typed (Stream))
        or else (for some Argument of
                   Item.Arguments (1 .. Item.Argument_Count)
                 => Is_Output_Stream (Item, Argument)
                      and then Carries_Records (Argument));
   end Writes_Records;

end Petal.Stream_Types;
