package Command.Maps is

   procedure Insert
     (Command : String;
      Cap     : Rose.Capabilities.Capability);

   procedure Delete
     (Command : String);

   function Find
     (Command : String)
      return Rose.Capabilities.Capability;

   function First_Position (From : String) return Positive;
   --  The position of the first name that is From or after it, or one
   --  more than the number of names if there is none.

   function Name_At (Position : Positive) return String;
   --  The name at Position, or "" if there are fewer.

end Command.Maps;
