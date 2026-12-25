package body Rose.Random_Source is

   The_Source : Reader := null;

   ----------------
   -- Has_Source --
   ----------------

   function Has_Source return Boolean is
   begin
      return The_Source /= null;
   end Has_Source;

   ----------
   -- Read --
   ----------

   procedure Read
     (Value   : out Rose.Words.Word_64;
      Success : out Boolean)
   is
   begin
      Value := 0;
      Success := False;
      if The_Source /= null then
         The_Source (Value, Success);
         if not Success then
            Value := 0;
         end if;
      end if;
   end Read;

   ---------
   -- Set --
   ---------

   procedure Set (Source : Reader) is
   begin
      The_Source := Source;
   end Set;

end Rose.Random_Source;
