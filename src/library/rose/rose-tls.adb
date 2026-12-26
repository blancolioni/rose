package body Rose.TLS is

   use type Interfaces.Unsigned_16;

   -------------------
   -- Is_Suite_Code --
   -------------------

   function Is_Suite_Code
     (Code : Interfaces.Unsigned_16)
      return Boolean
   is
   begin
      for Suite in Cipher_Suite loop
         if Suite_Code (Suite) = Code then
            return True;
         end if;
      end loop;
      return False;
   end Is_Suite_Code;

   --------------
   -- Suite_Of --
   --------------

   function Suite_Of
     (Code : Interfaces.Unsigned_16)
      return Cipher_Suite
   is
   begin
      for Suite in Cipher_Suite loop
         if Suite_Code (Suite) = Code then
            return Suite;
         end if;
      end loop;
      raise Program_Error;
   end Suite_Of;

   ----------
   -- Wipe --
   ----------

   procedure Wipe
     (Item : in out System.Storage_Elements.Storage_Array)
   is
      View : System.Storage_Elements.Storage_Array (Item'Range)
        with Import, Volatile, Address => Item'Address;
   begin
      for I in View'Range loop
         View (I) := 0;
      end loop;
   end Wipe;

end Rose.TLS;
