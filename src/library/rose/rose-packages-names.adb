package body Rose.Packages.Names is

   --------------------
   -- Directory_Name --
   --------------------

   function Directory_Name
     (Package_Name : String;
      Major        : String)
      return String
   is
   begin
      return Lower_Dashed (Package_Name) & "-" & Major;
   end Directory_Name;

   ------------------
   -- Lower_Dashed --
   ------------------

   function Lower_Dashed (Name : String) return String is
      Result : String (1 .. Name'Length) := Name;
   begin
      for Ch of Result loop
         if Ch = '.' or else Ch = '_' then
            Ch := '-';
         elsif Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;
      return Result;
   end Lower_Dashed;

end Rose.Packages.Names;
