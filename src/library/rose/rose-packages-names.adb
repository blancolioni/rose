package body Rose.Packages.Names is

   -----------------
   -- Dashed_Name --
   -----------------

   function Dashed_Name
     (Package_Name : String;
      Major        : String)
      return String
   is
   begin
      return Lower_Dashed (Package_Name) & "-" & Major;
   end Dashed_Name;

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

   ----------------
   -- Major_Path --
   ----------------

   function Major_Path
     (Package_Name : String;
      Major        : String)
      return String
   is
   begin
      return Package_Path (Package_Name) & "/" & Major;
   end Major_Path;

   ------------------
   -- Package_Path --
   ------------------

   function Package_Path (Package_Name : String) return String is
      Result : String (1 .. Package_Name'Length) := Package_Name;
   begin
      for Ch of Result loop
         if Ch = '.' then
            Ch := '/';
         elsif Ch = '_' then
            Ch := '-';
         elsif Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;
      return Result;
   end Package_Path;

end Rose.Packages.Names;
