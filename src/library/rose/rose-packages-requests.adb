with Rose.Packages.Lines;
with Rose.Packages.Sources;
with Rose.Packages.Versions;

package body Rose.Packages.Requests is

   function After_At (Request : String) return String;
   --  The text after the "@", or "" if there is none

   function At_Sign (Text : String) return Natural;
   --  The position of the first "@" in Text, or 0

   function Colon (Text : String) return Natural;
   --  The position of the first ":" in Text, or 0

   function Last_Part (Name : String) return String;
   --  The part of Name after its last dot, or Name

   function Lower (Text : String) return String;
   --  Text with its upper-case letters in lower case

   --------------
   -- After_At --
   --------------

   function After_At (Request : String) return String is
      At_Position : constant Natural := At_Sign (Request);
   begin
      if At_Position = 0 then
         return "";
      else
         return Request (At_Position + 1 .. Request'Last);
      end if;
   end After_At;

   -------------
   -- At_Sign --
   -------------

   function At_Sign (Text : String) return Natural is
   begin
      for I in Text'Range loop
         if Text (I) = '@' then
            return I;
         end if;
      end loop;
      return 0;
   end At_Sign;

   -----------
   -- Colon --
   -----------

   function Colon (Text : String) return Natural is
   begin
      for I in Text'Range loop
         if Text (I) = ':' then
            return I;
         end if;
      end loop;
      return 0;
   end Colon;

   ----------------
   -- Has_Source --
   ----------------

   function Has_Source (Request : String) return Boolean is
   begin
      return Colon (Request) /= 0;
   end Has_Source;

   ------------------
   -- Is_Full_Name --
   ------------------

   function Is_Full_Name
     (Name         : String;
      Package_Name : String)
      return Boolean
   is
   begin
      return Name /= "" and then Lower (Name) = Lower (Package_Name);
   end Is_Full_Name;

   ----------------
   -- Is_Keyword --
   ----------------

   function Is_Keyword
     (Word    : String;
      Keyword : String)
      return Boolean
   is
   begin
      return Word /= "" and then Lower (Word) = Lower (Keyword);
   end Is_Keyword;

   --------------
   -- Is_Named --
   --------------

   function Is_Named
     (Name         : String;
      Package_Name : String)
      return Boolean
   is
      Wanted : constant String := Lower (Name);
   begin
      return Wanted /= ""
        and then (Wanted = Lower (Package_Name)
                  or else Wanted = Lower (Last_Part (Package_Name)));
   end Is_Named;

   -------------
   -- Is_Part --
   -------------

   function Is_Part
     (Word : String;
      Text : String)
      return Boolean
   is
      Low_Word : constant String := Lower (Word);
      Low_Text : constant String := Lower (Text);
   begin
      for Start in Low_Text'First .. Low_Text'Last - Low_Word'Length + 1 loop
         if Low_Text (Start .. Start + Low_Word'Length - 1) = Low_Word then
            return True;
         end if;
      end loop;
      return False;
   end Is_Part;

   ----------------
   -- Is_Request --
   ----------------

   function Is_Request (Text : String) return Boolean is
      Colon_At : constant Natural := Colon (Text);
      At_At    : constant Natural := At_Sign (Text);
      First    : constant Positive :=
        (if Colon_At = 0 then Text'First else Colon_At + 1);
      Last     : constant Natural :=
        (if At_At = 0 then Text'Last else At_At - 1);
   begin
      if Colon_At /= 0
        and then not Sources.Is_Source_Name
          (Text (Text'First .. Colon_At - 1))
      then
         return False;
      end if;

      if At_At /= 0 and then At_At < Colon_At then
         return False;
      end if;

      if not Lines.Is_Package_Name (Text (First .. Last)) then
         return False;
      end if;

      if At_At /= 0 then
         declare
            Rest : constant String := Text (At_At + 1 .. Text'Last);
         begin
            return Versions.Is_Version (Rest)
              or else Versions.Is_Major (Rest);
         end;
      end if;

      return True;
   end Is_Request;

   ---------------
   -- Last_Part --
   ---------------

   function Last_Part (Name : String) return String is
   begin
      for I in reverse Name'Range loop
         if Name (I) = '.' then
            return Name (I + 1 .. Name'Last);
         end if;
      end loop;
      return Name;
   end Last_Part;

   -----------
   -- Lower --
   -----------

   function Lower (Text : String) return String is
      Result : String := Text;
   begin
      for C of Result loop
         if C in 'A' .. 'Z' then
            C := Character'Val (Character'Pos (C) + 32);
         end if;
      end loop;
      return Result;
   end Lower;

   -----------
   -- Major --
   -----------

   function Major (Request : String) return String is
   begin
      return After_At (Request);
   end Major;

   ----------
   -- Name --
   ----------

   function Name (Request : String) return String is
      Colon_At : constant Natural := Colon (Request);
      At_At    : constant Natural := At_Sign (Request);
   begin
      return Request
        ((if Colon_At = 0 then Request'First else Colon_At + 1)
         .. (if At_At = 0 then Request'Last else At_At - 1));
   end Name;

   ------------
   -- Source --
   ------------

   function Source (Request : String) return String is
   begin
      return Request (Request'First .. Colon (Request) - 1);
   end Source;

   -------------
   -- Version --
   -------------

   function Version (Request : String) return String is
   begin
      return After_At (Request);
   end Version;

   ------------
   -- Wanted --
   ------------

   function Wanted (Request : String) return Wanted_Kind is
      Rest : constant String := After_At (Request);
   begin
      if At_Sign (Request) = 0 then
         return Newest_Major;
      elsif Versions.Is_Version (Rest) then
         return One_Version;
      else
         return One_Major;
      end if;
   end Wanted;

end Rose.Packages.Requests;
