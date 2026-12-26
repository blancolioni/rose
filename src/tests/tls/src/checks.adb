with Ada.Text_IO;

package body Checks is

   use type Rose.TLS.Outcome;
   use type System.Storage_Elements.Storage_Array;

   Wrong : Natural := 0;
   Made  : Natural := 0;

   -----------
   -- Check --
   -----------

   procedure Check
     (Name      : String;
      Condition : Boolean)
   is
   begin
      Made := Made + 1;
      if not Condition then
         Fail (Name);
      end if;
   end Check;

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Got      : System.Storage_Elements.Storage_Array;
      Expected : System.Storage_Elements.Storage_Array)
   is
   begin
      Check (Name, Got = Expected);
   end Check;

   -----------
   -- Check --
   -----------

   procedure Check
     (Name     : String;
      Got      : Rose.TLS.Outcome;
      Expected : Rose.TLS.Outcome)
   is
   begin
      Check (Name, Got = Expected);
   end Check;

   -----------------
   -- Checks_Made --
   -----------------

   function Checks_Made return Natural is
   begin
      return Made;
   end Checks_Made;

   ----------
   -- Fail --
   ----------

   procedure Fail (Name : String) is
   begin
      Ada.Text_IO.Put_Line ("FAIL " & Name);
      Wrong := Wrong + 1;
   end Fail;

   --------------
   -- Failures --
   --------------

   function Failures return Natural is
   begin
      return Wrong;
   end Failures;

   ------------
   -- Report --
   ------------

   procedure Report
     (Name   : String;
      Before : Natural;
      Count  : Natural;
      What   : String)
   is
      Image : constant String := Natural'Image (Count);
   begin
      if Count = 0 then
         Fail (Name & ": nothing checked");
      elsif Wrong = Before then
         Ada.Text_IO.Put_Line
           ("PASS " & Name & " (" & Image (Image'First + 1 .. Image'Last)
            & " " & What & ")");
      end if;
   end Report;

end Checks;
