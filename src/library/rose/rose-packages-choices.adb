package body Rose.Packages.Choices is

   ----------------
   -- Is_Offered --
   ----------------

   function Is_Offered
     (Version          : String;
      Offer_Candidates : Boolean)
      return Boolean
   is
      use type Versions.Version_Kind;
   begin
      return Offer_Candidates
        or else Versions.Kind_Of (Version) /= Versions.Candidate_Version;
   end Is_Offered;

   ------------
   -- Newest --
   ------------

   function Newest
     (Item             : Indexes.Index;
      Package_Name     : String;
      Major            : String;
      Offer_Candidates : Boolean)
      return Natural
   is
      Result : Natural := 0;
   begin
      --  The index lists a package's versions in order, so the last one
      --  that qualifies is the newest.

      for Index in 1 .. Indexes.Version_Count (Item) loop
         declare
            Version : constant String := Indexes.Version (Item, Index);
         begin
            if Indexes.Package_Name (Item, Index) = Package_Name
              and then Versions.Major_Of (Version) = Major
              and then not Indexes.Is_Withdrawn (Item, Index)
              and then Is_Offered (Version, Offer_Candidates)
            then
               Result := Index;
            end if;
         end;
      end loop;
      return Result;
   end Newest;

   ------------------
   -- Newest_Major --
   ------------------

   function Newest_Major
     (Item             : Indexes.Index;
      Package_Name     : String;
      Offer_Candidates : Boolean)
      return String
   is
      Result : Natural := 0;
   begin
      --  Versions in order are majors in order (Versions.Major_Less), so
      --  the last version that qualifies is in the newest major.

      for Index in 1 .. Indexes.Version_Count (Item) loop
         if Indexes.Package_Name (Item, Index) = Package_Name
           and then not Indexes.Is_Withdrawn (Item, Index)
           and then Is_Offered
             (Indexes.Version (Item, Index), Offer_Candidates)
         then
            Result := Index;
         end if;
      end loop;

      if Result = 0 then
         return "";
      end if;
      return Versions.Major_Of (Indexes.Version (Item, Result));
   end Newest_Major;

end Rose.Packages.Choices;
