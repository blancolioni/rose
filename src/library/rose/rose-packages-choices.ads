with Rose.Packages.Indexes;
with Rose.Packages.Versions;

--  Choosing a version of a package from a source's index (ADR 0077,
--  sections 9 and 10; #2085).
--
--  florist install leander takes the newest version of the newest major
--  that a source has, leander@1 the newest version of major 1, and a
--  dependency that names a major and a lowest version the newest version
--  of that major, which is never older than the lowest version when one
--  meets it. A withdrawn version is never chosen, and neither is a
--  release candidate, unless the source offers them: a candidate is
--  installed when its version is named, as leander@1.6.0-rc1. A -dev
--  version is chosen as a release is, since only rose-nightly publishes
--  them, and it publishes nothing else.

package Rose.Packages.Choices is

   pragma Pure;

   function Is_Offered
     (Version          : String;
      Offer_Candidates : Boolean)
      return Boolean
     with Pre => Versions.Is_Version (Version);
   --  Whether Version may be chosen when it isn't named: any version but a
   --  release candidate, and a release candidate too if Offer_Candidates

   function Newest
     (Item             : Indexes.Index;
      Package_Name     : String;
      Major            : String;
      Offer_Candidates : Boolean)
      return Natural
     with Pre  => Indexes.Is_Valid (Item),
          Post => Newest'Result <= Indexes.Version_Count (Item);
   --  The index in Item of the newest version of Package_Name in Major
   --  that isn't withdrawn and is offered, or 0 if there is none

   function Newest_Major
     (Item             : Indexes.Index;
      Package_Name     : String;
      Offer_Candidates : Boolean)
      return String
     with Pre  => Indexes.Is_Valid (Item),
          Post => Newest_Major'Result = ""
                    or else Versions.Is_Major (Newest_Major'Result);
   --  The newest of Package_Name's majors in which Newest finds a version,
   --  or "" if there is none

end Rose.Packages.Choices;
