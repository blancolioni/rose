--  Versions and majors (ADR 0077, section 9), as text, as a manifest
--  gives them.
--
--  A version is MAJOR.MINOR.PATCH, each a decimal number without a
--  leading zero, of any length, then "-rcN" for a release candidate (N
--  from 1), "-dev" for a build that isn't a release, or "-dev.YYYYMMDD"
--  for a nightly build, with the build's date: eight digits, a month from
--  01 to 12 and a day from 01 to 31 (#2387). Versions are ordered by their
--  numbers, and within one MAJOR.MINOR.PATCH a -dev build comes first,
--  then the nightly builds in order of their dates, then the release
--  candidates in order of N, then the release: 1.6.0-dev <
--  1.6.0-dev.20270103 < 1.6.0-rc1 < 1.6.0-rc2 < 1.6.0.
--
--  A version's major is its first number, or "0.MINOR" below 1.0.0:
--  "1" for 1.4.2, "0.4" for 0.4.1. Each major is a package of its own in
--  a layer.

package Rose.Packages.Versions is

   pragma Pure;

   function Is_Number (Text : String) return Boolean;
   --  Decimal digits, with no leading zero unless it is "0"

   function Number_Less
     (Left, Right : String)
      return Boolean
     with Pre => Is_Number (Left) and then Is_Number (Right);
   --  Left < Right, as numbers, however many digits they have

   function Is_Version (Text : String) return Boolean;

   type Version_Kind is
     (Development_Version, Nightly_Version, Candidate_Version,
      Release_Version);
   --  What a version's suffix says it is: "-dev", "-dev.YYYYMMDD",
   --  "-rcN", or none. A key's use limits the kinds it signs (ADR 0077,
   --  section 9; Rose.Packages.Signatures).

   function Kind_Of (Version : String) return Version_Kind
     with Pre => Is_Version (Version);

   function Is_Development (Version : String) return Boolean
     with Pre => Is_Version (Version);
   --  True if Version ends with "-dev" or "-dev.YYYYMMDD": a build that
   --  isn't a release, which a release key never signs

   function Is_Nightly (Version : String) return Boolean
     with Pre => Is_Version (Version);
   --  True if Version ends with "-dev.YYYYMMDD"

   function Earlier
     (Left, Right : String)
      return Boolean
     with Pre => Is_Version (Left) and then Is_Version (Right);
   --  Left comes before Right

   function Is_Major (Text : String) return Boolean;
   --  A number other than 0, or "0." and a number

   function Major_Less
     (Left, Right : String)
      return Boolean
     with Pre => Is_Major (Left) and then Is_Major (Right);
   --  Left comes before Right, as majors: every "0.MINOR" comes before
   --  every other major, the "0.MINOR" ones in order of MINOR and the
   --  others in order of their number, "0.4" < "0.5" < "0.10" < "1" <
   --  "2" < "10" (#2084)

   function Major_Of (Version : String) return String
     with Pre  => Is_Version (Version),
          Post => Is_Major (Major_Of'Result);

   function In_Major
     (Version : String;
      Major   : String)
      return Boolean
   is (Major_Of (Version) = Major)
     with Pre => Is_Version (Version) and then Is_Major (Major);

end Rose.Packages.Versions;
