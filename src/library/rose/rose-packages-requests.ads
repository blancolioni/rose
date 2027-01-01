--  What florist install is asked for by name (ADR 0077, section 7;
--  #2390): a package, the source that it is wanted from, if one is
--  named, and its version or major:
--
--     leander                  the newest version of the newest major
--     leander@1                the newest version of major 1
--     leander@1.6.0-rc1        exactly that version
--     rose:leander@1.6.0       from the source rose alone
--     Language.Leander@1.6.0   by the package's full name
--
--  The name is the package's full name, or the part of it after its last
--  dot, in any case. Choosing a version for "leander" and "leander@1" is
--  #2085; until then florist installs exact versions.

package Rose.Packages.Requests is

   pragma Pure;

   function Is_Request (Text : String) return Boolean;
   --  An optional source's name and ":", a package's name, which is
   --  identifiers joined by ".", in any case, and an optional "@" and a
   --  version or a major (Versions)

   function Has_Source (Request : String) return Boolean
     with Pre => Is_Request (Request);

   function Source (Request : String) return String
     with Pre => Is_Request (Request) and then Has_Source (Request);
   --  The source's name: "rose" in rose:leander@1.6.0

   function Name (Request : String) return String
     with Pre => Is_Request (Request);
   --  The package's name, as given: "leander" in rose:leander@1.6.0

   type Wanted_Kind is (Newest_Major, One_Major, One_Version);
   --  No "@", "@" and a major, or "@" and a version

   function Wanted (Request : String) return Wanted_Kind
     with Pre => Is_Request (Request);

   function Major (Request : String) return String
     with Pre => Is_Request (Request)
                   and then Wanted (Request) = One_Major;
   --  "1" in leander@1

   function Version (Request : String) return String
     with Pre => Is_Request (Request)
                   and then Wanted (Request) = One_Version;
   --  "1.6.0-rc1" in leander@1.6.0-rc1

   function Is_Full_Name
     (Name         : String;
      Package_Name : String)
      return Boolean;
   --  Whether Name is Package_Name in full, ignoring case. A full name
   --  wins over the last part of another's (#2341): with Editor.Kilo and
   --  Kilo both there, "kilo" names Kilo.

   function Is_Named
     (Name         : String;
      Package_Name : String)
      return Boolean;
   --  Whether Name, a request's name, names the package Package_Name: it
   --  is Package_Name or the part of it after its last dot, ignoring case.
   --  "leander" and "language.leander" name Language.Leander, and "lang"
   --  and "Leander.Language" don't.

   --  Searching (#2423): a word of florist search matches a package when
   --  it is a part of the package's name or of its summary, or one of its
   --  keywords.

   function Is_Part
     (Word : String;
      Text : String)
      return Boolean;
   --  Whether Word is a part of Text, ignoring case: "LEAND" is a part of
   --  "Language.Leander", and "haskell" isn't. Nothing is a part of every
   --  text.

   function Is_Keyword
     (Word    : String;
      Keyword : String)
      return Boolean;
   --  Whether Word is Keyword, ignoring case: "Game" is the keyword game,
   --  and "gam" isn't.

end Rose.Packages.Requests;
