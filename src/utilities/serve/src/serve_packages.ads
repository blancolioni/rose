package Serve_Packages is

   --  The page that serve builds for /packages (#2317): the system's
   --  installed packages, from Packages.Installed, which is public, since
   --  it shows only what every user can list in //system/packages and run
   --  (ADR 0077, section 2). Only the system's layer: a user's own
   --  packages (#2083) are that user's business. The page needs nothing
   --  from Rose but Rose.Version and Http.Responses, so that the host
   --  tests test it with a list of their own.

   Refresh_Seconds : constant := 60;
   --  How often the page asks to be loaded again. Packages change far
   --  less often than the processes of /status.

   Max_Rows : constant := 200;
   --  The most packages the page lists.

   Max_Needs : constant := 1_000;
   --  The most needs that the page reads.

   Read_Error : exception;
   --  Raised by the Installed_At or Need_At of an instance of Page when
   --  the packages can't be read now.

   generic
      with function Installed_At (Position : Positive) return String;
      --  The package at Position, counted from 1, as
      --  "<name> <major> <version>", or "" past the end.
      with function Need_At (Position : Positive) return String;
      --  The need at Position, counted from 1, as
      --  "<name> <major> <needed name> <needed major>", or "" past the
      --  end.
   function Page return String;
   --  The page, as HTML: one row for each package and major, with what
   --  it needs and what needs it. Its links are relative, so that it
   --  works under any path that a proxy puts it at. If the packages can't
   --  be read, the page says so; if only the needs can't be read, those
   --  columns are "-". A line that isn't in the form above is left out,
   --  and so is a need of a package that isn't in the list, such as one
   --  removed while the page is read.

end Serve_Packages;
