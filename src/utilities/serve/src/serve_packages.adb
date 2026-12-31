with Ada.Strings.Unbounded;

with Rose.Version;

with Http.Responses;

package body Serve_Packages is

   use Ada.Strings.Unbounded;

   NL : constant Character := Character'Val (10);

   function Image (Value : Natural) return String;
   --  Value in decimal, with no leading space.

   function Lower (Text : String) return String;
   --  Text with A to Z in lower case: package names are compared as
   --  florist compares them.

   function Space_After
     (Text  : String;
      Count : Positive)
      return Natural;
   --  The index of the Count'th space in Text, or 0 if it has fewer.

   -----------
   -- Image --
   -----------

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   -----------
   -- Lower --
   -----------

   function Lower (Text : String) return String is
      Result : String := Text;
   begin
      for Ch of Result loop
         if Ch in 'A' .. 'Z' then
            Ch := Character'Val (Character'Pos (Ch) + 32);
         end if;
      end loop;
      return Result;
   end Lower;

   ----------
   -- Page --
   ----------

   function Page return String is

      type Package_Row is
         record
            Name    : Unbounded_String;
            Major   : Unbounded_String;
            Version : Unbounded_String;
         end record;

      type Need_Record is
         record
            Needer : Unbounded_String;
            --  "<name> <major>" of the package that needs.
            Needed : Unbounded_String;
            --  "<name> <major>" of the package that it needs.
         end record;

      Rows       : array (1 .. Max_Rows) of Package_Row;
      Row_Count  : Natural := 0;
      Needs      : array (1 .. Max_Needs) of Need_Record;
      Need_Count : Natural := 0;
      Have_Rows  : Boolean := True;
      Have_Needs : Boolean := True;
      Text       : Unbounded_String;

      procedure Add (Line : String);
      --  Add Line, and a line feed.

      procedure Add_Table;
      --  Add the table of packages.

      function Key (Row : Positive) return String;
      --  "<name> <major>" of the package at Row, in lower case.

      function Needed_By (Row : Positive) return String;
      --  The packages in the list that need the one at Row, escaped,
      --  separated by commas, or "nothing".

      function Needs_Of (Row : Positive) return String;
      --  What the package at Row needs, escaped, separated by commas, or
      --  "nothing".

      procedure Read_Needs;
      --  Read the needs, until Need_At gives "" or Max_Needs are read.

      procedure Read_Rows;
      --  Read the packages, until Installed_At gives "" or Max_Rows are
      --  read.

      ---------
      -- Add --
      ---------

      procedure Add (Line : String) is
      begin
         Append (Text, Line);
         Append (Text, NL);
      end Add;

      ---------------
      -- Add_Table --
      ---------------

      procedure Add_Table is
      begin
         Add ("<table>");
         Add ("<tr><th>Package</th><th>Major</th><th>Version</th>"
              & "<th>Needs</th><th>Needed by</th></tr>");
         for Row in 1 .. Row_Count loop
            Add ("<tr><td>" & Http.Responses.Escape (To_String
                                                     (Rows (Row).Name))
                 & "</td><td>"
                 & Http.Responses.Escape (To_String (Rows (Row).Major))
                 & "</td><td>"
                 & Http.Responses.Escape (To_String (Rows (Row).Version))
                 & "</td><td>"
                 & (if Have_Needs then Needs_Of (Row) else "-")
                 & "</td><td>"
                 & (if Have_Needs then Needed_By (Row) else "-")
                 & "</td></tr>");
         end loop;
         Add ("</table>");
      end Add_Table;

      ---------
      -- Key --
      ---------

      function Key (Row : Positive) return String is
      begin
         return Lower (To_String (Rows (Row).Name) & " "
                       & To_String (Rows (Row).Major));
      end Key;

      ---------------
      -- Needed_By --
      ---------------

      function Needed_By (Row : Positive) return String is
         Wanted : constant String := Key (Row);
         Result : Unbounded_String;
      begin
         for Need of Needs (1 .. Need_Count) loop
            if Lower (To_String (Need.Needed)) = Wanted then

               --  Only a needer that is in the list: one removed while
               --  the page is read is left out.

               for Other in 1 .. Row_Count loop
                  if Key (Other) = Lower (To_String (Need.Needer)) then
                     if Result /= Null_Unbounded_String then
                        Append (Result, ", ");
                     end if;
                     Append
                       (Result,
                        Http.Responses.Escape
                          (To_String (Rows (Other).Name) & " "
                           & To_String (Rows (Other).Major)));
                     exit;
                  end if;
               end loop;
            end if;
         end loop;
         return (if Result = Null_Unbounded_String
                 then "nothing" else To_String (Result));
      end Needed_By;

      --------------
      -- Needs_Of --
      --------------

      function Needs_Of (Row : Positive) return String is
         Wanted : constant String := Key (Row);
         Result : Unbounded_String;
      begin
         for Need of Needs (1 .. Need_Count) loop
            if Lower (To_String (Need.Needer)) = Wanted then
               if Result /= Null_Unbounded_String then
                  Append (Result, ", ");
               end if;
               Append (Result,
                       Http.Responses.Escape (To_String (Need.Needed)));
            end if;
         end loop;
         return (if Result = Null_Unbounded_String
                 then "nothing" else To_String (Result));
      end Needs_Of;

      ----------------
      -- Read_Needs --
      ----------------

      procedure Read_Needs is
         Position : Positive := 1;
      begin
         while Need_Count < Max_Needs loop
            declare
               Line   : constant String := Need_At (Position);
               Second : constant Natural := Space_After (Line, 2);
               Third  : constant Natural := Space_After (Line, 3);
               Fourth : constant Natural := Space_After (Line, 4);
               Last   : constant Natural :=
                 (if Fourth = 0 then Line'Last else Fourth - 1);
               --  The lowest version, after the fourth space, isn't
               --  shown (#2086).
            begin
               exit when Line = "";
               if Third > 0 then
                  Need_Count := Need_Count + 1;
                  Needs (Need_Count) :=
                    (Needer => To_Unbounded_String
                                 (Line (Line'First .. Second - 1)),
                     Needed => To_Unbounded_String
                                 (Line (Second + 1 .. Last)));
               end if;
            end;
            Position := Position + 1;
         end loop;
      exception
         when Read_Error =>
            Have_Needs := False;
      end Read_Needs;

      ---------------
      -- Read_Rows --
      ---------------

      procedure Read_Rows is
         Position : Positive := 1;
      begin
         while Row_Count < Max_Rows loop
            declare
               Line   : constant String := Installed_At (Position);
               First  : constant Natural := Space_After (Line, 1);
               Second : constant Natural := Space_After (Line, 2);
            begin
               exit when Line = "";
               if Second > 0 then
                  Row_Count := Row_Count + 1;
                  Rows (Row_Count) :=
                    (Name    => To_Unbounded_String
                                  (Line (Line'First .. First - 1)),
                     Major   => To_Unbounded_String
                                  (Line (First + 1 .. Second - 1)),
                     Version => To_Unbounded_String
                                  (Line (Second + 1 .. Line'Last)));
               end if;
            end;
            Position := Position + 1;
         end loop;
      exception
         when Read_Error =>
            Have_Rows := False;
      end Read_Rows;

   begin
      Read_Rows;
      if Have_Rows and then Row_Count > 0 then
         Read_Needs;
      end if;

      Add ("<!DOCTYPE html>");
      Add ("<html lang=""en""><head><meta charset=""utf-8"">");
      Add ("<meta http-equiv=""refresh"" content="""
           & Image (Refresh_Seconds) & """>");
      Add ("<meta name=""viewport"""
           & " content=""width=device-width, initial-scale=1"">");
      Add ("<title>Rose: installed packages</title>");
      Add ("<link rel=""icon"" href=""favicon.svg"" "
           & "type=""image/svg+xml"">");
      Add ("<style>");
      Add ("body { font-family: sans-serif; max-width: 52em;"
           & " margin: 2em auto; padding: 0 1em; }");
      Add ("table { border-collapse: collapse; }");
      Add ("th, td { padding: 0.2em 0.8em; text-align: left;"
           & " vertical-align: top; }");
      Add ("tr:nth-child(even) td { background: #f2f2f2; }");
      Add ("</style></head><body>");
      Add ("<h1>Rose: installed packages</h1>");
      Add ("<p>" & Http.Responses.Escape (Rose.Version.Full_Name)
           & ". These are the system's packages, which florist installs"
           & " and removes; each major of a package is installed as a"
           & " package of its own. Serve, a Rose program, builds this page"
           & " each time it is asked for, and it reloads every "
           & Image (Refresh_Seconds) & " seconds.</p>");

      if not Have_Rows then
         Add ("<p>The packages can't be read now.</p>");
      elsif Row_Count = 0 then
         Add ("<p>No packages are installed.</p>");
      else
         Add_Table;
         if Row_Count = Max_Rows then
            Add ("<p>At most " & Image (Max_Rows)
                 & " packages are listed.</p>");
         end if;
      end if;

      Add ("<p><a href=""status"">Status</a> &middot; "
           & "<a href=""./"">Home</a></p>");
      Add ("</body></html>");
      return To_String (Text);
   end Page;

   -----------------
   -- Space_After --
   -----------------

   function Space_After
     (Text  : String;
      Count : Positive)
      return Natural
   is
      Seen : Natural := 0;
   begin
      for I in Text'Range loop
         if Text (I) = ' ' then
            Seen := Seen + 1;
            if Seen = Count then
               return I;
            end if;
         end if;
      end loop;
      return 0;
   end Space_After;

end Serve_Packages;
