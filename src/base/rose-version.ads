package Rose.Version is

   pragma Pure (Rose.Version);

   Version_Major   : constant := 0;
   Version_Minor   : constant := 6;
   Version_Release : constant := 0;

   Version_String  : constant String := "0.6.0-dev";
   Version_Name    : constant String := "gomez";

   Full_Name       : constant String :=
     "Rose Version " & Version_String & " (" & Version_Name & ")";

end Rose.Version;
